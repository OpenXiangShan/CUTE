package cute

import chisel3._
import chiseltest._
import difftest.util.MatrixHash
import org.scalatest.flatspec.AnyFlatSpec
import scala.collection.mutable.ArrayBuffer

class MatrixHashConcurrentSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "concurrent CRC32C MatrixHash writes"

  private case class Write(port: Int, bank: Int, address: Int, data: BigInt, mask: Int = 65535, partial: Int = 0)
  private val polynomial = BigInt("82f63b78", 16)

  private def reference(writes: Seq[Write], size: Int): (BigInt, Int) = {
    val symbols = Array.fill(size)(0)
    var count = 0
    for (w <- writes; byte <- 0 until 16 if ((w.mask | w.partial) & (1 << byte)) != 0) {
      val offset = (w.address * 2 + w.bank) * 16 + byte
      val data = ((w.data >> (byte * 8)) & 255).toInt
      val symbol = if ((w.partial & (1 << byte)) == 0) 256 | data
        else if ((w.mask & (1 << byte)) != 0) 16 | (data & 15)
        else 32 | (data >> 4)
      symbols(offset) ^= symbol
      count += 1
    }
    var crc = BigInt("ffffffff", 16)
    for (symbol <- symbols.reverse; bit <- 8 to 0 by -1) {
      val feedback = crc.testBit(0) != ((symbol & (1 << bit)) != 0)
      crc = (crc >> 1) ^ (if (feedback) polynomial else BigInt(0))
    }
    (crc ^ BigInt("ffffffff", 16), count)
  }

  for ((ports, depth) <- Seq((1, 4), (2, 4), (2, 1024))) {
    val size = depth * 2 * 16
    it should s"include final-cycle writes and isolate back-to-back instructions with $ports ports and depth $depth" in {
      test(new MatrixHash(2, 16, size, 16, ports))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
          assert(dut.io.out.hashLo.getWidth == 32)
          assert(!dut.io.out.elements.contains("hashHi"))
          val expected = ArrayBuffer.empty[(BigInt, Int, BigInt)]
          val received = ArrayBuffer.empty[(BigInt, Int, BigInt)]
          def sample(): Unit = {
            if (dut.io.out.valid.peek().litToBoolean) {
              val hash = dut.io.out.hashLo.peek().litValue
              received += ((hash, dut.io.out.byteCount.peek().litValue.toInt, dut.io.out.pc.peek().litValue))
              dut.io.out.index.expect(2.U)
              dut.io.out.coreid.expect(0.U)
            }
          }
          def step(writes: Seq[Write], finish: Boolean = false, pc: Int = 0): Unit = {
            for (port <- 0 until ports) {
              val event = dut.io.in(port)
              event.valid.poke((writes.exists(_.port == port) || (port == 0 && finish)).B)
              event.finish.poke((port == 0 && finish).B)
              event.pc.poke(pc.U)
              event.coreid.poke(0.U)
              event.index.poke(2.U)
              val bankValid = writes.filter(_.port == port).foldLeft(BigInt(0))((bits, write) => bits.setBit(write.bank))
              event.bankValid.poke(bankValid.U)
              for (bank <- 0 until 2) {
                val write = writes.find(w => w.port == port && w.bank == bank)
                event.bankAddr(bank).poke(write.map(_.address).getOrElse(0).U)
                event.bankMask.get(bank).poke(write.map(_.mask).getOrElse(0).U)
                event.halfMask.get(bank).poke(write.map(_.partial).getOrElse(0).U)
                for (word <- 0 until 2) {
                  val data = (write.map(_.data).getOrElse(BigInt(0)) >> (word * 64)) & ((BigInt(1) << 64) - 1)
                  event.data(bank * 2 + word).poke(data.U)
                }
              }
            }
            sample()
            dut.clock.step()
          }
          step(Seq.empty)
          val first = Seq(Write(ports - 1, 0, 0, BigInt("1020304050607080", 16)))
          step(first)
          val finalBeat = Seq(Write(0, 1, if (depth > 256) 256 else 1, BigInt("ffeeddccbbaa9988", 16))) ++
            (if (ports == 2) Seq(Write(1, 0, depth - 2, BigInt("123456789abcdef0", 16), 0x55)) else Seq.empty)
          val (firstHash, firstCount) = reference(first ++ finalBeat, size)
          expected += ((firstHash, firstCount, BigInt(0x1000)))
          step(finalBeat, finish = true, pc = 0x1000)
          // The next instruction finishes immediately, with disjoint masks on
          // the same entry when both ports are present.
          val second = Seq(Write(0, 0, depth - 1, BigInt("0011223344556677", 16), 0x0d, 0x06)) ++
            (if (ports == 2) Seq(Write(1, 0, depth - 1, BigInt("8899aabbccddeeff", 16), 0xf0)) else Seq.empty)
          val (secondHash, secondCount) = reference(second, size)
          expected += ((secondHash, secondCount, BigInt(0x2000)))
          step(second, finish = true, pc = 0x2000)
          // Finish without a write still produces one empty completion.
          val (emptyHash, emptyCount) = reference(Seq.empty, size)
          expected += ((emptyHash, emptyCount, BigInt(0x3000)))
          step(Seq.empty, finish = true, pc = 0x3000)
          for (_ <- 0 until 8) step(Seq.empty)
          assert(received == expected, s"completion mismatch: $received != $expected")
        }
    }
  }
}

class TrLineHashSpec extends AnyFlatSpec with ChiselScalatestTester {
  for (beatBytes <- Seq(32, 64)) it should s"hash accepted ${beatBytes}B TR beats in logical byte order for every element width" in {
    val rows = 128
    val rowBytes = 128
    test(new TrLineHash(rows, rowBytes, 2, beatBytes)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val random = new scala.util.Random(7721)
      dut.io.finish.poke(false.B)
      dut.io.writes.foreach(_.valid.poke(false.B))
      dut.reset.poke(true.B); dut.clock.step(); dut.reset.poke(false.B)
      val full = BigInt("ffffffff", 16)
      for (transpose <- Seq(false, true); (sew, n) <- Seq(7 -> 1, 0 -> 2, 1 -> 4, 2 -> 8)) {
        val outer = 5
        val elements = if (transpose) 121 else 195 / n
        val image = Array.fill(rows * rowBytes * 2)(-1)
        val beats = (for (r <- 0 until outer; e <- 0 until elements by (2 * beatBytes / n)) yield (r, e))
        val groups = random.shuffle(beats).grouped(2).toVector
        for ((group, g) <- groups.zipWithIndex) {
          dut.io.memoryRows.poke(outer.U)
          for ((w, lane) <- dut.io.writes.zipWithIndex) {
            w.valid.poke((lane < group.size).B)
            if (lane < group.size) {
              val (r, e) = group(lane)
              val used = math.min(2 * beatBytes, (elements - e) * n)
              val data = BigInt(beatBytes * 8, random)
              w.bits.position.row.poke((if (transpose) e else r).U)
              w.bits.position.column.poke(((if (transpose) r else e) * n).U)
              w.bits.position.transpose.poke(transpose.B)
              w.bits.position.sew.poke(sew.U)
              w.bits.data.poke(data.U)
              w.bits.mask.poke(((BigInt(1) << used) - 1).U)
              for (i <- 0 until used) {
                val row = if (transpose) e + i / n else r
                val col = if (transpose) r * n + i % n else e * n + i
                image(row * 2 * rowBytes + col) = ((data >> (i * 4)) & 15).toInt
              }
            }
          }
          dut.io.finish.poke((g == groups.size - 1).B)
          dut.clock.step()
        }
        dut.io.writes.foreach(_.valid.poke(false.B))
        dut.io.finish.poke(false.B)
        dut.clock.step()
        var crc = full
        var count = 0
        for (byte <- (0 until rows * rowBytes).reverse) {
          val lo = image(2 * byte)
          val hi = image(2 * byte + 1)
          val symbol = if (lo < 0) 0 else if (hi < 0) 16 | lo else 256 | (hi << 4) | lo
          if (lo >= 0) count += 1
          for (bit <- 8 to 0 by -1) {
            val feedback = crc.testBit(0) != ((symbol & (1 << bit)) != 0)
            crc = (crc >> 1) ^ (if (feedback) BigInt("82f63b78", 16) else BigInt(0))
          }
        }
        dut.io.valid.expect(true.B)
        dut.io.count.expect(count.U)
        dut.io.checksum.expect((crc ^ full).U)
        dut.clock.step()
        dut.io.valid.expect(false.B)
      }
    }
  }
}
