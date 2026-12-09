package cute

import chisel3._
import chiseltest._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec

class TrMatrixRegBankedWriteSpec extends AnyFlatSpec with ChiselScalatestTester {
  import LoaderBankedWriteTestUtils._

  behavior of "TrMatrixReg read routing"

  it should "bind responses to accepted requests across idle IDs, stalls and target changes" in {
    implicit val p: Parameters = parameters
    test(new TrMatrixRegReadPortRouter).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      var accepted = Seq.empty[(Int, Int)]
      for (cycle <- 0 until 48) {
        val active = Seq(cycle % 4 != 0, cycle % 3 != 0)
        // Both idle IDs may coincide; only active readers participate in selection.
        val ids = if (cycle % 4 == 0) Seq(0, 0) else Seq(cycle % 4, (cycle + 1) % 4)
        for (client <- 0 until 2) {
          dut.io.regIds(client).poke(ids(client).U)
          dut.io.clients(client).BankAddr.valid.poke(active(client).B)
          dut.io.clients(client).BankAddr.bits.foreach(_.poke((cycle % 8).U))
        }
        for (reg <- 0 until 4) {
          val port = dut.io.registers(reg)
          port.BankAddr.ready.poke((cycle % 5 != reg).B)
          port.Data.valid.poke(accepted.exists(_._2 == reg).B)
          port.Data.bits.foreach(_.poke((reg * 256 + cycle).U))
          port.BankAddr.valid.expect((0 until 2).exists(c => active(c) && ids(c) == reg).B)
        }
        for (client <- 0 until 2) {
          val previous = accepted.find(_._1 == client)
          dut.io.clients(client).Data.valid.expect(previous.nonEmpty.B)
          previous match {
            case Some((_, reg)) =>
              dut.io.clients(client).Data.bits.foreach(_.expect((reg * 256 + cycle).U))
            case None => dut.io.clients(client).Data.bits.foreach(_.expect(0.U))
          }
          dut.io.clients(client).BankAddr.ready.expect((active(client) && cycle % 5 != ids(client)).B)
        }
        accepted = (0 until 2).filter(c => active(c) && cycle % 5 != ids(c)).map(c => (c, ids(c)))
        dut.clock.step()
      }
    }
  }

}

private[cute] object TrXorArrayCases {
  val geometry = Seq((4, 32, 64), (8, 32, 64), (16, 32, 64), (16, 64, 64),
    (4, 32, 32), (8, 32, 32), (16, 32, 32))
  val height = 128
  val rowBytes = 128
}

// Elaborate the geometries together so shared SRAM definitions belong to this circuit.
private[cute] class TrXorArrayHarness extends Module {
  val ports = TrXorArrayCases.geometry.map { case (m, d, beatBytes) =>
    implicit val p: Parameters = new org.chipsalliance.cde.config.Config((_, _, _) => {
      case CuteParamsKey => CuteParams(profile = CuteProfile(
        Matrix_MN = m, ReduceWidthByte = d, Tensor_MN = TrXorArrayCases.height,
        Tensor_K = TrXorArrayCases.rowBytes), outsideDataWidth = 8 * beatBytes)
    })
    val array = Module(new TrXorArray)
    val port = IO(chiselTypeOf(array.io)).suggestName(s"array_${m}_${d}_${beatBytes}")
    port <> array.io
    port
  }
}

class TrXorArraySpec extends AnyFlatSpec with ChiselScalatestTester {
  it should "return every MTE vector on the next cycle for each SRAM geometry" in {
    test(new TrXorArrayHarness).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val h = TrXorArrayCases.height
      val k = TrXorArrayCases.rowBytes
      for (port <- dut.ports) {
        port.compute.BankAddr.valid.poke(false.B)
        port.compute.BankAddr.bits.foreach(_.poke(0.U))
        port.read.foreach { r => r.valid.poke(false.B); r.bits.poke(0.U) }
        port.write.foreach(_.valid.poke(false.B))
      }
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      for (((m, d, beatBytes), io) <- TrXorArrayCases.geometry.zip(dut.ports)) {
        val chunks = beatBytes / 4
        val banks = chunks max (m * d / 32)
        val depth = h * k / (32 * banks)
        val random = new scala.util.Random(0x3214 + m + d)
        val bytes = Array.fill(h,k)(random.nextInt(256))
        val words = Array.fill(depth,banks)(BigInt(0))
        for (y <- 0 until h; x <- 0 until k) {
          val r = y / 8
          val bank = (Integer.reverse(r) >>> (32 - Integer.numberOfTrailingZeros(banks))) ^ ((x / 4) % chunks)
          val addr = (r / (banks / chunks)) * (k / beatBytes) + x / beatBytes
          val offset = 8 * (4 * (y % 8) + x % 4)
          words(addr)(bank) |= BigInt(bytes(y)(x)) << offset
        }
        for (address <- 0 until depth) {
          for ((port, bank) <- io.write.zipWithIndex) {
            port.valid.poke(true.B)
            port.bits.address.poke(address.U)
            port.bits.mask.poke(((BigInt(1) << 64) - 1).U)
            port.bits.data.poke(words(address)(bank).U)
          }
          dut.clock.step()
        }
        io.write.foreach(_.valid.poke(false.B))
        io.compute.Data.valid.expect(false.B)
        for (row <- 0 until h by m; col <- 0 until k by d) {
          val addr = (row / m) * (k / d) + col / d
          io.compute.BankAddr.bits.foreach(_.poke(addr.U))
          io.compute.BankAddr.valid.poke(true.B)
          io.compute.BankAddr.ready.expect(true.B)
          dut.clock.step()
          io.compute.Data.valid.expect(true.B)
          for (i <- 0 until m) {
            val expected = (0 until d).foldLeft(BigInt(0)) { (v,j) =>
              v | (BigInt(bytes(row+i)(col+j)) << (8*j))
            }
            io.compute.Data.bits(i).expect(expected.U)
          }
        }
        io.compute.BankAddr.valid.poke(false.B)
        dut.clock.step()
        io.compute.Data.valid.expect(false.B)
      }
    }
  }
}

private[cute] class TrLineRouteHarness(banks: Int, beatBytes: Int) extends Module {
  private val layout = new TrXorLayout(128, 128, banks, 32, beatBytes)
  val io = IO(new Bundle {
    val position = Input(new TrLinePosition(128, 128))
    val data = Input(UInt((beatBytes * 8).W))
    val mask = Input(UInt((beatBytes * 2).W))
    val words = Input(Vec(layout.banks, UInt(256.W)))
    val writes = Output(Vec(layout.banks, chisel3.util.Valid(new TrPhysicalWord(layout.depth))))
    val gathered = Output(UInt((beatBytes * 8).W))
  })
  val route = new TrLineRoute(layout, io.position)
  val data = route.scatter(io.data, 4)
  val masks = route.scatter(io.mask, 1)
  for (b <- 0 until layout.banks) {
    val addr = route.address(b)
    io.writes(b).valid := addr.valid
    io.writes(b).bits.address := addr.bits
    io.writes(b).bits.data := data(b)
    io.writes(b).bits.mask := masks(b)
  }
  io.gathered := route.gather(io.words)
}

class TrLineRouteSpec extends AnyFlatSpec with ChiselScalatestTester {
  for ((banks, beatBytes) <- Seq(16 -> 64, 32 -> 64, 8 -> 32, 16 -> 32)) {
    it should s"scatter and gather aligned ordinary and all transpose formats with $banks physical banks and ${beatBytes}B beats" in {
      test(new TrLineRouteHarness(banks, beatBytes)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        val random = new scala.util.Random(141 + banks)
        val physical = Seq.fill(banks)(BigInt(256, random))
        for ((data, port) <- physical.zip(dut.io.words)) port.poke(data.U)
        val length = beatBytes * 2
        val full = (BigInt(1) << length) - 1
        val widths = Seq((1, 7), (2, 0), (4, 1), (8, 2))
        for ((elem, sew) <- widths; transpose <- Seq(false, true); trial <- 0 until 16) {
          val y = if (transpose) random.nextInt(128 * elem / length) * (length / elem) else random.nextInt(128)
          val x = if (transpose) random.nextInt(256 / elem) * elem else random.nextInt(256 / length) * length
          val data = BigInt(beatBytes * 8, random)
          val mask = if (trial % 2 == 0) full else BigInt(length, random)
          dut.io.position.row.poke(y.U)
          dut.io.position.column.poke(x.U)
          dut.io.position.sew.poke(sew.U)
          dut.io.position.transpose.poke(transpose.B)
          dut.io.data.poke(data.U)
          dut.io.mask.poke(mask.U)
          val addresses = Array.fill(banks)(-1)
          val masks = Array.fill(banks)(BigInt(0))
          val written = Array.fill(banks)(BigInt(0))
          var gathered = BigInt(0)
          for (i <- 0 until length) {
            val row = if (transpose) y + i / elem else y
            val col = if (transpose) x + i % elem else x + i
            val r = row / 8
            val b = (Integer.reverse(r) >>> (32 - Integer.numberOfTrailingZeros(banks))) ^ (col / 8 % (beatBytes / 4))
            val a = r / (banks / (beatBytes / 4)) * (128 / beatBytes) + col / length
            val off = row % 8 * 8 + col % 8
            assert(addresses(b) == -1 || addresses(b) == a)
            addresses(b) = a
            if (mask.testBit(i)) masks(b) = masks(b).setBit(off)
            written(b) |= ((data >> (4*i)) & 15) << (4*off)
            gathered |= ((physical(b) >> (4*off)) & 15) << (4*i)
          }
          for (b <- 0 until banks) {
            val write = dut.io.writes(b)
            write.valid.expect((addresses(b) >= 0).B)
            if (addresses(b) >= 0) {
              write.bits.address.expect(addresses(b).U)
              write.bits.data.expect(written(b).U)
              write.bits.mask.expect(masks(b).U)
            }
          }
          dut.io.gathered.expect(gathered.U)
        }
      }
    }
  }
}

class TrLineWriteRouterSpec extends AnyFlatSpec with ChiselScalatestTester {
  for (banked <- Seq(false, true)) {
    it should s"commit compatible lines and serialize conflicts (banked=$banked)" in {
      test(new TrLineWriteRouter(128, 128, 8, 32, 8, banked)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        val random = new scala.util.Random(0x2549)
        val fullMask = (BigInt(1) << 128) - 1
        def drive(lane: Int, row: Int, col: Int, sew: Int, trans: Boolean, data: BigInt, mask: BigInt): Unit = {
          val in = dut.io.heads(lane)
          in.valid.poke(true.B)
          in.bits.position.row.poke(row.U)
          in.bits.position.column.poke(col.U)
          in.bits.position.transpose.poke(trans.B)
          in.bits.position.sew.poke(sew.U)
          in.bits.data.poke(data.U)
          in.bits.mask.poke(mask.U)
        }
        dut.io.enable.poke(false.B)
        dut.io.heads.foreach(_.valid.poke(false.B))
        dut.reset.poke(true.B)
        dut.clock.step()
        dut.reset.poke(false.B)
        dut.io.enable.poke(true.B)
        for ((n, sew) <- Seq(1 -> 7, 2 -> 0, 4 -> 1, 8 -> 2); trans <- Seq(false, true); cycle <- 0 until 12) {
          val addr = Array.fill(16)(-1)
          val bits = Array.fill(16)(BigInt(0))
          val masks = Array.fill(16)(BigInt(0))
          for (lane <- 0 until 8) {
            val row = if (trans) (cycle % n) * (128 / n) else (cycle * 8 + lane) % 128
            val col = if (trans) ((cycle * 8 + lane) * n) % 256 else cycle % 2 * 128
            val data = BigInt(512, random)
            val mask = if (cycle % 3 == 0) BigInt(128, random) else fullMask
            drive(lane, row, col, sew, trans, data, mask)
            for (i <- 0 until 128) {
              val y = if (trans) row + i / n else row
              val x = if (trans) col + i % n else col + i
              val bank = (Integer.reverse(y / 8) >>> 28) ^ (x / 8 % 16)
              val word = y / 8 * 2 + x / 128
              val off = (y % 8) * 8 + x % 8
              assert(addr(bank) < 0 || addr(bank) == word)
              addr(bank) = word
              if (mask.testBit(i)) {
                masks(bank) = masks(bank).setBit(off)
                bits(bank) |= ((data >> (4 * i)) & 15) << (4 * off)
              }
            }
          }
          dut.io.heads.foreach(_.ready.expect(true.B))
          for ((w, b) <- dut.io.writes.zipWithIndex) {
            w.valid.expect((addr(b) >= 0).B)
            if (addr(b) >= 0) {
              w.bits.address.expect(addr(b).U)
              w.bits.mask.expect(masks(b).U)
              val touched = (0 until 64).filter(masks(b).testBit).map(i => BigInt(15) << (4 * i)).sum
              assert((w.bits.data.peek().litValue & touched) == bits(b))
            }
          }
          dut.clock.step()
        }
        for (lane <- 0 until 8) drive(lane, 8 * lane + lane, 0, 0, false, lane, fullMask)
        dut.io.enable.poke(false.B)
        dut.io.heads.foreach(_.ready.expect(false.B))
        dut.io.writes.foreach(_.valid.expect(false.B))
        dut.clock.step(3)
        dut.io.enable.poke(true.B)
        val served = (0 until 8).map { _ =>
          val winners = dut.io.heads.indices.filter(i => dut.io.heads(i).ready.peek().litToBoolean)
          assert(winners.size == 1)
          dut.io.writes.foreach { w => w.valid.expect(true.B); w.bits.address.expect((2 * winners.head).U) }
          dut.clock.step()
          winners.head
        }
        assert(served.distinct.size == 8)
        for ((port, i) <- dut.io.heads.zipWithIndex) port.valid.poke((i == 5).B)
        dut.io.heads(5).ready.expect(true.B)
      }
    }
  }
}

private[cute] class TrLineMemoryHarness(implicit p: Parameters) extends CuteModule {
  private val write = Module(new TrLineWriteRouter(Tensor_MN, Tensor_K, Matrix_MN, ReduceWidthByte, 8, beatBytes = outsideDataWidthByte))
  private val read = Module(new TrLineReadRouter(Tensor_MN, Tensor_K, Matrix_MN, ReduceWidthByte, 8, beatBytes = outsideDataWidthByte))
  private val array = Module(new TrXorArray)
  val io = IO(new Bundle {
    val writeLines = chiselTypeOf(write.io.heads)
    val readLines = chiselTypeOf(read.io.request)
    val result = chiselTypeOf(read.io.response)
  })
  io.writeLines <> write.io.heads
  io.readLines <> read.io.request
  io.result <> read.io.response
  write.io.enable := true.B
  read.io.enable := !write.io.writes.map(_.valid).reduce(_ || _)
  array.io.write := write.io.writes
  array.io.read := read.io.reads
  read.io.words := array.io.result
  array.io.compute.BankAddr.valid := false.B
  array.io.compute.BankAddr.bits := 0.U.asTypeOf(array.io.compute.BankAddr.bits)
}

class TrLineMemorySpec extends AnyFlatSpec with ChiselScalatestTester {
  for (beatBytes <- Seq(32, 64)) it should s"read ${beatBytes}B SRAM lines at full group rate and retain stalled results" in {
    implicit val p: Parameters = new org.chipsalliance.cde.config.Config((_, _, _) => {
      case CuteParamsKey => CuteParams.CUTE_8Tops_128SCP.copy(outsideDataWidth = beatBytes * 8)
    })
    test(new TrLineMemoryHarness).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val random = new scala.util.Random(0x3682)
      val matrix = Array.fill(128, 128)(random.nextInt(16))
      def pack(values: Seq[Int]) = values.zipWithIndex.foldLeft(BigInt(0)) {
        case (bits, (nibble, i)) => bits | (BigInt(nibble) << (4 * i))
      }
      dut.io.writeLines.foreach(_.valid.poke(false.B))
      dut.io.readLines.valid.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.reset.poke(true.B); dut.clock.step(); dut.reset.poke(false.B)
      for (base <- 0 until 128 by 8; col <- 0 until 128 by beatBytes * 2) {
        for ((lane, i) <- dut.io.writeLines.zipWithIndex) {
          lane.valid.poke(true.B)
          lane.bits.position.row.poke((base + i).U)
          lane.bits.position.column.poke(col.U)
          lane.bits.position.sew.poke(0.U)
          lane.bits.position.transpose.poke(false.B)
          lane.bits.mask.poke(((BigInt(1) << (2 * beatBytes)) - 1).U)
          lane.bits.data.poke(pack(matrix(base+i).slice(col, col + 2 * beatBytes).toSeq).U)
        }
        dut.io.writeLines.foreach(_.ready.expect(true.B))
        dut.clock.step()
      }
      dut.io.writeLines.foreach(_.valid.poke(false.B))
      val sweep = for ((n, sew) <- Seq(1 -> 7, 2 -> 0, 4 -> 1, 8 -> 2);
                        trans <- Seq(false, true); t <- 0 until 12) yield (n, sew, trans, t)
      val groups = sweep ++ sweep
      val pending = scala.collection.mutable.Queue.empty[Seq[BigInt]]
      var sent = 0
      var cycle = 0
      while (sent < groups.size || pending.nonEmpty) {
        // Accept one full group per cycle through every format, then repeat with stalls.
        val ready = cycle < sweep.size || cycle % 17 >= 6
        dut.io.result.ready.poke(ready.B)
        val valid = sent < groups.size
        dut.io.readLines.valid.poke(valid.B)
        val (n, sew, trans, t) = groups(sent min (groups.size - 1))
        val expected = for ((lane, i) <- dut.io.readLines.bits.zipWithIndex) yield {
          val row = if (trans) (t % (128 * n / (2 * beatBytes))) * (2 * beatBytes / n) else t * 8 + i
          val col = if (trans) ((8 * t + i) * n) % 128 else (t % (64 / beatBytes)) * 2 * beatBytes
          lane.valid.poke(true.B)
          lane.bits.row.poke(row.U); lane.bits.column.poke(col.U)
          lane.bits.transpose.poke(trans.B); lane.bits.sew.poke(sew.U)
          pack((0 until 2 * beatBytes).map(j => if (trans) matrix(row+j/n)(col+j%n) else matrix(row)(col+j)))
        }
        if (cycle < sweep.size) dut.io.readLines.ready.expect(true.B)
        dut.io.result.valid.expect(pending.nonEmpty.B)
        if (pending.nonEmpty) {
          for ((lane, bits) <- dut.io.result.bits.zip(pending.front)) {
            lane.valid.expect(true.B); lane.bits.expect(bits.U)
          }
          if (ready) pending.dequeue()
        }
        if (valid && dut.io.readLines.ready.peek().litToBoolean) { pending.enqueue(expected); sent += 1 }
        dut.clock.step()
        cycle += 1
        assert(cycle < 2 * groups.size)
      }
      dut.io.result.valid.expect(false.B)
    }
  }
}
