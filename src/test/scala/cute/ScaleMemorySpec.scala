package cute

import chisel3._
import chiseltest._
import org.chipsalliance.cde.config.{Config, Parameters}
import org.scalatest.flatspec.AnyFlatSpec

private class ScaleTransferHarness(implicit p: Parameters) extends CuteModule {
  val loader = Module(new ScaleLoaderLegacy(0))
  val storer = Module(new ScaleStorerLegacy)
  val store = IO(chiselTypeOf(storer.io.control))
  val writes = IO(chiselTypeOf(storer.io.memory))
  store <> storer.io.control
  writes <> storer.io.memory
  val storage = Module(new ScaleMatrixReg)
  val control = IO(chiselTypeOf(loader.io.control))
  val memory = IO(chiselTypeOf(loader.io.memory))
  val read = IO(chiselTypeOf(storage.io.read))
  val data = IO(Output(chiselTypeOf(storage.io.data)))
  control <> loader.io.control
  memory <> loader.io.memory
  storage.io.write := loader.io.write
  storage.io.store := storer.io.read
  storer.io.data := storage.io.storeData
  storage.io.read := read
  data := storage.io.data
}

class ScaleMemorySpec extends AnyFlatSpec with ChiselScalatestTester {
  private val default = CuteProfile.Default
  for ((profile, beatBytes) <- Seq(
    default -> 64,
    default.copy(Tensor_MN = 256, Tensor_K = 128, Matrix_MN = 4, ReduceWidthByte = 64) -> 64,
    default.copy(Matrix_MN = 16, ReduceWidthByte = 64) -> 64,
    default -> 32)) {
    it should ("preserve logical scale coordinates for " + s"${profile.Tensor_MN} rows, ${profile.Matrix_MN} MTE lanes and a ${beatBytes}B beat") in {
      implicit val p: Parameters = new Config((_, _, _) => { case CuteParamsKey => CuteParams(profile = profile, outsideDataWidth = beatBytes * 8) })
      test(new ScaleTransferHarness).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        val rows = profile.Tensor_MN
        val groups = profile.isa.scaleRowBytes(profile.Tensor_K)
        val perRead = profile.isa.scaleRowBytes(profile.ReduceWidthByte)
        val beat = d.outsideDataWidthByte
        val expected = Array.ofDim[Int](rows, groups)
        def byte(addr: Int) = (addr * 17 ^ (addr >> 3) ^ (addr >> 8)) & 255
        d.clock.setTimeout(0)
        val cmd = d.control.command
        val req = d.memory.Request.head
        val resp = d.memory.Response.head
        def load(n: Int, g: Int, base: Int, stride: Int, trans: Boolean, zero: Boolean = false): Unit = {
          cmd.bits.regId.poke(0.U); cmd.bits.base.poke(base.U); cmd.bits.stride.poke(stride.U)
          cmd.bits.rows.poke(n.U); cmd.bits.groups.poke(g.U); cmd.bits.transpose.poke(trans.B); cmd.bits.zero.poke(zero.B)
          cmd.valid.poke(true.B); cmd.ready.expect(true.B); d.clock.step(); cmd.valid.poke(false.B)
          val pending = scala.collection.mutable.ArrayBuffer.empty[(BigInt, Int)]
          var requests = 0
          var tick = 0
          while (!d.control.done.valid.peek().litToBoolean && tick < 2000) {
            req.ready.poke((tick % 4 != 0).B)
            val answer = pending.nonEmpty && (tick % 7 == 0 || pending.size >= 6)
            resp.valid.poke(answer.B)
            if (answer) {
              val (tag, start) = pending.remove(if (tick % 2 == 0) pending.size - 1 else 0)
              resp.bits.ReseponseSourceID.poke(tag.U)
              resp.bits.ReseponseData.poke((0 until beat).foldLeft(BigInt(0))((v, i) => v | BigInt(byte(start+i)) << (8*i)).U)
              if (!resp.ready.peek().litToBoolean) pending.prepend((tag, start))
            }
            if (req.valid.peek().litToBoolean && req.ready.peek().litToBoolean) {
              requests += 1
              assert(!zero)
              val addr = req.bits.RequestAddr.peek().litValue.toInt
              assert(addr % beat == 0)
              pending += ((req.bits.RequestSourceID.peek().litValue, addr))
            }
            d.clock.step(); tick += 1
          }
          assert(tick < 2000 && pending.isEmpty)
          if (!zero && !trans && stride == g && base % beat == 0)
            assert(requests == (n*g + beat - 1) / beat)
          resp.valid.poke(false.B); d.clock.step(2); d.control.done.valid.expect(true.B)
          d.control.done.ready.poke(true.B); d.clock.step(); d.control.done.ready.poke(false.B)
          for (r <- 0 until n; c <- 0 until g) expected(r)(c) = if (zero) 0 else byte(base + (if (trans) c*stride+r else r*stride+c))
          for (r <- 0 until rows by profile.Matrix_MN; c <- 0 until groups by perRead) {
            d.read.valid.poke(true.B); d.read.bits.row.poke(r.U); d.read.bits.group.poke(c.U); d.clock.step()
            for (lane <- 0 until profile.Matrix_MN) {
              val word = (0 until perRead).foldLeft(BigInt(0))((v,i) => v | BigInt(expected(r+lane)(c+i)) << (8*i))
              d.data(lane).expect(word.U)
            }
          }
          d.read.valid.poke(false.B)
        }
        def store(n: Int, g: Int, stride: Int, trans: Boolean): Unit = {
          val cmd = d.store.command
          val req = d.writes.Request.head
          val ack = d.writes.Response.head
          val base = 0x2000
          val image = scala.collection.mutable.Map.empty[Int, BigInt].withDefaultValue(BigInt(0))
          for (r <- 0 until n; c <- 0 until g) {
            val a = base + (if (trans) c * stride + r else r * stride + c)
            val line = a - a % beat
            image(line) |= BigInt(expected(r)(c)) << (8 * (a % beat))
          }
          cmd.bits.regId.poke(0.U)
          cmd.bits.base.poke(base.U)
          cmd.bits.stride.poke(stride.U)
          cmd.bits.rows.poke(n.U)
          cmd.bits.groups.poke(g.U)
          cmd.bits.transpose.poke(trans.B)
          cmd.bits.zero.poke(false.B)
          cmd.valid.poke(true.B)
          cmd.ready.expect(true.B)
          d.clock.step()
          cmd.valid.poke(false.B)
          val pending = scala.collection.mutable.ArrayBuffer.empty[BigInt]
          var stalled = Option.empty[(Int, BigInt, BigInt)]
          var tick = 0
          while (!d.store.done.valid.peek().litToBoolean && tick < 3000) {
            req.ready.poke((tick % 7 >= 3).B)
            val answer = pending.nonEmpty && tick % 3 == 0
            ack.valid.poke(answer.B)
            if (answer) {
              ack.bits.ReseponseSourceID.poke(pending.remove(pending.size - 1).U)
              ack.ready.expect(true.B)
            }
            if (req.valid.peek().litToBoolean) {
              val address = req.bits.RequestAddr.peek().litValue.toInt
              val data = req.bits.RequestData.peek().litValue
              val id = req.bits.RequestSourceID.peek().litValue
              req.bits.RequestMask.expect(((BigInt(1) << beat) - 1).U)
              req.bits.RequestType_isWrite.expect(true.B)
              assert(stalled.forall(_ == ((address, data, id))))
              if (req.ready.peek().litToBoolean) {
                assert(image.remove(address).contains(data), s"Unexpected SS line at $address, n=$n g=$g stride=$stride transpose=$trans")
                assert(!pending.contains(id))
                pending += id
                stalled = None
              } else stalled = Some((address, data, id))
            } else assert(stalled.isEmpty)
            d.clock.step()
            tick += 1
          }
          assert(tick < 3000 && pending.isEmpty && image.isEmpty)
          ack.valid.poke(false.B)
          d.clock.step(2)
          d.store.done.valid.expect(true.B)
          d.store.done.ready.poke(true.B)
          d.clock.step()
          d.store.done.ready.poke(false.B)
        }
        load(rows, groups, 61, groups, false)
        store(rows, groups, groups, false)
        store(rows, groups, rows + beat, true)
        load(rows, groups, 128, groups, false)
        store(rows, groups, beat, false)
        load(rows - 1, groups, 256, groups, false)
        store(rows - 1, groups, groups, false)
        for (g <- Seq(1, 2, 3, 4, 5, 7)) {
          load(71, g, 64, g, false)
          store(71, g, g, false)
          store(71, g, beat * 2, false)
          store(beat, g, beat, true)
          store(71, g, 71, true)
          store(beat - 1, g, beat, true)
        }
        store(0, groups, 0, false)
        store(rows, 0, 0, true)
        load(rows, groups, 13, rows + 3, true)
        load(71, 3, 123, 73, true)
        load(65, 2, 251, 0, true)
        load(5, 3, 253, 13, false)
        store(rows, groups, groups, false)
        load(rows, groups, 0, 0, false, zero = true)
        store(rows, groups, groups, false)
      }
    }
  }
}
