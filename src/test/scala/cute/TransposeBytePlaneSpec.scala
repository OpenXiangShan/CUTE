package cute

import chisel3._
import chiseltest._
import org.chipsalliance.cde.config.{Config, Parameters}
import org.scalatest.flatspec.AnyFlatSpec
import scala.collection.mutable
import scala.util.Random

object TransposeTestParams {
  def apply(banks: Int, mode: String = "8", diff: Boolean = false): Parameters =
    new Config((_, _, _) => {
      case utility.PerfCounterOptionsKey => utility.PerfCounterOptions(
        enablePerfPrint = false, enablePerfDB = false,
        perfLevel = utility.XSPerfLevel.NORMAL, perfDBHartID = 0)
      case CuteParamsKey => (if (banks == 8) CuteParams.CUTE_8Tops_128SCP else CuteParams.CUTE_2Tops).copy(
        Debug = CuteDebugParams.NoDebug, EnableDifftest = diff,
        LoaderBridgeChannelConfig = s"A${mode}B${mode}CLLCSL")
    })
}

/** Score the production FU's complete lines before the shared SRAM scatter.
  * The oracle follows memory addresses, independently of the source ID encoding.
  */
class TransposeBytePlaneSpec extends AnyFlatSpec with ChiselScalatestTester {
  for ((banks, mode) <- Seq(4 -> "1", 4 -> "4", 8 -> "L", 8 -> "8"); unit <- 0 to 1) {
    it should s"commit complete lines under stalls for TL$unit with $banks banks mode $mode" in {
      val preset = TransposeTestParams(banks, mode)
      // The 17-element e32 ordinary row occupies 68 bytes. Use two legal
      // beats so the tail exercises column 64 without wrapping the TR row.
      val params = preset.alterPartial {
        case CuteParamsKey => preset(CuteParamsKey).copy(Tensor_K = 128)
      }
      test(new TrLineLoader(unit, mode == "L")(params))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
          val cfg = dut.io.ConfigInfo
          val mmu = dut.io.LocalMMUIO
          val rng = new Random(514 + banks + unit)
          cfg.MicroTaskValid.poke(false.B)
          cfg.MicroTaskEndReady.poke(false.B)
          cfg.Conherent.poke(true.B)
          cfg.MatrixRegId.poke(0.U)
          cfg.LoadTaskInfo.Is_FullLoad.poke(true.B)
          cfg.LoadTaskInfo.Is_ZeroLoad.poke(false.B)
          cfg.LoadTaskInfo.Is_RepeatRowLoad.poke(false.B)
          cfg.PrefetchTaskId.foreach(_.poke(0.U))
          cfg.PrefetchStream.foreach(_.poke(0.U))
          mmu.Request.foreach(_.ready.poke(false.B))
          mmu.Response.foreach(_.valid.poke(false.B))
          dut.io.lines.foreach(_.ready.poke(false.B))
          dut.reset.poke(true.B)
          dut.clock.step(2)
          dut.reset.poke(false.B)

          for (n <- Seq(1, 2, 4, 8); trans <- Seq(false, true) if !trans || unit == 0;
               (height, width) <- Seq((0, 0), (1, 1), (7, 9), (9, 17),
                 ((128 / n) - 1, if (trans) 127 else 128 / n),
                 (128 / n, if (trans) 128 else 128 / n))) {
            val base = 4096
            val stride = 640
            val beats = (width * n + 127) / 128
            val tail = width * n % 128
            require(if (trans) height * n <= 2 * dut.Tensor_K && width <= dut.Tensor_MN
                    else width * n <= 2 * dut.Tensor_K && height <= dut.Tensor_MN)
            val goal = (for (r <- 0 until height; k <- 0 until beats) yield (r, k)).toSet
            val requests = mutable.Set.empty[(Int, Int)]
            val commits = mutable.Set.empty[(Int, Int)]
            case class Reply(id: BigInt, row: Int, beat: Int)
            val pending = Array.fill(banks)(mutable.ArrayBuffer.empty[Reply])
            val offered = Array.fill[Option[Reply]](banks)(None)
            def data(r: Int, k: Int): BigInt = (0 until 64).foldLeft(BigInt(0)) { (v, i) =>
              v | (BigInt((r * 37 + k * 67 + i * 53 + 0x81) & 255) << (8 * i))
            }
            cfg.MicroTaskReady.expect(true.B)
            cfg.Is_Transpose.poke(trans.B)
            cfg.MatrixRegTensor_M.poke(height.U)
            cfg.MatrixRegTensor_K.poke(beats.U)
            cfg.Tensor.baseVaddr.poke(base.U)
            cfg.Tensor.stride.poke(stride.U)
            cfg.Tensor.K_Beat_Count.poke(beats.U)
            cfg.Tensor.widths.poke(Map(1 -> 7, 2 -> 0, 4 -> 1, 8 -> 2)(n).U)
            cfg.Tensor.HasTail.poke((tail != 0).B)
            cfg.Tensor.TailByteMask.poke(((tail + 1) / 2).U)
            cfg.Tensor.oddE4Tail.poke((tail % 2 != 0).B)
            cfg.MicroTaskValid.poke(true.B)
            dut.clock.step()
            cfg.MicroTaskValid.poke(false.B)
            var cycles = 0
            while (!cfg.MicroTaskEndValid.peek().litToBoolean && cycles < 4000) {
              for (i <- 0 until banks) {
                mmu.Request(i).ready.poke((rng.nextInt(4) != 0).B)
                if (offered(i).isEmpty && pending(i).nonEmpty && rng.nextInt(4) != 0)
                  offered(i) = Some(pending(i).remove(rng.nextInt(pending(i).size)))
                val rsp = mmu.Response(i)
                rsp.valid.poke(offered(i).nonEmpty.B)
                offered(i).foreach { x =>
                  rsp.bits.ReseponseSourceID.poke(x.id.U)
                  rsp.bits.ReseponseData.poke(data(x.row, x.beat).U)
                  rsp.bits.ReseponseConherent.poke(true.B)
                }
              }
              dut.io.lines.foreach(_.ready.poke((rng.nextInt(4) != 0).B))
              for (i <- 0 until banks) {
                if (offered(i).nonEmpty && mmu.Response(i).ready.peek().litToBoolean) offered(i) = None
                val req = mmu.Request(i)
                if (req.valid.peek().litToBoolean && req.ready.peek().litToBoolean) {
                  val offset = req.bits.RequestAddr.peek().litValue.toInt - base
                  assert(offset >= 0 && offset % 64 == 0)
                  val row = offset / stride
                  val k = (offset % stride) / 64
                  assert(goal((row, k)) && requests.add((row, k)))
                  pending(i) += Reply(req.bits.RequestSourceID.peek().litValue, row, k)
                }
              }
              for (line <- dut.io.lines if line.valid.peek().litToBoolean && line.ready.peek().litToBoolean) {
                val y = line.bits.position.row.peek().litValue.toInt
                val x = line.bits.position.column.peek().litValue.toInt
                val (r, k) = if (trans) (x / n, y * n / 128) else (y, x / 128)
                assert(if (trans) x % n == 0 && y % (128 / n) == 0 else x % 128 == 0)
                line.bits.position.transpose.expect(trans.B)
                assert(requests((r, k)) && commits.add((r, k)),
                  s"row=$r beat=$k y=$y x=$x cycle=$cycles shape=$height,$width nibbles=$n transpose=$trans")
                line.bits.data.expect(data(r, k).U)
                val valid = if (tail != 0 && k == beats - 1) tail else 128
                line.bits.mask.expect(((BigInt(1) << valid) - 1).U)
              }
              dut.clock.step()
              cycles += 1
            }
            assert(cycles < 4000 && commits == goal && requests == goal)
            assert(pending.forall(_.isEmpty) && offered.forall(_.isEmpty))
            mmu.Response.foreach(_.valid.poke(false.B))
            dut.clock.step(3)
            cfg.MicroTaskEndValid.expect(true.B)
            cfg.MicroTaskEndReady.poke(true.B)
            dut.clock.step()
            cfg.MicroTaskEndReady.poke(false.B)
          }
        }
    }
  }
}
