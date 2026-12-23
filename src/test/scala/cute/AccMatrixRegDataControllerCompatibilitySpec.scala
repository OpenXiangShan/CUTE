package cute

import chisel3._
import chiseltest._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

class AccMatrixRegDataControllerCompatibilitySpec extends AnyFlatSpec with ChiselScalatestTester {
  import LoaderBankedWriteTestUtils._

  behavior of "AccMatrixReg data-controller compatibility"

  it should "preserve single-row writes, task response, parity addressing, and one-cycle reads" in {
    implicit val p: Parameters = parameters
    test(new AccMatrixReg(0)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      clearCInputs(dut)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      val io = dut.io.MatrixRegIO
      val dataEven = BigInt("6a" * dut.AccMatrixRegEntryByteSize, 16)
      val dataOdd = BigInt("b5" * dut.AccMatrixRegEntryByteSize, 16)
      Seq((2, dataEven), (3, dataOdd)).foreach { case (addr, data) =>
        io.FromDataController.ReadWriteRequest.poke(2.U)
        io.FromDataController.WriteBankAddr(0).valid.poke(true.B)
        io.FromDataController.WriteBankAddr(0).bits.poke(addr.U)
        io.FromDataController.WriteRequestData(0).valid.poke(true.B)
        io.FromDataController.WriteRequestData(0).bits.poke(data.U)
        io.FromDataController.ReadWriteResponse.expect(2.U)
        dut.clock.step()
        clearCInputs(dut)
      }

      Seq((2, dataEven), (3, dataOdd)).foreach { case (addr, expected) =>
        io.FromDataController.ReadWriteRequest.poke(1.U)
        io.FromDataController.ReadBankAddr(0).valid.poke(true.B)
        io.FromDataController.ReadBankAddr(0).bits.poke(addr.U)
        io.FromDataController.ReadWriteResponse.expect(1.U)
        dut.clock.step()
        io.FromDataController.ReadWriteRequest.poke(0.U)
        io.FromDataController.ReadBankAddr(0).valid.poke(false.B)
        io.FromDataController.ReadResponseData(0).valid.expect(true.B)
        io.FromDataController.ReadResponseData(0).bits.expect(expected.U)
      }
    }
  }
}

class MmaTileSpec extends AnyFlatSpec with ChiselScalatestTester {
  it should "keep logical operands and physical ACC blocks in order across tails, stalls and reset" in {
    implicit val p: Parameters = LoaderBankedWriteTestUtils.parameters
    test(new CDataController) { dut =>
      val io = dut.io
      val cfg = io.ConfigInfo
      val port = io.FromMatrixRegIO
      val random = new Random(517)
      val side = dut.Matrix_MN
      val pitch = dut.Tensor_MN / side
      def allow(value: Boolean): Unit = {
        io.ComputeGo.poke(value.B)
        io.Matrix_C.ready.poke(value.B)
      }
      def start(m: Int, n: Int, groups: Int): Unit = {
        cfg.MicroTaskReady.expect(true.B)
        cfg.MicroTaskValid.poke(true.B)
        cfg.MatrixRegTensor_M.poke(m.U)
        cfg.MatrixRegTensor_N.poke(n.U)
        cfg.MatrixRegTensor_K.poke(groups.U)
        dut.clock.step()
        cfg.MicroTaskValid.poke(false.B)
        dut.clock.step()
      }
      allow(true)
      start(15, 16, 2)
      dut.clock.step()
      dut.reset.poke(true.B)
      dut.clock.step()
      dut.reset.poke(false.B)

      def run(m: Int, n: Int, groups: Int, stalls: Boolean): Unit = {
        val rows = (m + side - 1) / side
        val cols = (n + side - 1) / side
        val order = for {
          k <- 0 until groups
          r <- 0 until rows
          j <- 0 until cols
          c = if (r % 2 == 0) j else cols - j - 1
        } yield (r, c, k, r * pitch + (c ^ (r & 1)))
        start(m, n, groups)
        val pending = mutable.Queue.empty[(Int, Int)]
        var reads, writes, cycle = 0
        while (!cfg.MicroTaskEndValid.peek().litToBoolean && cycle < 1000) {
          val go = !stalls || random.nextInt(4) != 0
          allow(go)
          val writing = pending.headOption.exists(_._1 <= cycle) && (!stalls || random.nextBoolean())
          io.ResultMatrix_D.valid.poke(writing.B)
          io.ResultMatrix_D.ready.expect(true.B)
          val reading = io.block.valid.peek().litToBoolean && go
          port.ReadBankAddr.foreach(_.valid.expect(reading.B))
          port.WriteBankAddr.foreach(_.valid.expect(writing.B))
          if (reading) {
            val (r, c, k, address) = order(reads)
            io.block.bits.row.expect(r.U)
            io.block.bits.column.expect(c.U)
            io.block.bits.k.expect(k.U)
            io.block.bits.lastK.expect((k == groups - 1).B)
            io.block.bits.last.expect((reads == order.size - 1).B)
            port.ReadBankAddr.foreach(_.bits.expect(address.U))
            assert(!pending.exists(_._2 == address))
            if (writing) assert(((address ^ pending.head._2) & 1) == 1)
            if (!stalls) {
              val count = rows * cols
              assert(cycle == k * math.max(12, (count + 1) & ~1) + reads % count)
            }
            pending.enqueue((cycle + 11, address))
            reads += 1
          }
          if (writing) {
            val (_, address) = pending.dequeue()
            port.WriteBankAddr.foreach(_.bits.expect(address.U))
            writes += 1
          }
          dut.clock.step()
          cycle += 1
        }
        assert(reads == order.size && writes == order.size && pending.isEmpty)
        io.ResultMatrix_D.valid.poke(false.B)
        for (_ <- 0 until 2) {
          cfg.MicroTaskEndValid.expect(true.B)
          port.ReadBankAddr.head.valid.expect(false.B)
          port.WriteBankAddr.head.valid.expect(false.B)
          dut.clock.step()
        }
        cfg.MicroTaskEndReady.poke(true.B)
        dut.clock.step()
        cfg.MicroTaskEndReady.poke(false.B)
      }

      for ((m, n, k) <- Seq((0, 9, 2), (9, 0, 1), (9, 7, 0), (1, 1, 2),
        (9, 10, 2), (8, 88, 2), (24, 40, 2), (32, 48, 2), (127, 9, 1));
           stalls <- Seq(false, true)) run(m, n, k, stalls)
    }
  }
}
