package cute

import chisel3._
import chiseltest._
import org.chipsalliance.cde.config.{Config, Parameters}
import org.scalatest.flatspec.AnyFlatSpec
import utility._


class ABLocalMmuPriorityHarness(implicit p: Parameters) extends CuteModule {
  val io = IO(new Bundle {
    val aConfig = Flipped(new TrLoadTaskConfigIO)
    val bConfig = Flipped(new TrLoadTaskConfigIO)
    val llc = Flipped(new MMU2TLIO)
    val aPerf = Output(new TrLoadPerfProbe)
    val bPerf = Output(new TrLoadPerfProbe)
    val localPerf = Output(new LocalMMUPerfProbe)
    val aRequestValid = Output(UInt(8.W))
    val bRequestValid = Output(UInt(8.W))
    val bRequestAddress = Output(Vec(8, UInt(64.W)))
    val bRequestSourceId = Output(Vec(8, UInt(64.W)))
  })

  private val trLoader0 = Module(TrLoaderBackend(0, legacy = false))
  private val trLoader1 = Module(TrLoaderBackend(1, legacy = false))
  private val localMmu = Module(new LocalMMU)

  trLoader0.io.ConfigInfo <> io.aConfig
  trLoader1.io.ConfigInfo <> io.bConfig
  trLoader0.io.LocalMMUIO <> localMmu.io.trLoader0Memory
  trLoader1.io.LocalMMUIO <> localMmu.io.trLoader1Memory
  localMmu.io.LastLevelCacheTLIO <> io.llc
  trLoader0.io.lines.foreach(_.ready := true.B)
  trLoader1.io.lines.foreach(_.ready := true.B)

  private def tieOffSource(source: LocalMMUIO): Unit = {
    source.Request.foreach { request =>
      request.valid := false.B
      request.bits := 0.U.asTypeOf(request.bits)
    }
    source.Response.foreach(_.ready := false.B)
  }

  tieOffSource(localMmu.io.trStorer0Memory)
  tieOffSource(localMmu.io.scaleStorer0Memory)
  tieOffSource(localMmu.io.accLoader0Memory)
  tieOffSource(localMmu.io.accStorer0Memory)
  tieOffSource(localMmu.io.scaleLoader0Memory)
  tieOffSource(localMmu.io.scaleLoader1Memory)

  io.aPerf := trLoader0.io.perfProbe
  io.bPerf := trLoader1.io.perfProbe
  io.localPerf := localMmu.io.perfProbe
  io.aRequestValid := VecInit(trLoader0.io.LocalMMUIO.Request.map(_.valid)).asUInt
  io.bRequestValid := VecInit(trLoader1.io.LocalMMUIO.Request.map(_.valid)).asUInt
  for (bank <- 0 until 8) {
    io.bRequestAddress(bank) := trLoader1.io.LocalMMUIO.Request(bank).bits.RequestAddr
    io.bRequestSourceId(bank) := trLoader1.io.LocalMMUIO.Request(bank).bits.RequestSourceID
  }
}

class MultiChannelTRLoadPerfectBatchSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "MultiChannelTrLoader perfect batches"

  private def testParams(seedEnabled: Boolean = true): Parameters = new Config((_, _, _) => {
    case PerfCounterOptionsKey => PerfCounterOptions(
      enablePerfPrint = false,
      enablePerfDB = false,
      perfLevel = XSPerfLevel.NORMAL,
      perfDBHartID = 0)
    case CuteParamsKey => CuteParams(
      profile = CuteParams.CUTE_8Tops_128SCP.profile.copy(Debug = CuteDebugParams.NoDebug).withChannels("A8B8CL8CS8"),
      L2NBanks = 8,
      EnableDifftest = false
    )
  })
  private implicit val params: Parameters = testParams()

  private def clearLlc(io: MMU2TLIO, banks: Int): Unit = {
    io.ConherentRequsetSourceID.valid.poke(false.B)
    io.ConherentRequsetSourceID.bits.poke(0.U)
    io.nonConherentRequsetSourceID.valid.poke(false.B)
    io.nonConherentRequsetSourceID.bits.poke(0.U)
    for (bank <- 0 until banks) {
      io.Request(bank).ready.poke(true.B)
      io.Response(bank).valid.poke(false.B)
      io.Response(bank).bits.ReseponseData.poke(0.U)
      io.Response(bank).bits.ReseponseConherent.poke(true.B)
      io.Response(bank).bits.ReseponseSourceID.poke(0.U)
    }
  }

  private def configureAConfig(
    config: TrLoadTaskConfigIO,
    rows: Int = 8,
    kBeatCount: Int = ABPerfectBatchTestUtils.KBeatCount,
    baseAddress: BigInt = ABPerfectBatchTestUtils.BaseAddress,
    rowStride: BigInt = ABPerfectBatchTestUtils.RowStride
  ): Unit = {
    config.Tensor.baseVaddr.poke(
      baseAddress.U)
    config.Tensor.stride.poke(
      rowStride.U)
    config.Tensor.widths.poke(Bundles.MSew.e8)
    config.Tensor.HasTail.poke(false.B)
    config.Tensor.TailByteMask.poke(0.U)
    config.Tensor.K_Beat_Count.poke(kBeatCount.U)
    config.LoadTaskInfo.Is_ZeroLoad.poke(false.B)
    config.LoadTaskInfo.Is_RepeatRowLoad.poke(false.B)
    config.LoadTaskInfo.Is_FullLoad.poke(true.B)
    config.MatrixRegTensor_M.poke(rows.U)
    config.MatrixRegTensor_K.poke(64.U)
    config.MatrixRegId.poke(0.U)
    config.Conherent.poke(true.B)
    config.Is_Transpose.poke(false.B)
    config.MicroTaskValid.poke(false.B)
    config.MicroTaskEndReady.poke(true.B)
  }

  it should "keep trLoader0 and trLoader1 independent while LocalMMU enforces A priority" in {
    test(new ABLocalMmuPriorityHarness)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        configureAConfig(dut.io.aConfig)
        configureAConfig(dut.io.bConfig)
        clearLlc(dut.io.llc, 8)
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)

        for (bank <- 0 until 8) {
          dut.io.llc.Request(bank).ready.poke(false.B)
        }
        dut.io.aConfig.MicroTaskValid.poke(true.B)
        dut.io.bConfig.MicroTaskValid.poke(true.B)
        dut.clock.step()
        dut.io.aConfig.MicroTaskValid.poke(false.B)
        dut.io.bConfig.MicroTaskValid.poke(false.B)

        var waitCycles = 0
        while ((dut.io.aRequestValid.peek().litValue != 0xff ||
            dut.io.bRequestValid.peek().litValue != 0xff) && waitCycles < 10) {
          dut.clock.step()
          waitCycles += 1
        }
        dut.io.aRequestValid.expect("hff".U)
        dut.io.bRequestValid.expect("hff".U)
        val heldB = (0 until 8).map { bank =>
          (dut.io.bRequestAddress(bank).peek().litValue,
            dut.io.bRequestSourceId(bank).peek().litValue)
        }

        dut.io.localPerf.offered(LocalMMUSourceClass.TrLoader0).expect(8.U)
        dut.io.localPerf.offered(LocalMMUSourceClass.TrLoader1).expect(8.U)
        dut.io.localPerf.issued(LocalMMUSourceClass.TrLoader0).expect(0.U)
        dut.io.localPerf.issued(LocalMMUSourceClass.TrLoader1).expect(0.U)
        dut.io.localPerf.priorityBlocked(LocalMMUSourceClass.TrLoader1).expect("hff".U)
        for (lane <- 0 until 8) {
          dut.io.localPerf.selectedOwner(lane).expect(LocalMMUSourceClass.TrLoader0.U)
          dut.io.llc.Request(lane).valid.expect(true.B)
          dut.io.llc.Request(lane).bits.isA.expect(true.B)
          assert((dut.io.llc.Request(lane).bits.RequestSourceID.peek().litValue & 7) == 0,
            s"LLC lane $lane did not carry the A source tag")
        }

        for (bank <- 0 until 8) {
          dut.io.llc.Request(bank).ready.poke(true.B)
        }
        dut.io.localPerf.issued(LocalMMUSourceClass.TrLoader0).expect(8.U)
        dut.io.localPerf.issued(LocalMMUSourceClass.TrLoader1).expect(0.U)
        dut.clock.step()

        dut.io.aPerf.loadTotalFired.expect(8.U)
        dut.io.bPerf.loadTotalFired.expect(0.U)
        dut.io.bRequestValid.expect("hff".U)
        for (bank <- 0 until 8) {
          dut.io.bRequestAddress(bank).expect(heldB(bank)._1.U)
          dut.io.bRequestSourceId(bank).expect(heldB(bank)._2.U)
        }
      }
  }
}
