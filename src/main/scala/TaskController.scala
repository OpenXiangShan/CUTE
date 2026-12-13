package cute

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import freechips.rocketchip.util._
import cute.Bundles._
import difftest._
import utility.ChiselDB
import xscache.coupledL2.prefetch.{
  MatrixPrefetchControl,
  MatrixPrefetchDesc,
  MatrixPrefetchStream,
  MatrixPrefetchTagCodec
}

class TaskControllerIO(implicit p: Parameters) extends CuteBundle {
  val ygjkctrl = Flipped(new YGJKControl)
  val ADC_MicroTask_Config = new ADCMicroTaskConfigIO
  val BDC_MicroTask_Config = new BDCMicroTaskConfigIO
  val ASC_MicroTask_Config = Option.when(cuteMatrixExtension.enableScalingFactor)(new ASCMicroTaskConfigIO)
  val BSC_MicroTask_Config = Option.when(cuteMatrixExtension.enableScalingFactor)(new BSCMicroTaskConfigIO)
  val CDC_MicroTask_Config = new CDCMicroTaskConfigIO
  val trLoader0Config = new TrLoadTaskConfigIO
  val trLoader1Config = new TrLoadTaskConfigIO
  val ASL_MicroTask_Config = Option.when(cuteMatrixExtension.enableScalingFactor)(new ASLMicroTaskConfigIO)
  val BSL_MicroTask_Config = Option.when(cuteMatrixExtension.enableScalingFactor)(new BSLMicroTaskConfigIO)
  val accMemoryConfig = new AccMemoryTaskConfigIO
  val trStorer0 = new TrStoreControlIO
  val MTE_MicroTask_Config = new MTEMicroTaskConfigIO
  val DebugTimeStampe = Input(UInt(32.W))
  val perfProbe = Output(new TaskControllerPerfProbe)
  val matrixPrefetch = Option.when(EnableMatrixPrefetch)(Output(new MatrixPrefetchControl))
}

abstract class BaseTaskController(implicit p: Parameters) extends CuteModule {
  val io = IO(new TaskControllerIO)
}

object TaskCtrlOpKind extends ChiselEnum {
  val NopLike, LoadA, LoadB, LoadC, Compute, Store, Release, ZeroAcc, ZeroTr = Value
}

class TaskController(implicit p: Parameters) extends BaseTaskController {
  dontTouch(io)

  // Admit in order, issue the oldest ready task, and retire from the head.
  // Memory order is independent of register lifetimes and TR port occupancy.
  private val WinDepth = TaskCtrlIssueWindowDepth
  private val SlotIdxWidth = log2Ceil(WinDepth)
  private val WinCountWidth = log2Ceil(WinDepth + 1)
  private val SeqIdWidth = 16

  // ===================== Default output assignments =====================
  io.trStorer0.command.valid := false.B
  io.trStorer0.command.bits := 0.U.asTypeOf(io.trStorer0.command.bits)
  io.trStorer0.done.ready := false.B
  io.ygjkctrl.mrelease.valid := false.B
  io.ygjkctrl.mrelease.bits := 0.U.asTypeOf(new MreleaseIO)

  io.ADC_MicroTask_Config.dataType := 0.U
  io.ADC_MicroTask_Config.MatrixRegTensor_M := 0.U
  io.ADC_MicroTask_Config.MatrixRegTensor_K := 0.U
  io.ADC_MicroTask_Config.MatrixRegTensor_N := 0.U
  io.ADC_MicroTask_Config.MatrixRegId := 0.U
  io.ADC_MicroTask_Config.Is_Transpose := false.B
  io.ADC_MicroTask_Config.MicroTaskValid := false.B
  io.ADC_MicroTask_Config.MicroTaskEndReady := false.B

  io.ASC_MicroTask_Config.foreach { cfg =>
    cfg.MatrixRegTensor_M := 0.U
    cfg.MatrixRegTensor_K := 0.U
    cfg.MatrixRegTensor_N := 0.U
    cfg.MatrixRegId := 0.U
    cfg.computeType := MteComputeType.ComputeTypeUndef
    cfg.Is_Transpose := false.B
    cfg.MicroTaskValid := false.B
    cfg.MicroTaskEndReady := true.B
  }

  io.BDC_MicroTask_Config.dataType := 0.U
  io.BDC_MicroTask_Config.MatrixRegTensor_M := 0.U
  io.BDC_MicroTask_Config.MatrixRegTensor_K := 0.U
  io.BDC_MicroTask_Config.MatrixRegTensor_N := 0.U
  io.BDC_MicroTask_Config.MatrixRegId := 0.U
  io.BDC_MicroTask_Config.Is_Transpose := false.B
  io.BDC_MicroTask_Config.MicroTaskValid := false.B
  io.BDC_MicroTask_Config.MicroTaskEndReady := false.B

  io.BSC_MicroTask_Config.foreach { cfg =>
    cfg.MatrixRegTensor_M := 0.U
    cfg.MatrixRegTensor_K := 0.U
    cfg.MatrixRegTensor_N := 0.U
    cfg.MatrixRegId := 0.U
    cfg.computeType := MteComputeType.ComputeTypeUndef
    cfg.Is_Transpose := false.B
    cfg.MicroTaskValid := false.B
    cfg.MicroTaskEndReady := true.B
  }

  io.CDC_MicroTask_Config.ApplicationTensor_C.dataType := 0.U
  io.CDC_MicroTask_Config.ApplicationTensor_D.dataType := 0.U
  io.CDC_MicroTask_Config.MatrixRegTensor_M := 0.U
  io.CDC_MicroTask_Config.MatrixRegTensor_K := 0.U
  io.CDC_MicroTask_Config.MatrixRegTensor_N := 0.U
  io.CDC_MicroTask_Config.MatrixRegId := 0.U
  io.CDC_MicroTask_Config.Is_Transpose := false.B
  io.CDC_MicroTask_Config.Is_AfterOps_Tile := false.B
  io.CDC_MicroTask_Config.Is_Reorder_Only_Ops := false.B
  io.CDC_MicroTask_Config.Is_EasyScale_Only_Ops := false.B
  io.CDC_MicroTask_Config.Is_VecFIFO_Ops := false.B
  io.CDC_MicroTask_Config.MicroTaskValid := false.B
  io.CDC_MicroTask_Config.MicroTaskEndReady := false.B
  io.CDC_MicroTask_Config.MicroTask_TEComputeEndReady := false.B
  if (EnableDifftest) {
    io.CDC_MicroTask_Config.pc.get := 0.U
    io.CDC_MicroTask_Config.coreid.get := 0.U
  }

  for (cfg <- Seq(io.trLoader0Config, io.trLoader1Config)) {
    cfg.Tensor := 0.U.asTypeOf(cfg.Tensor)
    cfg.LoadTaskInfo := 0.U.asTypeOf(cfg.LoadTaskInfo)
    cfg.MatrixRegTensor_M := 0.U
    cfg.MatrixRegTensor_K := 0.U
    cfg.MatrixRegId := 0.U
    cfg.Conherent := false.B
    cfg.Is_Transpose := false.B
    cfg.PrefetchTaskId.foreach(_ := 0.U)
    cfg.PrefetchStream.foreach(_ := MatrixPrefetchStream.none)
    cfg.MicroTaskValid := false.B
    cfg.MicroTaskEndReady := false.B
    cfg.pc.foreach(_ := 0.U)
    cfg.coreid.foreach(_ := 0.U)
  }

  io.ASL_MicroTask_Config.foreach { cfg =>
    cfg.ApplicationScale_A := 0.U.asTypeOf(cfg.ApplicationScale_A)
    cfg.MatrixRegTensor_M := 0.U
    cfg.MatrixRegTensor_K := 0.U
    cfg.Conherent := false.B
    cfg.MicroTaskValid := false.B
    cfg.MicroTaskEndReady := false.B
  }

  io.BSL_MicroTask_Config.foreach { cfg =>
    cfg.ApplicationScale_B := 0.U.asTypeOf(cfg.ApplicationScale_B)
    cfg.MatrixRegTensor_N := 0.U
    cfg.MatrixRegTensor_K := 0.U
    cfg.Conherent := false.B
    cfg.MicroTaskValid := false.B
    cfg.MicroTaskEndReady := false.B
  }

  io.accMemoryConfig.ApplicationTensor_C := 0.U.asTypeOf(io.accMemoryConfig.ApplicationTensor_C)
  io.accMemoryConfig.ApplicationTensor_D := 0.U.asTypeOf(io.accMemoryConfig.ApplicationTensor_D)
  io.accMemoryConfig.LoadTaskInfo := 0.U.asTypeOf(io.accMemoryConfig.LoadTaskInfo)
  io.accMemoryConfig.Conherent := false.B
  io.accMemoryConfig.Is_Transpose := false.B
  io.accMemoryConfig.MatrixRegTensor_M := 0.U
  io.accMemoryConfig.MatrixRegTensor_N := 0.U
  io.accMemoryConfig.MatrixRegId := 0.U
  io.accMemoryConfig.PrefetchTaskId.foreach(_ := 0.U)
  io.accMemoryConfig.PrefetchStream.foreach(_ := MatrixPrefetchStream.none)
  io.accMemoryConfig.StoreTraceTag.foreach(_ := 0.U)
  io.accMemoryConfig.LoadMicroTaskValid := false.B
  io.accMemoryConfig.LoadMicroTaskEndReady := false.B
  io.accMemoryConfig.StoreMicroTaskValid := false.B
  io.accMemoryConfig.StoreMicroTaskEndReady := false.B
  if (EnableDifftest) {
    io.accMemoryConfig.pc.get := 0.U
    io.accMemoryConfig.coreid.get := 0.U
  }

  io.MTE_MicroTask_Config.MicroTaskValid := false.B
  io.MTE_MicroTask_Config.computeType := MteComputeType.ComputeTypeUndef
  io.perfProbe := 0.U.asTypeOf(new TaskControllerPerfProbe)
  io.matrixPrefetch.foreach(_ := 0.U.asTypeOf(new MatrixPrefetchControl))

  // ===================== ChiselDB event definitions =====================
  private val TileDimWidth = Bundles.Mtilex.width
  private val LoadFifoIdxWidth = 4
  private val ComputeFifoIdxWidth = 4
  private val StoreFifoIdxWidth = 4

  class LoadEventEntry extends Bundle {
    val eventType = UInt(4.W)
    val regId = UInt(4.W)
    val fifoIdx = UInt(LoadFifoIdxWidth.W)
    val needMask = UInt(3.W) // {C,B,A}
    val row = UInt(TileDimWidth.W)
    val column = UInt(TileDimWidth.W)
    val transpose = Bool()
    val isAcc = Bool()
    val slotId = UInt(SlotIdxWidth.W)
    val seqId = UInt(SeqIdWidth.W)
  }

  class ComputeEventEntry extends Bundle {
    val eventType = UInt(4.W)
    val aReg = UInt(4.W)
    val bReg = UInt(4.W)
    val cReg = UInt(4.W)
    val fifoIdx = UInt(ComputeFifoIdxWidth.W)
    val mtilem = UInt(TileDimWidth.W)
    val mtilen = UInt(TileDimWidth.W)
    val mtilek = UInt(TileDimWidth.W)
    val isMma = Bool()
    val isFp = Bool()
    val slotId = UInt(SlotIdxWidth.W)
    val seqId = UInt(SeqIdWidth.W)
  }

  class StoreEventEntry extends Bundle {
    val eventType = UInt(3.W)
    val regId = UInt(4.W)
    val fifoIdx = UInt(StoreFifoIdxWidth.W)
    val row = UInt(TileDimWidth.W)
    val column = UInt(TileDimWidth.W)
    val transpose = Bool()
    val isAcc = Bool()
    val slotId = UInt(SlotIdxWidth.W)
    val seqId = UInt(SeqIdWidth.W)
  }

  class ReleaseEventEntry extends Bundle {
    val eventType = UInt(2.W)
    val msync = UInt(CuteMsyncRegIdxWidth.W)
    val slotId = UInt(SlotIdxWidth.W)
    val seqId = UInt(SeqIdWidth.W)
  }

  private val loadEventTable = ChiselDB.createTable("CUTELoadEvent", new LoadEventEntry, basicDB = true)
  private val computeEventTable = ChiselDB.createTable("CUTEComputeEvent", new ComputeEventEntry, basicDB = true)
  private val storeEventTable = ChiselDB.createTable("CUTEStoreEvent", new StoreEventEntry, basicDB = true)
  private val releaseEventTable = ChiselDB.createTable("CUTEReleaseEvent", new ReleaseEventEntry, basicDB = true)
  private val matrixPrefetchDescTable = Option.when(EnableMatrixPrefetch)(
    ChiselDB.createTable("CUTEMatrixPrefetchDesc", new MatrixPrefetchDesc, basicDB = true)
  )
  // C stores are deliberately excluded from the L2 prefetch control path, but
  // still need an independent descriptor for complete trace reconstruction.
  private val cStoreDescTable = Option.when(EnableMatrixPrefetch)(
    ChiselDB.createTable("CUTECStoreDesc", new MatrixPrefetchDesc, basicDB = true)
  )
  private val cStoreDesc = Option.when(EnableMatrixPrefetch)(WireInit(0.U.asTypeOf(new MatrixPrefetchDesc)))
  private val cStoreDescEn = Option.when(EnableMatrixPrefetch)(WireInit(false.B))

  private val loadAllocateEvent = WireInit(0.U.asTypeOf(new LoadEventEntry))
  private val loadAllocateEventEn = WireInit(false.B)
  private val loadIssueEvent = WireInit(0.U.asTypeOf(new LoadEventEntry))
  private val loadIssueEventEn = WireInit(false.B)
  private val loadAFinishEvent = WireInit(0.U.asTypeOf(new LoadEventEntry))
  private val loadAFinishEventEn = WireInit(false.B)
  private val loadBFinishEvent = WireInit(0.U.asTypeOf(new LoadEventEntry))
  private val loadBFinishEventEn = WireInit(false.B)
  private val loadCFinishEvent = WireInit(0.U.asTypeOf(new LoadEventEntry))
  private val loadCFinishEventEn = WireInit(false.B)

  private val releaseIssueEvent = WireInit(0.U.asTypeOf(new ReleaseEventEntry))
  private val releaseIssueEventEn = WireInit(false.B)

  // Decode each AMU command once as it enters the issue window.
  private val decodedFifo = Module(new Queue(new AmuCtrlIO, DecodedAmuCtrlFIFODepth))
  decodedFifo.io.enq <> io.ygjkctrl.amuCtrl

  // TR and ACC occupy disjoint mask bits. ADC or a store releases src0,
  // BDC releases src1. MMA reads and updates its ACC in place, so RAW
  // and WAW dependencies both wait for the ACC writeback.
  class RegisterAccess extends Bundle {
    val src0 = UInt((TrMatrixRegCount + AccMatrixRegCount).W)
    val src1 = UInt(TrMatrixRegCount.W)
    val dst = UInt((TrMatrixRegCount + AccMatrixRegCount).W)
  }

  // ===================== Issue window state =====================
  class IssueWindowSlot extends Bundle {
    val valid = Bool()
    val issued = Bool()
    val completed = Bool()
    val src0Done = Bool()
    val src1Done = Bool()
    val waitCompleteMask = UInt(WinDepth.W)
    val waitSrc0Mask = UInt(WinDepth.W)
    val waitSrc1Mask = UInt(WinDepth.W)
    val opKind = TaskCtrlOpKind()
  }

  class IssueWindowPayload(implicit p: Parameters) extends CuteBundle {
    val ctrl = new AmuCtrlIO
    val access = new RegisterAccess
    val trLoadBeats = UInt(MatrixRegMaxTensorDimBitSize.W)
    val trTailBytes = UInt(log2Ceil(outsideDataWidthByte + 1).W)
    val trOddTail = Bool()
    val seqId = UInt(SeqIdWidth.W)
    val fifoIdx = UInt(4.W)
  }

  class FuTracker extends Bundle {
    val busy = Bool()
    val ownerSlot = UInt(SlotIdxWidth.W)
  }

  val slots = RegInit(VecInit(Seq.fill(WinDepth) {
    val slot = Wire(new IssueWindowSlot)
    slot := DontCare
    slot.valid := false.B
    slot
  }))
  // Enqueue initializes the payload before the corresponding slot becomes valid.
  val slotPayloads = Reg(Vec(WinDepth, new IssueWindowPayload))
  val winHead = RegInit(0.U(SlotIdxWidth.W))
  val winTail = RegInit(0.U(SlotIdxWidth.W))
  val winCount = RegInit(0.U(WinCountWidth.W))
  val seqIdAlloc = RegInit(0.U(SeqIdWidth.W))

  val loadFifoIdxAlloc = RegInit(0.U(LoadFifoIdxWidth.W))
  val computeIssueIdx = RegInit(0.U(ComputeFifoIdxWidth.W))
  val storeIssueIdx = RegInit(0.U(StoreFifoIdxWidth.W))

  val fuTrLoader0 = RegInit(0.U.asTypeOf(new FuTracker))
  val fuTrLoader1 = RegInit(0.U.asTypeOf(new FuTracker))
  val fuAccLoader0 = RegInit(0.U.asTypeOf(new FuTracker))
  val fuCompute = RegInit(0.U.asTypeOf(new FuTracker))
  val fuTrStorer0 = RegInit(0.U.asTypeOf(new FuTracker))
  val fuAccStorer0 = RegInit(0.U.asTypeOf(new FuTracker))


  private def decodeMma(ctrl: AmuCtrlIO): AmuMmaIO = ctrl.data.asTypeOf(new AmuMmaIO)
  private def decodeLsu(ctrl: AmuCtrlIO): AmuLsuIO = ctrl.data.asTypeOf(new AmuLsuIO)
  private def decodeArith(ctrl: AmuCtrlIO): AmuArithIO = ctrl.data.asTypeOf(new AmuArithIO)
  private def isMzeroLike(arith: AmuArithIO): Bool = arith.opType(8, 2) === "b1101110".U

  // Bound each physical footprint without a rows * stride multiplier. Both
  // dimensions fit in TileDimWidth, so even transposed tiles have < 512 rows.
  // A page holds a maximum-width row including beat rounding (4 KiB for e64).
  private def mayOverlap(a: AmuLsuIO, b: AmuLsuIO): Bool = {
    val pageBits = TileDimWidth + log2Ceil(math.max(8, ResultWidthByte))
    // Compare low page numbers modulo 2^16. Aliases only add dependencies.
    // Keep the full stride bound so a large stride covers the entire ring.
    def page(lsu: AmuLsuIO): UInt = lsu.baseAddr(pageBits + 15, pageBits)
    // floor(512 * stride / page size), plus the base offset and final row.
    def span(lsu: AmuLsuIO): UInt = (lsu.stride >> (pageBits - TileDimWidth)) +& 2.U
    (page(b) - page(a) <= span(a)) || (page(a) - page(b) <= span(b))
  }

  // ===================== Done handshakes (level-ready) =====================
  val trLoader0OwnerValid = fuTrLoader0.busy && slots(fuTrLoader0.ownerSlot).valid
  val trLoader1OwnerValid = fuTrLoader1.busy && slots(fuTrLoader1.ownerSlot).valid
  val accLoader0OwnerValid = fuAccLoader0.busy && slots(fuAccLoader0.ownerSlot).valid
  val trStorer0OwnerValid = fuTrStorer0.busy && slots(fuTrStorer0.ownerSlot).valid
  val accStorer0OwnerValid = fuAccStorer0.busy && slots(fuAccStorer0.ownerSlot).valid
  val computeOwnerValid = fuCompute.busy && slots(fuCompute.ownerSlot).valid

  io.trLoader0Config.MicroTaskEndReady := trLoader0OwnerValid
  io.trLoader1Config.MicroTaskEndReady := trLoader1OwnerValid
  io.accMemoryConfig.LoadMicroTaskEndReady := accLoader0OwnerValid
  io.accMemoryConfig.StoreMicroTaskEndReady := accStorer0OwnerValid
  io.trStorer0.done.ready := trStorer0OwnerValid
  io.ADC_MicroTask_Config.MicroTaskEndReady := computeOwnerValid
  io.BDC_MicroTask_Config.MicroTaskEndReady := computeOwnerValid
  io.CDC_MicroTask_Config.MicroTaskEndReady := computeOwnerValid

  val trLoader0Done = io.trLoader0Config.MicroTaskEndValid && io.trLoader0Config.MicroTaskEndReady
  val trLoader1Done = io.trLoader1Config.MicroTaskEndValid && io.trLoader1Config.MicroTaskEndReady
  val accLoader0Done = io.accMemoryConfig.LoadMicroTaskEndValid && io.accMemoryConfig.LoadMicroTaskEndReady
  val trStorer0Done = io.trStorer0.done.fire
  val accStorer0Done = io.accMemoryConfig.StoreMicroTaskEndValid && io.accMemoryConfig.StoreMicroTaskEndReady
  val storeDone = trStorer0Done || accStorer0Done
  when(io.trStorer0.done.valid) { assert(trStorer0OwnerValid, "TaskController: trStorer0 done without owner") }
  // Independent FU owners; all stores remain ordered by waitCompleteMask.
  assert(!(fuTrStorer0.busy && fuAccStorer0.busy), "TaskController: ordered stores must not overlap")
  val adcDone = io.ADC_MicroTask_Config.MicroTaskEndValid && io.ADC_MicroTask_Config.MicroTaskEndReady
  val bdcDone = io.BDC_MicroTask_Config.MicroTaskEndValid && io.BDC_MicroTask_Config.MicroTaskEndReady
  val cdcDone = io.CDC_MicroTask_Config.MicroTaskEndValid && io.CDC_MicroTask_Config.MicroTaskEndReady

  when(io.trLoader0Config.MicroTaskEndValid) {
    assert(trLoader0OwnerValid, "TaskController: trLoader0 done without valid owner")
  }
  when(io.trLoader1Config.MicroTaskEndValid) {
    assert(trLoader1OwnerValid, "TaskController: trLoader1 done without valid owner")
  }
  when(io.accMemoryConfig.LoadMicroTaskEndValid) {
    assert(accLoader0OwnerValid, "TaskController: accMemory-load done without valid owner")
  }
  when(io.accMemoryConfig.StoreMicroTaskEndValid) {
    assert(accStorer0OwnerValid, "TaskController: accMemory-store done without valid owner")
  }
  when(io.ADC_MicroTask_Config.MicroTaskEndValid) {
    assert(computeOwnerValid, "TaskController: ADC done without valid owner")
  }
  when(io.BDC_MicroTask_Config.MicroTaskEndValid) {
    assert(computeOwnerValid, "TaskController: BDC done without valid owner")
  }
  when(io.CDC_MicroTask_Config.MicroTaskEndValid) {
    assert(computeOwnerValid, "TaskController: CDC done without valid owner")
  }

  // ===================== Enqueue-side classification =====================
  val deqValid = decodedFifo.io.deq.valid
  val deqCtrl = decodedFifo.io.deq.bits
  val deqIsMma = deqCtrl.isMma()
  val deqIsArith = deqCtrl.isArith()
  val deqIsLsu = deqCtrl.isMls()
  val deqIsRelease = deqCtrl.isRelease()

  val deqMma = decodeMma(deqCtrl)
  val deqLsu = decodeLsu(deqCtrl)
  val deqArith = decodeArith(deqCtrl)

  val deqIsLoad = deqIsLsu && deqLsu.ls === 0.U
  val deqLoadSelOH = Cat(deqLsu.isacc, deqLsu.isB, deqLsu.isA)
  val deqLoadSelOneHot = PopCount(deqLoadSelOH) === 1.U
  val deqIsMzeroLike = deqIsArith && isMzeroLike(deqArith)

  when(deqValid && deqIsLoad) {
    assert(deqLoadSelOneHot, "TaskController: MLS load selector must be onehot among isA/isB/isacc")
  }

  val deqOpKind = Wire(TaskCtrlOpKind())
  deqOpKind := TaskCtrlOpKind.NopLike
  when(deqIsMma) {
    val supported = decodeMmaComputeType(deqMma) =/= MteComputeType.ComputeTypeUndef
    when(deqValid) { assert(supported, "Unsupported CUTE MMA operation") }
    when(supported) { deqOpKind := TaskCtrlOpKind.Compute }
  }.elsewhen(deqIsLsu && deqLsu.ls === 1.U) {
    deqOpKind := TaskCtrlOpKind.Store
  }.elsewhen(deqIsLoad && deqLoadSelOneHot && deqLsu.isA) {
    deqOpKind := TaskCtrlOpKind.LoadA
  }.elsewhen(deqIsLoad && deqLoadSelOneHot && deqLsu.isB) {
    deqOpKind := TaskCtrlOpKind.LoadB
  }.elsewhen(deqIsLoad && deqLoadSelOneHot && deqLsu.isacc) {
    deqOpKind := TaskCtrlOpKind.LoadC
  }.elsewhen(deqIsRelease) {
    deqOpKind := TaskCtrlOpKind.Release
  }.elsewhen(deqIsMzeroLike && deqArith.md(2) === 1.U) {
    deqOpKind := TaskCtrlOpKind.ZeroAcc
  }.elsewhen(deqIsMzeroLike && deqArith.md(2) === 0.U) {
    deqOpKind := TaskCtrlOpKind.ZeroTr
  }

  private def trMask(id: UInt): UInt = UIntToOH(id(TrMatrixRegIdWidth - 1, 0), TrMatrixRegCount)
  private def accMask(id: UInt): UInt =
    Cat(UIntToOH(id(AccMatrixRegIdWidth - 1, 0), AccMatrixRegCount), 0.U(TrMatrixRegCount.W))

  val access = WireInit(0.U.asTypeOf(new RegisterAccess))
  switch(deqOpKind) {
    is(TaskCtrlOpKind.Compute) {
      access.src0 := trMask(deqMma.ms1)
      access.src1 := trMask(deqMma.ms2)
      access.dst := accMask(deqMma.md)
    }
    is(TaskCtrlOpKind.LoadA, TaskCtrlOpKind.LoadB) { access.dst := trMask(deqLsu.ms) }
    is(TaskCtrlOpKind.LoadC) { access.dst := accMask(deqLsu.ms) }
    is(TaskCtrlOpKind.ZeroTr) { access.dst := trMask(deqArith.md) }
    is(TaskCtrlOpKind.ZeroAcc) { access.dst := accMask(deqArith.md) }
    is(TaskCtrlOpKind.Store) {
      access.src0 := Mux(deqLsu.isacc, accMask(deqLsu.ms), trMask(deqLsu.ms))
    }
  }

  // Held only by issued readers, until each corresponding register read ends.
  val mmaPortA = RegInit(0.U(TrMatrixRegCount.W))
  val mmaPortB = RegInit(0.U(TrMatrixRegCount.W))
  val storePort = RegInit(0.U(TrMatrixRegCount.W))

  // ===================== Oldest-ready issue selection (based on cycle-start state) =====================
  val completedVec = VecInit(slots.map(s => s.valid && s.completed)).asUInt
  val src0DoneVec = VecInit(slots.map(s => s.valid && s.src0Done)).asUInt
  val src1DoneVec = VecInit(slots.map(s => s.valid && s.src1Done)).asUInt

  val trLoader0Ready = !fuTrLoader0.busy && io.trLoader0Config.MicroTaskReady
  val trLoader1Ready = !fuTrLoader1.busy && io.trLoader1Config.MicroTaskReady
  val trLoadReady = trLoader0Ready || trLoader1Ready

  val scaleControllersReady = io.ASC_MicroTask_Config.zip(io.BSC_MicroTask_Config).map { case (a, b) =>
    a.MicroTaskReady && b.MicroTaskReady
  }.getOrElse(true.B)
  val accLoadReady = !fuAccLoader0.busy && io.accMemoryConfig.LoadMicroTaskReady
  val accStoreReady = !fuAccStorer0.busy && io.accMemoryConfig.StoreMicroTaskReady
  val computeReady = !fuCompute.busy && io.ADC_MicroTask_Config.MicroTaskReady &&
    io.BDC_MicroTask_Config.MicroTaskReady && io.CDC_MicroTask_Config.MicroTaskReady && scaleControllersReady

  val readyBySlot = Wire(Vec(WinDepth, Bool()))
  for (i <- 0 until WinDepth) {
    val slot = slots(i)
    val payload = slotPayloads(i)
    val age = (i.U + WinDepth.U - winHead)(SlotIdxWidth - 1, 0)
    val depsReady = (slot.waitCompleteMask & ~completedVec) === 0.U &&
      (slot.waitSrc0Mask & ~src0DoneVec) === 0.U && (slot.waitSrc1Mask & ~src1DoneVec) === 0.U

    val trStoreReady = !fuTrStorer0.busy && !((mmaPortA | mmaPortB) & payload.access.src0).orR
    val mmaPortsFree = !((payload.access.src0 | payload.access.src1) & storePort).orR
    val slotFuReady = MuxLookup(slot.opKind.asUInt, true.B)(Seq(
      TaskCtrlOpKind.LoadA.asUInt -> trLoadReady,
      TaskCtrlOpKind.LoadB.asUInt -> trLoadReady,
      TaskCtrlOpKind.LoadC.asUInt -> accLoadReady,
      TaskCtrlOpKind.ZeroAcc.asUInt -> accLoadReady,
      TaskCtrlOpKind.ZeroTr.asUInt -> trLoadReady,
      TaskCtrlOpKind.Store.asUInt -> Mux(decodeLsu(payload.ctrl).isacc, accStoreReady, trStoreReady),
      TaskCtrlOpKind.Compute.asUInt -> (mmaPortsFree && computeReady)
    ))
    readyBySlot(i) := age < winCount && slot.valid && !slot.issued && depsReady && slotFuReady
  }

  // Circular oldest-first priority: search from the head to the end, then wrap.
  // Both fixed-priority searches run in parallel on physical slot indices.
  val readyFromHead = VecInit(readyBySlot.zipWithIndex.map { case (ready, i) =>
    ready && winHead <= i.U
  }).asUInt
  val normalIssueFound = readyBySlot.asUInt.orR
  val issueSlotOH = Mux(readyFromHead.orR, PriorityEncoderOH(readyFromHead),
    PriorityEncoderOH(readyBySlot.asUInt))
  val releaseHoldValid = RegInit(false.B)
  val releaseHoldSlotIdx = RegInit(0.U(SlotIdxWidth.W))
  val issueSlotIdx = WireInit(0.U(SlotIdxWidth.W))
  when(releaseHoldValid) {
    issueSlotIdx := releaseHoldSlotIdx
  }.elsewhen(normalIssueFound) {
    issueSlotIdx := OHToUInt(issueSlotOH)
  }

  val issueFound = releaseHoldValid || normalIssueFound
  val issueSlot = slots(issueSlotIdx)
  val issuePayload = slotPayloads(issueSlotIdx)
  val issueSelectedIsRelease = issueFound && issueSlot.opKind === TaskCtrlOpKind.Release
  val selectedRelease = issuePayload.ctrl.data.asTypeOf(new AmuReleaseIO)
  io.ygjkctrl.mrelease.valid := issueSelectedIsRelease
  io.ygjkctrl.mrelease.bits.msyncRd(selectedRelease.msyncRd) := true.B
  val issueFire = issueFound && (!issueSelectedIsRelease || io.ygjkctrl.mrelease.ready)
  val releaseDone = issueFire && issueSlot.opKind === TaskCtrlOpKind.Release

  when(issueSelectedIsRelease && !io.ygjkctrl.mrelease.ready) {
    releaseHoldValid := true.B
    releaseHoldSlotIdx := issueSlotIdx
  }.elsewhen(issueFire && issueSelectedIsRelease) {
    releaseHoldValid := false.B
  }

  // ===================== Retirement lookahead (after done convergence) =====================
  val headSlot = slots(winHead)

  val headDoneByFu =
    (trLoader0Done && fuTrLoader0.busy && fuTrLoader0.ownerSlot === winHead) ||
    (trLoader1Done && fuTrLoader1.busy && fuTrLoader1.ownerSlot === winHead) ||
    (accLoader0Done && fuAccLoader0.busy && fuAccLoader0.ownerSlot === winHead) ||
    (trStorer0Done && fuTrStorer0.busy && fuTrStorer0.ownerSlot === winHead) ||
    (accStorer0Done && fuAccStorer0.busy && fuAccStorer0.ownerSlot === winHead) ||
    (cdcDone && fuCompute.busy && fuCompute.ownerSlot === winHead)

  val headCompletedAfterDone = headSlot.completed || headDoneByFu
  val retireFire = headSlot.valid && headCompletedAfterDone

  // Allow retire + enqueue in the same cycle, including full-window reuse of the retired slot
  val windowFull = winCount === WinDepth.U
  decodedFifo.io.deq.ready := deqValid && (!windowFull || retireFire)
  val enqueueFire = decodedFifo.io.deq.fire

  val enqueueSlotIdx = Mux(windowFull, winHead, winTail)
  val ownedWork = deqValid || (winCount =/= 0.U)

  // ===================== Issue dispatch bridge =====================
  val issueCtrl = issuePayload.ctrl
  val issueLsu = decodeLsu(issueCtrl)
  val issueTrLoader1 = !trLoader0Ready && trLoader1Ready
  val issueMma = decodeMma(issueCtrl)
  val issueArith = decodeArith(issueCtrl)

  private def computeKBytes(mma: AmuMmaIO): UInt = {
    val k = mma.mtilek
    // The MMA payload encodes width in two bits and signedness/variant in bit 2.
    MuxLookup(mma.types1(1, 0), k)(Seq(
      Bundles.MSew.e8 -> k,
      Bundles.MSew.e16 -> (k << 1),
      Bundles.MSew.e32 -> (k << 2),
      Bundles.MSew.e4(1, 0) -> Mux(mma.isfp, k, k >> 1)
    ))
  }

  private def loadDataType(widths: UInt): UInt = {
    MuxLookup(widths, ElementDataType.DataTypeWidth32)(Seq(
      Bundles.MSew.e8 -> ElementDataType.DataTypeWidth8,
      Bundles.MSew.e16 -> ElementDataType.DataTypeWidth16,
      Bundles.MSew.e32 -> ElementDataType.DataTypeWidth32,
      Bundles.MSew.e4 -> ElementDataType.DataTypeWidth4
    ))
  }

  private val loadByteCountBits = MatrixRegMaxTensorDimBitSize + 2

  private def loadByteCount(dim: UInt, widths: UInt): UInt = {
    val dimWide = dim.pad(loadByteCountBits)
    val byteCount = WireDefault((dimWide << 2)(loadByteCountBits - 1, 0))
    switch(widths) {
      is(Bundles.MSew.e8)  { byteCount := dimWide }
      is(Bundles.MSew.e16) { byteCount := (dimWide << 1)(loadByteCountBits - 1, 0) }
      is(Bundles.MSew.e32) { byteCount := (dimWide << 2)(loadByteCountBits - 1, 0) }
      is(Bundles.MSew.e4)  { byteCount := (dimWide +& 1.U) >> 1 }
    }
    byteCount
  }

  private def loadBeatCount(dim: UInt, widths: UInt): UInt = {
    val beatCount = (loadByteCount(dim, widths) + (outsideDataWidthByte - 1).U) >> log2Ceil(outsideDataWidthByte)
    beatCount.pad(MatrixRegMaxTensorDimBitSize)(MatrixRegMaxTensorDimBitSize - 1, 0)
  }

  private def loadHasTail(dim: UInt, widths: UInt): Bool = {
    loadByteCount(dim, widths)(log2Ceil(outsideDataWidthByte) - 1, 0).orR
  }

  private def loadTailByteMask(dim: UInt, widths: UInt): UInt = {
    Cat(0.U((log2Ceil(outsideDataWidthByte + 1) - log2Ceil(outsideDataWidthByte)).W), loadByteCount(dim, widths)(log2Ceil(outsideDataWidthByte) - 1, 0))
  }

  private def decodeMmaComputeType(mma: AmuMmaIO): UInt = {
    import FpeOp._
    // AmuMmaIO encodes source width and signedness in each three-bit field.
    // MX formats without a packet encoding can still be selected at MatrixTE.
    val encodings = Seq(
      (false, 0, 0, U8U8I32), (false, 4, 0, I8U8I32),
      (false, 0, 4, U8I8I32), (false, 4, 4, I8I8I32),
      (false, 3, 3, U4U4I32), (false, 7, 3, I4U4I32),
      (false, 3, 7, U4I4I32), (false, 7, 7, I4I4I32),
      (true, 0, 0, Fp8e5m2F32), (true, 4, 4, Fp8e4m3F32),
      (true, 1, 1, F16F16F32), (true, 5, 5, BF16BF16F32),
      (true, 6, 6, TF32TF32F32), (true, 3, 3, Nvfp4F32))
    MuxLookup(Cat(mma.isfp, mma.types1, mma.types2), MteComputeType.ComputeTypeUndef)(
      encodings.collect { case (fp, a, b, op) if cuteFpeConfig.enabledOps(op) =>
        (((if (fp) 64 else 0) | (a << 3) | b).U(7.W), op.id.U(FpeOp.Width.W))
      })

  }

  if (EnableMatrixPrefetch) {
    def prefetchStreamForOp(op: TaskCtrlOpKind.Type): UInt = {
      MuxLookup(op.asUInt, MatrixPrefetchStream.none)(Seq(
        TaskCtrlOpKind.LoadA.asUInt -> MatrixPrefetchStream.a,
        TaskCtrlOpKind.LoadB.asUInt -> MatrixPrefetchStream.b,
        TaskCtrlOpKind.LoadC.asUInt -> MatrixPrefetchStream.cLoad
      ))
    }

    val matrixPrefetch = io.matrixPrefetch.get
    val allocPrefetchStream = prefetchStreamForOp(deqOpKind)
    val allocOuterCount = MuxLookup(deqOpKind.asUInt, 0.U)(Seq(
      TaskCtrlOpKind.LoadA.asUInt -> Mux(deqLsu.transpose, deqLsu.column, deqLsu.row),
      TaskCtrlOpKind.LoadB.asUInt -> Mux(deqLsu.transpose, deqLsu.row, deqLsu.column),
      TaskCtrlOpKind.LoadC.asUInt -> Mux(deqLsu.transpose, deqLsu.column, deqLsu.row)
    ))
    val allocInnerDim = MuxLookup(deqOpKind.asUInt, 0.U)(Seq(
      TaskCtrlOpKind.LoadA.asUInt -> Mux(deqLsu.transpose, deqLsu.row, deqLsu.column),
      TaskCtrlOpKind.LoadB.asUInt -> Mux(deqLsu.transpose, deqLsu.column, deqLsu.row),
      TaskCtrlOpKind.LoadC.asUInt -> Mux(deqLsu.transpose, deqLsu.row, deqLsu.column)
    ))
    val allocDesc = WireInit(0.U.asTypeOf(new MatrixPrefetchDesc))
    allocDesc.taskId := seqIdAlloc
    allocDesc.stream := allocPrefetchStream
    allocDesc.baseAddr := deqLsu.baseAddr
    allocDesc.outerStride := deqLsu.stride
    allocDesc.outerCount := allocOuterCount
    allocDesc.innerCount := loadBeatCount(allocInnerDim, deqLsu.widths)
    allocDesc.rowBytes := loadByteCount(allocInnerDim, deqLsu.widths).pad(32)
    val aNormalPrefetchGroupWidth =
      if (TrLoader0UseLegacyLoader) Matrix_MN else TrMatrixRegNBanks
    allocDesc.groupWidth := MuxLookup(deqOpKind.asUInt, Matrix_MN.U)(Seq(
      TaskCtrlOpKind.LoadA.asUInt -> Mux(
        deqLsu.transpose,
        TrMatrixRegEntryByteSize.U,
        aNormalPrefetchGroupWidth.U
      )
    ))
    allocDesc.transpose := deqLsu.transpose
    if (EnableDifftest) allocDesc.pc := deqCtrl.pc.get else allocDesc.pc := 0.U

    when(enqueueFire && allocPrefetchStream =/= MatrixPrefetchStream.none) {
      matrixPrefetch.allocate.valid := true.B
      matrixPrefetch.allocate.bits := allocDesc
    }

    val issuePrefetchStream = prefetchStreamForOp(issueSlot.opKind)
    when(issueFire && issuePrefetchStream =/= MatrixPrefetchStream.none) {
      matrixPrefetch.activate.valid := true.B
      matrixPrefetch.activate.bits := MatrixPrefetchTagCodec.encode(true.B, issuePrefetchStream, issuePayload.seqId)
    }

    val retirePrefetchStream = prefetchStreamForOp(headSlot.opKind)
    when(retireFire && retirePrefetchStream =/= MatrixPrefetchStream.none) {
      matrixPrefetch.retire.valid := true.B
      matrixPrefetch.retire.bits := MatrixPrefetchTagCodec.encode(true.B, retirePrefetchStream, slotPayloads(winHead).seqId)
    }

    when(issueFire && issueSlot.opKind === TaskCtrlOpKind.Store && issueLsu.isacc) {
      matrixPrefetch.cStoreStart.valid := true.B
      matrixPrefetch.cStoreStart.bits := MatrixPrefetchTagCodec.encode(
        true.B,
        MatrixPrefetchStream.cStore,
        issuePayload.seqId
      )
    }

    when(accStorer0Done) {
      val storeOwner = slotPayloads(fuAccStorer0.ownerSlot)
      matrixPrefetch.cStoreEnd.valid := true.B
      matrixPrefetch.cStoreEnd.bits := MatrixPrefetchTagCodec.encode(
        true.B,
        MatrixPrefetchStream.cStore,
        storeOwner.seqId
      )
    }
  }

  // The command handshake gates consumption. Route geometry independently of FU readiness.
  val trSwapDims = issueLsu.isB ^ issueLsu.transpose
  for (cfg <- Seq(io.trLoader0Config, io.trLoader1Config)) {
    cfg.Tensor.baseVaddr := issueLsu.baseAddr
    cfg.Tensor.stride := issueLsu.stride
    cfg.Tensor.widths := issueLsu.widths
    cfg.Tensor.rowElements := Mux(trSwapDims, issueLsu.row, issueLsu.column)
    cfg.MatrixRegTensor_M := Mux(trSwapDims, issueLsu.column, issueLsu.row)
    cfg.MatrixRegTensor_K := issuePayload.trLoadBeats
    cfg.Tensor.K_Beat_Count := issuePayload.trLoadBeats
    cfg.Tensor.TailByteMask := issuePayload.trTailBytes
    cfg.Tensor.HasTail := issuePayload.trTailBytes.orR
    cfg.Tensor.oddE4Tail := issuePayload.trOddTail
  }

  // The descriptor is consumed only on command.fire. Keep FU readiness off
  // the data bus, as on the TR load descriptor above.
  io.trStorer0.command.bits.regId := issueLsu.ms(1, 0)
  io.trStorer0.command.bits.base := issueLsu.baseAddr
  io.trStorer0.command.bits.stride := issueLsu.stride
  // Both A and B stores use trStorer0. B packets are K/N; TR images are N/K.
  io.trStorer0.command.bits.rows := Mux(issueLsu.isB, issueLsu.column, issueLsu.row)
  io.trStorer0.command.bits.columns := Mux(issueLsu.isB, issueLsu.row, issueLsu.column)
  io.trStorer0.command.bits.widths := issueLsu.widths
  io.trStorer0.command.bits.transpose := issueLsu.transpose

  when(issueFire) {
    switch(issueSlot.opKind) {
      is(TaskCtrlOpKind.LoadA, TaskCtrlOpKind.LoadB, TaskCtrlOpKind.ZeroTr) {
        val zero = issueSlot.opKind === TaskCtrlOpKind.ZeroTr
        val regId = Mux(zero, issueArith.md(1, 0), issueLsu.ms(1, 0))
        val isB = issueSlot.opKind === TaskCtrlOpKind.LoadB
        for ((cfg, unit) <- Seq(io.trLoader0Config, io.trLoader1Config).zipWithIndex) {
          cfg.LoadTaskInfo.Is_FullLoad := !zero
          cfg.LoadTaskInfo.Is_ZeroLoad := zero
          when (zero) {
            cfg.Tensor.widths := Bundles.MSew.e8
            cfg.MatrixRegTensor_M := cuteParams.Tensor_MN.U
            cfg.MatrixRegTensor_K := (cuteParams.Tensor_K / ReduceWidthByte).U
          }
          cfg.MatrixRegId := regId
          cfg.PrefetchTaskId.foreach(_ := issuePayload.seqId)
          cfg.PrefetchStream.foreach(_ := Mux(isB, MatrixPrefetchStream.b, MatrixPrefetchStream.a))
          cfg.Conherent := true.B
          cfg.Is_Transpose := !zero && issueLsu.transpose
          cfg.MicroTaskValid := (if (unit == 1) issueTrLoader1 else !issueTrLoader1)
          cfg.pc.zip(issueCtrl.pc).foreach { case (to, from) => to := from }
          cfg.coreid.zip(issueCtrl.coreid).foreach { case (to, from) => to := from }
        }

        // Existing event positions identify physical TL0/TL1, not the A/B opcode.
        for ((event, kind) <- Seq(loadAllocateEvent -> 0, loadIssueEvent -> 1)) {
          event.eventType := kind.U
          event.regId := regId
          event.fifoIdx := issuePayload.fifoIdx
          event.needMask := Mux(issueTrLoader1, "b010".U, "b001".U)
          event.row := Mux(zero, 0.U, issueLsu.row)
          event.column := Mux(zero, 0.U, issueLsu.column)
          event.transpose := !zero && issueLsu.transpose
          event.isAcc := false.B
          event.slotId := issueSlotIdx
          event.seqId := issuePayload.seqId
        }
        loadAllocateEventEn := true.B
        loadIssueEventEn := true.B
      }

      is(TaskCtrlOpKind.LoadC) {
        val regIdx = issueLsu.ms(1, 0)
        val matrixDimM = Mux(issueLsu.transpose, issueLsu.column, issueLsu.row)
        val matrixDimN = Mux(issueLsu.transpose, issueLsu.row, issueLsu.column)
        val nVal = loadBeatCount(matrixDimN, issueLsu.widths)

        io.accMemoryConfig.ApplicationTensor_C.ApplicationTensor_C_BaseVaddr := issueLsu.baseAddr
        io.accMemoryConfig.ApplicationTensor_C.ApplicationTensor_C_Stride_M := issueLsu.stride
        io.accMemoryConfig.ApplicationTensor_C.BlockTensor_C_BaseVaddr := issueLsu.baseAddr
        io.accMemoryConfig.ApplicationTensor_C.dataType := loadDataType(issueLsu.widths)
        io.accMemoryConfig.ApplicationTensor_C.HasTail := loadHasTail(matrixDimN, issueLsu.widths)
        io.accMemoryConfig.ApplicationTensor_C.TailByteMask := loadTailByteMask(matrixDimN, issueLsu.widths)
        io.accMemoryConfig.ApplicationTensor_C.N_Beat_Count := nVal
        io.accMemoryConfig.Conherent := true.B
        io.accMemoryConfig.LoadTaskInfo.Is_FullLoad := true.B
        io.accMemoryConfig.LoadTaskInfo.Is_ZeroLoad := false.B
        io.accMemoryConfig.LoadTaskInfo.Is_RepeatRowLoad := false.B
        io.accMemoryConfig.MatrixRegTensor_M := matrixDimM
        io.accMemoryConfig.MatrixRegTensor_N := matrixDimN
        io.accMemoryConfig.MatrixRegId := regIdx
        io.accMemoryConfig.PrefetchTaskId.foreach(_ := issuePayload.seqId)
        io.accMemoryConfig.PrefetchStream.foreach(_ := MatrixPrefetchStream.cLoad)
        io.accMemoryConfig.Is_Transpose := issueLsu.transpose
        io.accMemoryConfig.LoadMicroTaskValid := true.B
        io.accMemoryConfig.StoreMicroTaskValid := false.B
        if (EnableDifftest) {
          io.accMemoryConfig.pc.get := issueCtrl.pc.get
          io.accMemoryConfig.coreid.get := issueCtrl.coreid.get
        }

        loadAllocateEvent.eventType := 0.U
        loadAllocateEvent.regId := regIdx
        loadAllocateEvent.fifoIdx := issuePayload.fifoIdx
        loadAllocateEvent.needMask := "b100".U
        loadAllocateEvent.row := issueLsu.row
        loadAllocateEvent.column := issueLsu.column
        loadAllocateEvent.transpose := issueLsu.transpose
        loadAllocateEvent.isAcc := true.B
        loadAllocateEvent.slotId := issueSlotIdx
        loadAllocateEvent.seqId := issuePayload.seqId
        loadAllocateEventEn := true.B

        loadIssueEvent.eventType := 1.U
        loadIssueEvent.regId := regIdx
        loadIssueEvent.fifoIdx := issuePayload.fifoIdx
        loadIssueEvent.needMask := "b100".U
        loadIssueEvent.row := issueLsu.row
        loadIssueEvent.column := issueLsu.column
        loadIssueEvent.transpose := issueLsu.transpose
        loadIssueEvent.isAcc := true.B
        loadIssueEvent.slotId := issueSlotIdx
        loadIssueEvent.seqId := issuePayload.seqId
        loadIssueEventEn := true.B
      }

      is(TaskCtrlOpKind.ZeroAcc) {
        val regIdx = issueArith.md(1, 0)

        io.accMemoryConfig.ApplicationTensor_C.dataType := ElementDataType.DataTypeWidth32
        io.accMemoryConfig.MatrixRegTensor_M := cuteParams.Tensor_MN.U
        io.accMemoryConfig.MatrixRegTensor_N := cuteParams.Tensor_MN.U
        io.accMemoryConfig.MatrixRegId := regIdx
        io.accMemoryConfig.LoadMicroTaskValid := true.B
        io.accMemoryConfig.StoreMicroTaskValid := false.B
        io.accMemoryConfig.LoadTaskInfo.Is_ZeroLoad := true.B
        io.accMemoryConfig.LoadTaskInfo.Is_FullLoad := false.B
        io.accMemoryConfig.LoadTaskInfo.Is_RepeatRowLoad := false.B
        io.accMemoryConfig.Conherent := true.B
        io.accMemoryConfig.Is_Transpose := false.B
        if (EnableDifftest) {
          io.accMemoryConfig.pc.get := issueCtrl.pc.get
          io.accMemoryConfig.coreid.get := issueCtrl.coreid.get
        }

        loadAllocateEvent.eventType := 0.U
        loadAllocateEvent.regId := regIdx
        loadAllocateEvent.fifoIdx := issuePayload.fifoIdx
        loadAllocateEvent.needMask := "b100".U
        loadAllocateEvent.row := 0.U
        loadAllocateEvent.column := 0.U
        loadAllocateEvent.transpose := false.B
        loadAllocateEvent.isAcc := true.B
        loadAllocateEvent.slotId := issueSlotIdx
        loadAllocateEvent.seqId := issuePayload.seqId
        loadAllocateEventEn := true.B

        loadIssueEvent.eventType := 1.U
        loadIssueEvent.regId := regIdx
        loadIssueEvent.fifoIdx := issuePayload.fifoIdx
        loadIssueEvent.needMask := "b100".U
        loadIssueEvent.row := 0.U
        loadIssueEvent.column := 0.U
        loadIssueEvent.transpose := false.B
        loadIssueEvent.isAcc := true.B
        loadIssueEvent.slotId := issueSlotIdx
        loadIssueEvent.seqId := issuePayload.seqId
        loadIssueEventEn := true.B
      }

      is(TaskCtrlOpKind.Compute) {
        val aReg = issueMma.ms1(1, 0)
        val bReg = issueMma.ms2(1, 0)
        val cReg = issueMma.md(1, 0)
        val mVal = issueMma.mtilem
        val nVal = issueMma.mtilen
        val kVal = computeKBytes(issueMma)
        val mmaComputeType = decodeMmaComputeType(issueMma)

        io.ADC_MicroTask_Config.MicroTaskValid := true.B
        io.BDC_MicroTask_Config.MicroTaskValid := true.B
        io.CDC_MicroTask_Config.MicroTaskValid := true.B

        io.ADC_MicroTask_Config.dataType := ElementDataType.DataTypeWidth8
        io.ADC_MicroTask_Config.MatrixRegTensor_M := mVal
        io.ADC_MicroTask_Config.MatrixRegTensor_N := nVal
        io.ADC_MicroTask_Config.MatrixRegTensor_K := kVal / ReduceWidthByte.U
        io.ADC_MicroTask_Config.MatrixRegId := aReg
        io.ADC_MicroTask_Config.Is_Transpose := false.B

        io.BDC_MicroTask_Config.dataType := ElementDataType.DataTypeWidth8
        io.BDC_MicroTask_Config.MatrixRegTensor_M := mVal
        io.BDC_MicroTask_Config.MatrixRegTensor_N := nVal
        io.BDC_MicroTask_Config.MatrixRegTensor_K := kVal / ReduceWidthByte.U
        io.BDC_MicroTask_Config.MatrixRegId := bReg
        io.BDC_MicroTask_Config.Is_Transpose := false.B

        io.CDC_MicroTask_Config.ApplicationTensor_C.dataType := ElementDataType.DataTypeWidth32
        io.CDC_MicroTask_Config.MatrixRegTensor_M := mVal
        io.CDC_MicroTask_Config.MatrixRegTensor_N := nVal
        io.CDC_MicroTask_Config.MatrixRegTensor_K := kVal / ReduceWidthByte.U
        io.CDC_MicroTask_Config.MatrixRegId := cReg
        io.CDC_MicroTask_Config.Is_Transpose := false.B
        io.CDC_MicroTask_Config.Is_AfterOps_Tile := false.B
        if (EnableDifftest) {
          io.CDC_MicroTask_Config.pc.get := issueCtrl.pc.get
          io.CDC_MicroTask_Config.coreid.get := issueCtrl.coreid.get
        }

        io.ASC_MicroTask_Config.foreach { cfg =>
          cfg.MatrixRegTensor_M := mVal
          cfg.MatrixRegTensor_N := nVal
          cfg.MatrixRegTensor_K := kVal / ReduceWidthByte.U
          cfg.MatrixRegId := aReg
          cfg.computeType := mmaComputeType
          cfg.MicroTaskValid := cuteFpeConfig.needsScale(mmaComputeType)
        }
        io.BSC_MicroTask_Config.foreach { cfg =>
          cfg.MatrixRegTensor_M := mVal
          cfg.MatrixRegTensor_N := nVal
          cfg.MatrixRegTensor_K := kVal / ReduceWidthByte.U
          cfg.MatrixRegId := bReg
          cfg.computeType := mmaComputeType
          cfg.MicroTaskValid := cuteFpeConfig.needsScale(mmaComputeType)
        }

        io.MTE_MicroTask_Config.MicroTaskValid := true.B
        io.MTE_MicroTask_Config.computeType := mmaComputeType
      }

      is(TaskCtrlOpKind.Store) {
        val regIdx = issueLsu.ms(1, 0)

        when(issueLsu.isacc) {
          cStoreDesc.foreach { desc =>
            desc.taskId := issuePayload.seqId
            desc.stream := MatrixPrefetchStream.cStore
            desc.baseAddr := issueLsu.baseAddr
            desc.outerStride := issueLsu.stride
            desc.outerCount := issueLsu.row
            desc.innerCount := loadBeatCount(issueLsu.column, issueLsu.widths)
            desc.rowBytes := loadByteCount(issueLsu.column, issueLsu.widths)
            desc.groupWidth := AccMatrixRegNBanks.U
            desc.transpose := issueLsu.transpose
            cStoreDescEn.get := true.B
            if (EnableDifftest) {
              desc.pc := issueCtrl.pc.get
            }
          }

          io.accMemoryConfig.ApplicationTensor_D.ApplicationTensor_D_BaseVaddr := issueLsu.baseAddr
          io.accMemoryConfig.ApplicationTensor_D.ApplicationTensor_D_Stride_M := issueLsu.stride
          io.accMemoryConfig.ApplicationTensor_D.BlockTensor_D_BaseVaddr := issueLsu.baseAddr
          io.accMemoryConfig.ApplicationTensor_D.dataType := loadDataType(issueLsu.widths)
          io.accMemoryConfig.Conherent := true.B
          io.accMemoryConfig.Is_Transpose := issueLsu.transpose
          io.accMemoryConfig.MatrixRegTensor_M := issueLsu.row
          io.accMemoryConfig.MatrixRegTensor_N := issueLsu.column
          io.accMemoryConfig.MatrixRegId := regIdx
          io.accMemoryConfig.StoreTraceTag.foreach { tag =>
            tag := MatrixPrefetchTagCodec.encode(
              true.B,
              MatrixPrefetchStream.cStore,
              issuePayload.seqId
            )
          }
          io.accMemoryConfig.LoadMicroTaskValid := false.B
          io.accMemoryConfig.StoreMicroTaskValid := true.B
          if (EnableDifftest) {
            io.accMemoryConfig.pc.get := issueCtrl.pc.get
            io.accMemoryConfig.coreid.get := issueCtrl.coreid.get
          }
        }.otherwise {
          val command = io.trStorer0.command
          command.valid := true.B
          // Both store backends accept only while idle and return to idle on
          // done.fire, exactly when this FU tracker releases its owner.
          assert(command.ready, "TaskController: idle TR store tracker requires a ready backend")
          command.bits.pc.zip(issueCtrl.pc).foreach { case (to, from) => to := from }
          command.bits.coreid.zip(issueCtrl.coreid).foreach { case (to, from) => to := from }
        }
      }

      is(TaskCtrlOpKind.Release) {
        releaseIssueEvent.eventType := 0.U
        releaseIssueEvent.msync := selectedRelease.msyncRd
        releaseIssueEvent.slotId := issueSlotIdx
        releaseIssueEvent.seqId := issuePayload.seqId
        releaseIssueEventEn := true.B
      }
    }
  }

  // ===================== State update: done -> retire -> enqueue -> issue =====================
  for ((done, fu) <- Seq((trLoader0Done, fuTrLoader0), (trLoader1Done, fuTrLoader1), (accLoader0Done, fuAccLoader0))) {
    when(done) {
      slots(fu.ownerSlot).completed := true.B
      fu.busy := false.B
    }
  }

  val trSourceDone = io.trStorer0.sourceReleased
  val accSourceDone = io.accMemoryConfig.StoreSourceReleased
  val storeReadDone = trSourceDone || accSourceDone
  val storeReadOwner = Mux(trSourceDone, fuTrStorer0.ownerSlot, fuAccStorer0.ownerSlot)
  when(trSourceDone) { storePort := 0.U }
  when(storeReadDone) {
    assert(Mux(trSourceDone, trStorer0OwnerValid, accStorer0OwnerValid), "Store source released without an owner")
    assert(!(trSourceDone && accSourceDone), "Concurrent TR and ACC store source releases")
    assert(!slots(storeReadOwner).src0Done, "Duplicate store source release")
    slots(storeReadOwner).src0Done := true.B
  }
  assert(!((mmaPortA | mmaPortB) & storePort).orR, "Conflicting TR read port owners")

  for ((done, released, fu) <- Seq(
    (trStorer0Done, trSourceDone, fuTrStorer0),
    (accStorer0Done, accSourceDone, fuAccStorer0))) {
    when(done) {
      val owner = fu.ownerSlot
      assert(slots(owner).valid && (slots(owner).src0Done || released), "Store completed before source release")
      slots(owner).completed := true.B
      fu.busy := false.B
    }
  }

  val computeSlot = slots(fuCompute.ownerSlot)
  when(adcDone) {
    mmaPortA := 0.U
    assert(!computeSlot.src0Done, "TaskController: duplicated ADC done")
    computeSlot.src0Done := true.B
  }
  when(bdcDone) {
    mmaPortB := 0.U
    assert(!computeSlot.src1Done, "TaskController: duplicated BDC done")
    computeSlot.src1Done := true.B
  }
  when(cdcDone) {
    // CDC may complete on the same edge as either source read.
    assert(computeSlot.src0Done || adcDone, "TaskController: CDC done before ADC done")
    assert(computeSlot.src1Done || bdcDone, "TaskController: CDC done before BDC done")
    computeSlot.completed := true.B
    fuCompute.busy := false.B
  }

  when(retireFire) {
    val keep = ~UIntToOH(winHead, WinDepth)
    for (slot <- slots) {
      when(slot.valid) {
        slot.waitCompleteMask := slot.waitCompleteMask & keep
        slot.waitSrc0Mask := slot.waitSrc0Mask & keep
        slot.waitSrc1Mask := slot.waitSrc1Mask & keep
      }
    }

    slots(winHead).valid := false.B
  }

  when(enqueueFire) {
    val newSlot = WireInit(0.U.asTypeOf(new IssueWindowSlot))
    val newPayload = WireInit(0.U.asTypeOf(new IssueWindowPayload))
    newSlot.valid := true.B
    newSlot.opKind := deqOpKind
    newPayload.ctrl := deqCtrl
    newPayload.access := access
    // A beat has a power-of-two number of elements at every supported EEW.
    // Derive both counts from the same unrounded element length before issue.
    val trRowElements = Mux(deqLsu.isB ^ deqLsu.transpose, deqLsu.row, deqLsu.column)
    val trFullBeats = TrElementWidth.select(deqLsu.widths) { bits =>
      trRowElements >> log2Ceil(outsideDataWidthByte * 8 / bits)
    }
    val nibbleOffsetBits = log2Ceil(outsideDataWidthByte * 2)
    val trTailNibbles = TrElementWidth.select(deqLsu.widths) { bits =>
      (trRowElements.pad(nibbleOffsetBits) << log2Ceil(bits / 4))(nibbleOffsetBits - 1, 0)
    }
    when(deqIsLoad && !deqLsu.isacc) {
      newPayload.trLoadBeats := trFullBeats +& trTailNibbles.orR
      newPayload.trOddTail := trTailNibbles(0)
      newPayload.trTailBytes := (trTailNibbles >> 1) +& trTailNibbles(0)
    }
    newPayload.seqId := seqIdAlloc
    seqIdAlloc := seqIdAlloc + 1.U

    when(
      deqOpKind === TaskCtrlOpKind.LoadA ||
      deqOpKind === TaskCtrlOpKind.LoadB ||
      deqOpKind === TaskCtrlOpKind.LoadC ||
      deqOpKind === TaskCtrlOpKind.ZeroAcc ||
      deqOpKind === TaskCtrlOpKind.ZeroTr
    ) {
      newPayload.fifoIdx := loadFifoIdxAlloc
      loadFifoIdxAlloc := loadFifoIdxAlloc + 1.U
    }.elsewhen(deqOpKind === TaskCtrlOpKind.Compute) {
      newPayload.fifoIdx := computeIssueIdx
      computeIssueIdx := computeIssueIdx + 1.U
    }.elsewhen(deqOpKind === TaskCtrlOpKind.Store) {
      newPayload.fifoIdx := storeIssueIdx
      storeIssueIdx := storeIssueIdx + 1.U
    }

    val touched = access.src0 | access.src1 | access.dst
    val deqIsStore = deqOpKind === TaskCtrlOpKind.Store
    // RAW and WAW wait for completion. WAR waits for the matching source read.
    val depCompleteBits = Wire(Vec(WinDepth, Bool()))
    val depSrc0Bits = Wire(Vec(WinDepth, Bool()))
    val depSrc1Bits = Wire(Vec(WinDepth, Bool()))
    for (j <- 0 until WinDepth) {
      // Admission is in order. Every valid slot except the retiring head is older.
      val older = slots(j)
      val live = older.valid && !(retireFire && winHead === j.U)
      val payload = slotPayloads(j)
      val previous = payload.access
      // Store source release only resolves register WAR. Potentially aliasing
      // load/store pairs in either direction wait for memory completion.
      val olderStore = older.opKind === TaskCtrlOpKind.Store
      val olderLoad = payload.ctrl.isMls() && !olderStore
      val loadStorePair = (olderStore && deqIsLoad) || (olderLoad && deqIsStore)
      val ordered = (olderStore && (deqIsStore || deqIsRelease)) ||
        (loadStorePair && mayOverlap(decodeLsu(payload.ctrl), deqLsu))
      depCompleteBits(j) := live && (ordered || (previous.dst & touched).orR)
      depSrc0Bits(j) := live && (previous.src0 & access.dst).orR
      depSrc1Bits(j) := live && (previous.src1 & access.dst).orR
    }

    newSlot.waitCompleteMask := depCompleteBits.asUInt
    newSlot.waitSrc0Mask := depSrc0Bits.asUInt
    newSlot.waitSrc1Mask := depSrc1Bits.asUInt

    slots(enqueueSlotIdx) := newSlot
    slotPayloads(enqueueSlotIdx) := newPayload
  }

  when(issueFire) {
    slots(issueSlotIdx).issued := true.B

    switch(issueSlot.opKind) {
      is(TaskCtrlOpKind.LoadA, TaskCtrlOpKind.LoadB, TaskCtrlOpKind.ZeroTr) {
        when(issueTrLoader1) {
          fuTrLoader1.busy := true.B
          fuTrLoader1.ownerSlot := issueSlotIdx
        }.otherwise {
          fuTrLoader0.busy := true.B
          fuTrLoader0.ownerSlot := issueSlotIdx
        }
      }
      is(TaskCtrlOpKind.LoadC, TaskCtrlOpKind.ZeroAcc) {
        fuAccLoader0.busy := true.B
        fuAccLoader0.ownerSlot := issueSlotIdx
      }
      is(TaskCtrlOpKind.Compute) {
        mmaPortA := issuePayload.access.src0(TrMatrixRegCount - 1, 0)
        mmaPortB := issuePayload.access.src1
        fuCompute.busy := true.B
        fuCompute.ownerSlot := issueSlotIdx
      }
      is(TaskCtrlOpKind.Store) {
        when(issueLsu.isacc) {
          fuAccStorer0.busy := true.B
          fuAccStorer0.ownerSlot := issueSlotIdx
        }.otherwise {
          storePort := issuePayload.access.src0(TrMatrixRegCount - 1, 0)
          fuTrStorer0.busy := true.B
          fuTrStorer0.ownerSlot := issueSlotIdx
        }
      }
      is(TaskCtrlOpKind.Release, TaskCtrlOpKind.NopLike) {
        slots(issueSlotIdx).completed := true.B
      }
    }
  }

  // At capacity the retiring head is also the new entry's slot.
  when(retireFire) { winHead := winHead + 1.U }
  when(enqueueFire) { winTail := enqueueSlotIdx + 1.U }
  when(enqueueFire =/= retireFire) {
    winCount := Mux(enqueueFire, winCount + 1.U, winCount - 1.U)
  }

  // ===================== Completion events =====================
  for ((done, fu, event, enable, mask) <- Seq(
    (trLoader0Done, fuTrLoader0, loadAFinishEvent, loadAFinishEventEn, "b001".U),
    (trLoader1Done, fuTrLoader1, loadBFinishEvent, loadBFinishEventEn, "b010".U))) {
    when(done) {
      val owner = fu.ownerSlot
      val slotPayload = slotPayloads(owner)
      val op = slots(owner).opKind
      val lsu = decodeLsu(slotPayload.ctrl)
      val arith = decodeArith(slotPayload.ctrl)
      val reg = Mux(op === TaskCtrlOpKind.ZeroTr, arith.md(1, 0), lsu.ms(1, 0))

      event.eventType := 2.U
      event.regId := reg
      event.fifoIdx := slotPayload.fifoIdx
      event.needMask := mask
      event.row := Mux(op === TaskCtrlOpKind.ZeroTr, 0.U, lsu.row)
      event.column := Mux(op === TaskCtrlOpKind.ZeroTr, 0.U, lsu.column)
      event.transpose := Mux(op === TaskCtrlOpKind.ZeroTr, false.B, lsu.transpose)
      event.isAcc := false.B
      event.slotId := owner
      event.seqId := slotPayload.seqId
      enable := true.B
    }
  }

  when(accLoader0Done) {
    val owner = fuAccLoader0.ownerSlot
    val slotPayload = slotPayloads(owner)
    val op = slots(owner).opKind
    val lsu = decodeLsu(slotPayload.ctrl)
    val arith = decodeArith(slotPayload.ctrl)
    val reg = Mux(op === TaskCtrlOpKind.ZeroAcc, arith.md(1, 0), lsu.ms(1, 0))
    val row = Mux(op === TaskCtrlOpKind.ZeroAcc, 0.U, lsu.row)
    val col = Mux(op === TaskCtrlOpKind.ZeroAcc, 0.U, lsu.column)

    loadCFinishEvent.eventType := 2.U
    loadCFinishEvent.regId := reg
    loadCFinishEvent.fifoIdx := slotPayload.fifoIdx
    loadCFinishEvent.needMask := "b100".U
    loadCFinishEvent.row := row
    loadCFinishEvent.column := col
    loadCFinishEvent.transpose := Mux(op === TaskCtrlOpKind.ZeroAcc, false.B, lsu.transpose)
    loadCFinishEvent.isAcc := true.B
    loadCFinishEvent.slotId := owner
    loadCFinishEvent.seqId := slotPayload.seqId
    loadCFinishEventEn := true.B
  }

  private def computeEvent(owner: UInt, eventType: UInt): ComputeEventEntry = {
    val event = Wire(new ComputeEventEntry)
    val payload = slotPayloads(owner)
    val mma = decodeMma(payload.ctrl)
    event.eventType := eventType
    event.aReg := mma.ms1(1, 0)
    event.bReg := mma.ms2(1, 0)
    event.cReg := mma.md(1, 0)
    event.fifoIdx := payload.fifoIdx
    event.mtilem := mma.mtilem
    event.mtilen := mma.mtilen
    event.mtilek := computeKBytes(mma)
    event.isMma := true.B
    event.isFp := mma.isfp
    event.slotId := owner
    event.seqId := payload.seqId
    event
  }

  private def storeEvent(owner: UInt, eventType: UInt): StoreEventEntry = {
    val event = Wire(new StoreEventEntry)
    val slotPayload = slotPayloads(owner)
    val lsu = decodeLsu(slotPayload.ctrl)

    event.eventType := eventType
    event.regId := lsu.ms(1, 0)
    event.fifoIdx := slotPayload.fifoIdx
    event.row := lsu.row
    event.column := lsu.column
    event.transpose := lsu.transpose
    event.isAcc := lsu.isacc
    event.slotId := owner
    event.seqId := slotPayload.seqId
    event
  }

  val storeFinishOwner = Mux(trStorer0Done, fuTrStorer0.ownerSlot, fuAccStorer0.ownerSlot)

  // ===================== Release DiffTest alignment =====================
  if (EnableDifftest) {
    val releaseFinish = CuteDifftest(new DiffAmuFinishEvent, delay = 3, dontCare = true)

    releaseFinish.coreid := Mux(releaseDone, issueCtrl.coreid.get, 0.U)
    releaseFinish.index := 1.U
    releaseFinish.valid := releaseDone
    releaseFinish.pc := Mux(releaseDone, issueCtrl.pc.get, 0.U)

    when(releaseDone) {
      dontTouch(issueSlotIdx)
    }
  }

  // ===================== ChiselDB log commit =====================
  loadEventTable.log(loadAllocateEvent, loadAllocateEventEn, "LoadAllocate", clock, reset)
  loadEventTable.log(loadIssueEvent, loadIssueEventEn, "LoadIssue", clock, reset)
  loadEventTable.log(loadAFinishEvent, loadAFinishEventEn, "LoadFinish", clock, reset)
  loadEventTable.log(loadBFinishEvent, loadBFinishEventEn, "LoadFinish", clock, reset)
  loadEventTable.log(loadCFinishEvent, loadCFinishEventEn, "LoadFinish", clock, reset)

  val computeIssued = issueFire && issueSlot.opKind === TaskCtrlOpKind.Compute
  val storeIssued = issueFire && issueSlot.opKind === TaskCtrlOpKind.Store
  computeEventTable.log(computeEvent(issueSlotIdx, 0.U), computeIssued, "ComputeIssue", clock, reset)
  computeEventTable.log(computeEvent(fuCompute.ownerSlot, 1.U), adcDone, "ComputeReadAFinish", clock, reset)
  computeEventTable.log(computeEvent(fuCompute.ownerSlot, 2.U), bdcDone, "ComputeReadBFinish", clock, reset)
  computeEventTable.log(computeEvent(fuCompute.ownerSlot, 3.U), cdcDone, "ComputeWriteCFinish", clock, reset)

  storeEventTable.log(storeEvent(issueSlotIdx, 0.U), storeIssued, "StoreIssue", clock, reset)
  storeEventTable.log(storeEvent(storeReadOwner, 2.U), storeReadDone, "StoreSourceRelease", clock, reset)
  storeEventTable.log(storeEvent(storeFinishOwner, 1.U), storeDone, "StoreFinish", clock, reset)

  releaseEventTable.log(releaseIssueEvent, releaseIssueEventEn, "ReleaseIssue", clock, reset)
  matrixPrefetchDescTable.zip(io.matrixPrefetch).foreach { case (table, matrixPrefetch) =>
    table.log(
      matrixPrefetch.allocate.bits,
      matrixPrefetch.allocate.valid,
      "DescriptorAllocate",
      clock,
      reset
    )
  }
  for {
    table <- cStoreDescTable
    desc <- cStoreDesc
    enable <- cStoreDescEn
  } table.log(desc, enable, "StoreDescriptor", clock, reset)

  val completedMma = decodeMma(slotPayloads(fuCompute.ownerSlot).ctrl)
  val mmaDoneType = decodeMmaComputeType(completedMma)
  io.perfProbe.ownedWork := ownedWork
  io.perfProbe.retire := retireFire
  io.perfProbe.trLoader0Done := loadAFinishEventEn
  io.perfProbe.trLoader1Done := loadBFinishEventEn
  io.perfProbe.accLoader0Done := loadCFinishEventEn
  io.perfProbe.storeDone := storeDone
  io.perfProbe.compDone := cdcDone
  io.perfProbe.releaseDone := releaseDone
  io.perfProbe.mmaNonfpDone := cdcDone && !completedMma.isfp
  io.perfProbe.mmaFp16Done := cdcDone && (mmaDoneType === MteComputeType.F16F16F32)
  io.perfProbe.mmaBf16Done := cdcDone && (mmaDoneType === MteComputeType.BF16BF16F32)
  io.perfProbe.mmaTf32Done := cdcDone && (mmaDoneType === MteComputeType.TF32TF32F32)
  // Retain observer ABI: trLoader0/trLoader1 are physical TL0/TL1 activity, independent of opcode.
  io.perfProbe.trLoader0Active := fuTrLoader0.busy
  io.perfProbe.trLoader1Active := fuTrLoader1.busy
  io.perfProbe.accLoader0Active := fuAccLoader0.busy
  io.perfProbe.mteActive := fuCompute.busy
  io.perfProbe.accStorer0Active := fuAccStorer0.busy
}
