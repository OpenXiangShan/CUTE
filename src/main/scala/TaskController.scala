/***************************************************************************************
* SPDX-License-Identifier: Apache-2.0 AND MulanPSL-2.0
*
* The original OpenCUTE code is licensed under the Apache License, Version 2.0.
* You may obtain a copy of the Apache License at:
*          https://www.apache.org/licenses/LICENSE-2.0
*
* OpenXiangShan modified this file for XSAI.
* These modifications are licensed under Mulan PSL v2.
* You can use these modifications according to the terms and conditions of Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

// The ADC, BDC and CDC microtask defaults and valid signals are adapted
// from Jinpeng Ye's OpenCUTE task controller.
// https://github.com/OpenCUTE/CUTE/blob/d6569cedde99f5cb4ae954504812c88cc2268673/src/main/scala/TaskController.scala#L39-L69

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

/*
 * TaskController scheduling overview:
 * - Decode AMU instructions into a fixed-size issue window.
 * - Build dependencies at enqueue time from static read/write footprints.
 * - Scan the window oldest-first and issue at most one ready slot per cycle.
 * - Route completion back through FU ownerSlot; retire only from the window head.
 * - Release and NopLike stay local; ZeroAcc and ZeroTr map to load-like aliases.
 */
class TaskControllerIO(implicit p: Parameters) extends CuteBundle {
  val ygjkctrl = Flipped(new YGJKControl)
  val ADC_MicroTask_Config = new ADCMicroTaskConfigIO
  val BDC_MicroTask_Config = new BDCMicroTaskConfigIO
  val CDC_MicroTask_Config = new CDCMicroTaskConfigIO
  val trLoader0Config = new TrLoadTaskConfigIO
  val trLoader1Config = new TrLoadTaskConfigIO
  val scaleLoaders = Option.when(cuteMatrixExtension.enableScalingFactor)(Vec(2, new ScaleTransferPort))
  val accMemoryConfig = new AccMemoryTaskConfigIO
  val trStorer0 = new TrStoreControlIO
  val MTE_MicroTask_Config = new MTEMicroTaskConfigIO
  val tailNibbles = Output(UInt(log2Ceil(2 * ReduceWidthByte).W))
  val DebugTimeStampe = Input(UInt(32.W))
  val perfProbe = Output(new TaskControllerPerfProbe)
  val matrixPrefetch = Option.when(EnableMatrixPrefetch)(Output(new MatrixPrefetchControl))
}

abstract class BaseTaskController(implicit p: Parameters) extends CuteModule {
  val io = IO(new TaskControllerIO)
}

object TaskCtrlOpKind extends ChiselEnum {
  val NopLike, LoadA, LoadB, LoadC, Compute, Store, Release, ZeroAcc, ZeroTr, ScaleLoad = Value
}

class TaskController(implicit p: Parameters) extends BaseTaskController {
  dontTouch(io)

  // Scheduler flow: decode -> window/dependency build -> oldest-ready issue -> done/retire/enqueue.
  // Release/NopLike stay scheduler-local; ZeroAcc/ZeroTr remain mzero-like load aliases.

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


  io.BDC_MicroTask_Config.dataType := 0.U
  io.BDC_MicroTask_Config.MatrixRegTensor_M := 0.U
  io.BDC_MicroTask_Config.MatrixRegTensor_K := 0.U
  io.BDC_MicroTask_Config.MatrixRegTensor_N := 0.U
  io.BDC_MicroTask_Config.MatrixRegId := 0.U
  io.BDC_MicroTask_Config.Is_Transpose := false.B
  io.BDC_MicroTask_Config.MicroTaskValid := false.B
  io.BDC_MicroTask_Config.MicroTaskEndReady := false.B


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
  io.tailNibbles := 0.U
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

  private val computeIssueEvent = WireInit(0.U.asTypeOf(new ComputeEventEntry))
  private val computeIssueEventEn = WireInit(false.B)
  private val computeReadAFinishEvent = WireInit(0.U.asTypeOf(new ComputeEventEntry))
  private val computeReadAFinishEventEn = WireInit(false.B)
  private val computeReadBFinishEvent = WireInit(0.U.asTypeOf(new ComputeEventEntry))
  private val computeReadBFinishEventEn = WireInit(false.B)
  private val computeWriteCFinishEvent = WireInit(0.U.asTypeOf(new ComputeEventEntry))
  private val computeWriteCFinishEventEn = WireInit(false.B)

  private val storeIssueEvent = WireInit(0.U.asTypeOf(new StoreEventEntry))
  private val storeIssueEventEn = WireInit(false.B)
  private val storeFinishEvent = WireInit(0.U.asTypeOf(new StoreEventEntry))
  private val storeFinishEventEn = WireInit(false.B)

  private val releaseIssueEvent = WireInit(0.U.asTypeOf(new ReleaseEventEntry))
  private val releaseIssueEventEn = WireInit(false.B)

  private val commandFifo = Module(new Queue(new AmuCtrlIO, DecodedAmuCtrlFIFODepth))
  commandFifo.io.enq <> io.ygjkctrl.amuCtrl

  // TRs occupy the low bits and ACCs the high bits. MMA updates its ACC
  // in place, so its destination covers both the read and the write.
  class RegisterAccess extends Bundle {
    val readA = UInt(TrMatrixRegCount.W)
    val readB = UInt(TrMatrixRegCount.W)
    val storeSrc = UInt((TrMatrixRegCount + AccMatrixRegCount).W)
    val dst = UInt((TrMatrixRegCount + AccMatrixRegCount).W)
  }

  // ===================== Issue window state =====================
  class IssueWindowSlot extends Bundle {
    val valid = Bool()
    val issued = Bool()
    val completed = Bool()
    val readADone = Bool()
    val readBDone = Bool()
    val waitCompleteMask = UInt(WinDepth.W)
    val waitReadAMask = UInt(WinDepth.W)
    val waitReadBMask = UInt(WinDepth.W)
    val opKind = TaskCtrlOpKind()
  }

  class IssueWindowPayload(implicit p: Parameters) extends CuteBundle {
    val ctrl = new AmuCtrlIO
    val access = new RegisterAccess
    // Load and compute are disjoint. Reuse the count and tail fields for K.
    val beatsOrGroups = UInt(MatrixRegMaxTensorDimBitSize.W)
    val tailBytesOrNibbles = UInt(log2Ceil(outsideDataWidthByte + 1).W)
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

  private val scaleLoaders = io.scaleLoaders.toSeq.flatMap(_.toSeq).map { port =>
    port -> RegInit(0.U.asTypeOf(new FuTracker))
  }
  val fuTrLoader0 = RegInit(0.U.asTypeOf(new FuTracker))
  val fuTrLoader1 = RegInit(0.U.asTypeOf(new FuTracker))
  val fuAccLoader0 = RegInit(0.U.asTypeOf(new FuTracker))
  val fuCompute = RegInit(0.U.asTypeOf(new FuTracker))
  val fuTrStorer0 = RegInit(0.U.asTypeOf(new FuTracker))
  val fuAccStorer0 = RegInit(0.U.asTypeOf(new FuTracker))

  private def slotOH(idx: UInt): UInt = UIntToOH(idx, WinDepth)
  private def trMask(id: UInt): UInt = UIntToOH(id(TrMatrixRegIdWidth - 1, 0), TrMatrixRegCount)
  private def accMask(id: UInt): UInt =
    Cat(UIntToOH(id(AccMatrixRegIdWidth - 1, 0), AccMatrixRegCount), 0.U(TrMatrixRegCount.W))

  private def decodeMma(ctrl: AmuCtrlIO): AmuMmaIO = ctrl.data.asTypeOf(new AmuMmaIO)
  private def decodeLsu(ctrl: AmuCtrlIO): AmuLsuIO = ctrl.data.asTypeOf(new AmuLsuIO)
  private def decodeArith(ctrl: AmuCtrlIO): AmuArithIO = ctrl.data.asTypeOf(new AmuArithIO)
  private def isMzeroLike(arith: AmuArithIO): Bool = arith.opType(8, 2) === "b1101110".U

  // ===================== Done handshakes (level-ready) =====================
  val trLoader0OwnerValid = fuTrLoader0.busy && slots(fuTrLoader0.ownerSlot).valid
  val trLoader1OwnerValid = fuTrLoader1.busy && slots(fuTrLoader1.ownerSlot).valid
  val accLoader0OwnerValid = fuAccLoader0.busy && slots(fuAccLoader0.ownerSlot).valid
  val trStorer0OwnerValid = fuTrStorer0.busy && slots(fuTrStorer0.ownerSlot).valid
  val accStorer0OwnerValid = fuAccStorer0.busy && slots(fuAccStorer0.ownerSlot).valid
  val computeOwnerValid = fuCompute.busy && slots(fuCompute.ownerSlot).valid

  // Both halves of mzero.tr complete together, even when TL and SL finish out of order.
  if (scaleLoaders.isEmpty) {
    io.trLoader0Config.MicroTaskEndReady := trLoader0OwnerValid
    io.trLoader1Config.MicroTaskEndReady := trLoader1OwnerValid
  } else {
    val trLoaders = Seq(io.trLoader0Config -> fuTrLoader0, io.trLoader1Config -> fuTrLoader1)
    for ((sl, fu) <- scaleLoaders) {
      val zero = slots(fu.ownerSlot).opKind === TaskCtrlOpKind.ZeroTr
      val trDone = trLoaders.map { case (tl, tr) =>
        tr.busy && tr.ownerSlot === fu.ownerSlot && tl.MicroTaskEndValid
      }.reduce(_ || _)
      sl.done.ready := fu.busy && (!zero || trDone)
    }
    for ((tl, fu) <- trLoaders) {
      val zero = slots(fu.ownerSlot).opKind === TaskCtrlOpKind.ZeroTr
      val scaleDone = scaleLoaders.map { case (sl, scale) =>
        scale.busy && scale.ownerSlot === fu.ownerSlot && sl.done.valid
      }.reduce(_ || _)
      tl.MicroTaskEndReady := fu.busy && (!zero || scaleDone)
    }
  }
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
  val deqValid = commandFifo.io.deq.valid
  val deqCtrl = commandFifo.io.deq.bits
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

  when (deqValid && deqIsLsu && deqLsu.isScale) {
    assert(cuteMatrixExtension.enableScalingFactor.B && !deqLsu.isacc)
  }
  val deqOpKind = Wire(TaskCtrlOpKind())
  deqOpKind := TaskCtrlOpKind.NopLike
  when(deqIsMma) {
    val supported = decodeMmaComputeType(deqMma) =/= MteComputeType.ComputeTypeUndef
    when(deqValid) { assert(supported, "Unsupported CUTE MMA operation") }
    when(supported) { deqOpKind := TaskCtrlOpKind.Compute }
  }.elsewhen(deqIsLoad && deqLsu.isScale) {
    deqOpKind := TaskCtrlOpKind.ScaleLoad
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

  val access = WireInit(0.U.asTypeOf(new RegisterAccess))
  switch(deqOpKind) {
    is(TaskCtrlOpKind.Compute) {
      access.readA := trMask(deqMma.ms1)
      access.readB := trMask(deqMma.ms2)
      access.dst := accMask(deqMma.md)
    }
    is(TaskCtrlOpKind.LoadA, TaskCtrlOpKind.LoadB, TaskCtrlOpKind.ScaleLoad) { access.dst := trMask(deqLsu.ms) }
    is(TaskCtrlOpKind.LoadC) { access.dst := accMask(deqLsu.ms) }
    is(TaskCtrlOpKind.ZeroTr) { access.dst := trMask(deqArith.md) }
    is(TaskCtrlOpKind.ZeroAcc) { access.dst := accMask(deqArith.md) }
    is(TaskCtrlOpKind.Store) {
      access.storeSrc := Mux(deqLsu.isacc, accMask(deqLsu.ms), trMask(deqLsu.ms))
    }
  }

  // Read-only users contend for a TR port only after issue.
  val mmaPortA = RegInit(0.U(TrMatrixRegCount.W))
  val mmaPortB = RegInit(0.U(TrMatrixRegCount.W))
  val storePort = RegInit(0.U(TrMatrixRegCount.W))
  assert(!((mmaPortA | mmaPortB) & storePort).orR, "Conflicting TR read port owners")

  // ===================== Oldest-ready issue selection (based on cycle-start state) =====================
  val completedVec = VecInit(slots.map(s => s.valid && s.completed)).asUInt
  val readAVec = VecInit(slots.map(s => s.valid && s.readADone)).asUInt
  val readBVec = VecInit(slots.map(s => s.valid && s.readBDone)).asUInt

  val trLoader0Ready = !fuTrLoader0.busy && io.trLoader0Config.MicroTaskReady
  val trLoader1Ready = !fuTrLoader1.busy && io.trLoader1Config.MicroTaskReady
  val trLoadReady = trLoader0Ready || trLoader1Ready

  private val scaleReady = scaleLoaders.map { case (port, fu) => port.command.ready && !fu.busy }
  private val anyScaleReady = scaleReady.foldLeft(false.B)(_ || _)
  val accLoadReady = !fuAccLoader0.busy && io.accMemoryConfig.LoadMicroTaskReady
  val accStoreReady = !fuAccStorer0.busy && io.accMemoryConfig.StoreMicroTaskReady
  val computeReady = !fuCompute.busy && io.ADC_MicroTask_Config.MicroTaskReady &&
    io.BDC_MicroTask_Config.MicroTaskReady && io.CDC_MicroTask_Config.MicroTaskReady

  val readyBySlot = Wire(Vec(WinDepth, Bool()))
  for (i <- 0 until WinDepth) {
    val slot = slots(i)
    val payload = slotPayloads(i)
    val age = (i.U + WinDepth.U - winHead)(SlotIdxWidth - 1, 0)
    val depsReady = (slot.waitCompleteMask & ~completedVec) === 0.U &&
      (slot.waitReadAMask & ~readAVec) === 0.U && (slot.waitReadBMask & ~readBVec) === 0.U

    val trStoreReady = !fuTrStorer0.busy && !((mmaPortA | mmaPortB) & payload.access.storeSrc).orR
    val mmaPortsFree = !((payload.access.readA | payload.access.readB) & storePort).orR
    val slotFuReady = MuxLookup(slot.opKind.asUInt, true.B)(Seq(
      TaskCtrlOpKind.LoadA.asUInt -> trLoadReady,
      TaskCtrlOpKind.LoadB.asUInt -> trLoadReady,
      TaskCtrlOpKind.LoadC.asUInt -> accLoadReady,
      TaskCtrlOpKind.ZeroAcc.asUInt -> accLoadReady,
      TaskCtrlOpKind.ZeroTr.asUInt -> (trLoadReady && (scaleLoaders.isEmpty.B || anyScaleReady)),
      TaskCtrlOpKind.ScaleLoad.asUInt -> anyScaleReady,
      TaskCtrlOpKind.Store.asUInt -> Mux(decodeLsu(payload.ctrl).isacc, accStoreReady, trStoreReady),
      TaskCtrlOpKind.Compute.asUInt -> (mmaPortsFree && computeReady)
    ))
    // Enqueue and in-order retirement maintain a contiguous circular window.
    assert(slot.valid === (age < winCount), "issue window valid bits disagree with pointers")
    readyBySlot(i) := slot.valid && !slot.issued && depsReady && slotFuReady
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
  val grantOH = Mux(releaseHoldValid, slotOH(releaseHoldSlotIdx), issueSlotOH)
  val issueFound = releaseHoldValid || normalIssueFound
  val issueSlotIdx = OHToUInt(grantOH)
  // A valid grant selects exactly one slot, preserving its opKind encoding.
  val issueSlot = suppressEnumCastWarning { Mux1H(grantOH, slots) }
  val issuePayload = Mux1H(grantOH, slotPayloads)
  assert(!issueFound || issueSlot.opKind.isValid, "invalid issue operation")
  val issueSelectedIsRelease = issueFound && issueSlot.opKind === TaskCtrlOpKind.Release
  val selectedRelease = issuePayload.ctrl.data.asTypeOf(new AmuReleaseIO)
  io.ygjkctrl.mrelease.valid := issueSelectedIsRelease
  io.ygjkctrl.mrelease.bits.msyncRd(selectedRelease.msyncRd) := true.B
  val issueFire = issueFound && (!issueSelectedIsRelease || io.ygjkctrl.mrelease.ready)

  val releaseDone = issueFire && issueSelectedIsRelease
  when(issueSelectedIsRelease && !io.ygjkctrl.mrelease.ready) {
    releaseHoldValid := true.B
    releaseHoldSlotIdx := issueSlotIdx
  }.elsewhen(releaseDone) {
    releaseHoldValid := false.B
  }

  // ===================== Retirement lookahead (after done convergence) =====================
  val headSlot = slots(winHead)

  val headDoneByFu =
    scaleLoaders.map { case (p, fu) => p.done.fire && fu.ownerSlot === winHead }.foldLeft(false.B)(_ || _) ||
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
  val enqueueCanFire = deqValid && (!windowFull || retireFire)
  commandFifo.io.deq.ready := enqueueCanFire
  val enqueueFire = commandFifo.io.deq.fire

  val enqueueSlotIdx = Mux(windowFull, winHead, winTail)
  val ownedWork = deqValid || (winCount =/= 0.U)

  // ===================== Issue dispatch bridge =====================
  val issueCtrl = issuePayload.ctrl
  val issueLsu = decodeLsu(issueCtrl)
  val issueTrLoader1 = !trLoader0Ready && trLoader1Ready
  val issueMma = decodeMma(issueCtrl)
  val issueArith = decodeArith(issueCtrl)

  // K is an element count. Keep the low nibble of an odd INT4 tail.
  private def computeKNibbles(mma: AmuMmaIO): UInt = {
    val k = mma.mtilek
    val unscaled = MuxLookup(mma.types1(1, 0), k)(Seq(
      Bundles.MSew.e8 -> (k << 1),
      Bundles.MSew.e16 -> (k << 2),
      Bundles.MSew.e32 -> (k << 3)
    ))
    Mux(mma.blockScaled, Mux(AmuScaleType.is4Bit(mma.types1), k, k << 1), unscaled)
  }

  private def computeKBytes(mma: AmuMmaIO): UInt = (computeKNibbles(mma) +& 1.U) >> 1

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

  private def decodeMmaComputeType(mma: AmuMmaIO): UInt = {
    import FpeOp._
    // Unscaled sources encode width and signedness or FP variant.
    val encodings = Seq(
      (false, 0, 0, U8U8I32), (false, 4, 0, I8U8I32),
      (false, 0, 4, U8I8I32), (false, 4, 4, I8I8I32),
      (false, 3, 3, U4U4I32), (false, 7, 3, I4U4I32),
      (false, 3, 7, U4I4I32), (false, 7, 7, I4I4I32),
      (true, 0, 0, Fp8e5m2F32), (true, 4, 4, Fp8e4m3F32),
      (true, 1, 1, F16F16F32), (true, 5, 5, BF16BF16F32),
      (true, 6, 6, TF32TF32F32))
    val unscaled = MuxLookup(Cat(mma.isfp, mma.types1, mma.types2), MteComputeType.ComputeTypeUndef)(
      encodings.collect { case (fp, a, b, op) if cuteFpeConfig.enabledOps(op) =>
        (((if (fp) 64 else 0) | (a << 3) | b).U(7.W), op.id.U(FpeOp.Width.W))
      })
    val scaledEncodings = Seq(
      AmuScaleType.Nvfp4     -> Nvfp4F32,
      AmuScaleType.Mxfp4     -> Mxfp4F32,
      AmuScaleType.Mxint4    -> Mxint4F32,
      AmuScaleType.Mxfp8E5M2 -> Mxfp8e5m2F32,
      AmuScaleType.Mxfp8E4M3 -> Mxfp8e4m3F32)
    val scaled = MuxLookup(mma.types1, MteComputeType.ComputeTypeUndef)(
      scaledEncodings.collect { case (code, op) if cuteFpeConfig.enabledOps(op) =>
        code.U -> op.id.U(FpeOp.Width.W)
      })
    Mux(mma.blockScaled, scaled, unscaled)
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
    val startingCompute = issueFire && issueSlot.opKind === TaskCtrlOpKind.Compute
    matrixPrefetch.compute.valid := fuCompute.busy || startingCompute
    matrixPrefetch.compute.bits := Mux(startingCompute, issuePayload.seqId,
      slotPayloads(fuCompute.ownerSlot).seqId)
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
    cfg.MatrixRegTensor_K := issuePayload.beatsOrGroups
    cfg.Tensor.K_Beat_Count := issuePayload.beatsOrGroups
    cfg.Tensor.TailByteMask := issuePayload.tailBytesOrNibbles
    cfg.Tensor.HasTail := issuePayload.tailBytesOrNibbles.orR
    cfg.Tensor.oddE4Tail := issuePayload.trOddTail
  }

  // The descriptor is consumed only on command.fire. Keep FU readiness off
  // the data bus, as on the TR load descriptor above.
  io.trStorer0.command.bits.regId := issueLsu.ms(1, 0)
  io.trStorer0.command.bits.base := issueLsu.baseAddr
  io.trStorer0.command.bits.stride := issueLsu.stride
  // TS0 and SS0 share the TR read dependency and completion tracker.
  // Only data B arrives as K/N. Scale commands already carry rows/groups.
  val swapStoreDims = issueLsu.isB && !issueLsu.isScale
  io.trStorer0.command.bits.rows := Mux(swapStoreDims, issueLsu.column, issueLsu.row)
  io.trStorer0.command.bits.columns := Mux(swapStoreDims, issueLsu.row, issueLsu.column)
  io.trStorer0.command.bits.widths := issueLsu.widths
  io.trStorer0.command.bits.transpose := issueLsu.transpose

  val issueZeroTr = issueSlot.opKind === TaskCtrlOpKind.ZeroTr
  for (((port, _), i) <- scaleLoaders.zipWithIndex) {
    val selected = scaleReady(i) && !scaleReady.take(i).foldLeft(false.B)(_ || _)
    port.command.valid := issueFire && (issueZeroTr || issueSlot.opKind === TaskCtrlOpKind.ScaleLoad) && selected
    val c = port.command.bits
    c.regId := Mux(issueZeroTr, issueArith.md, issueLsu.ms)
    c.base := issueLsu.baseAddr
    c.stride := issueLsu.stride
    c.transpose := !issueZeroTr && issueLsu.transpose
    c.zero := issueZeroTr
    c.rows := Mux(issueZeroTr, Tensor_MN.U, issueLsu.row)
    c.groups := Mux(issueZeroTr, cuteMatrixExtension.scaleRowBytes(Tensor_K).U, issueLsu.column)
    c.pc.zip(issueCtrl.pc).foreach { case (dst, src) => dst := src }
    c.coreid.zip(issueCtrl.coreid).foreach { case (dst, src) => dst := src }
  }

  when(issueFire) {
    switch(issueSlot.opKind) {
      is(TaskCtrlOpKind.LoadA, TaskCtrlOpKind.LoadB, TaskCtrlOpKind.ZeroTr) {
        val regId = Mux(issueZeroTr, issueArith.md(1, 0), issueLsu.ms(1, 0))
        val isB = issueSlot.opKind === TaskCtrlOpKind.LoadB
        for ((cfg, unit) <- Seq(io.trLoader0Config, io.trLoader1Config).zipWithIndex) {
          cfg.LoadTaskInfo.Is_FullLoad := !issueZeroTr
          cfg.LoadTaskInfo.Is_ZeroLoad := issueZeroTr
          when (issueZeroTr) {
            cfg.Tensor.widths := Bundles.MSew.e8
            cfg.MatrixRegTensor_M := cuteParams.Tensor_MN.U
            cfg.MatrixRegTensor_K := (cuteParams.Tensor_K / ReduceWidthByte).U
          }
          cfg.MatrixRegId := regId
          cfg.PrefetchTaskId.foreach(_ := issuePayload.seqId)
          cfg.PrefetchStream.foreach(_ := Mux(isB, MatrixPrefetchStream.b, MatrixPrefetchStream.a))
          cfg.Conherent := true.B
          cfg.Is_Transpose := !issueZeroTr && issueLsu.transpose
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
          event.row := Mux(issueZeroTr, 0.U, issueLsu.row)
          event.column := Mux(issueZeroTr, 0.U, issueLsu.column)
          event.transpose := !issueZeroTr && issueLsu.transpose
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
        val nVal = issuePayload.beatsOrGroups

        io.accMemoryConfig.ApplicationTensor_C.ApplicationTensor_C_BaseVaddr := issueLsu.baseAddr
        io.accMemoryConfig.ApplicationTensor_C.ApplicationTensor_C_Stride_M := issueLsu.stride
        io.accMemoryConfig.ApplicationTensor_C.BlockTensor_C_BaseVaddr := issueLsu.baseAddr
        io.accMemoryConfig.ApplicationTensor_C.dataType := loadDataType(issueLsu.widths)
        io.accMemoryConfig.ApplicationTensor_C.HasTail := issuePayload.tailBytesOrNibbles.orR
        io.accMemoryConfig.ApplicationTensor_C.TailByteMask := issuePayload.tailBytesOrNibbles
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
        val groups = issuePayload.beatsOrGroups
        io.tailNibbles := issuePayload.tailBytesOrNibbles
        val mmaComputeType = decodeMmaComputeType(issueMma)

        io.ADC_MicroTask_Config.MicroTaskValid := true.B
        io.BDC_MicroTask_Config.MicroTaskValid := true.B
        io.CDC_MicroTask_Config.MicroTaskValid := true.B

        io.ADC_MicroTask_Config.dataType := ElementDataType.DataTypeWidth8
        io.ADC_MicroTask_Config.MatrixRegTensor_M := mVal
        io.ADC_MicroTask_Config.MatrixRegTensor_N := nVal
        io.ADC_MicroTask_Config.MatrixRegTensor_K := groups
        io.ADC_MicroTask_Config.MatrixRegId := aReg
        io.ADC_MicroTask_Config.Is_Transpose := false.B

        io.BDC_MicroTask_Config.dataType := ElementDataType.DataTypeWidth8
        io.BDC_MicroTask_Config.MatrixRegTensor_M := mVal
        io.BDC_MicroTask_Config.MatrixRegTensor_N := nVal
        io.BDC_MicroTask_Config.MatrixRegTensor_K := groups
        io.BDC_MicroTask_Config.MatrixRegId := bReg
        io.BDC_MicroTask_Config.Is_Transpose := false.B

        io.CDC_MicroTask_Config.ApplicationTensor_C.dataType := ElementDataType.DataTypeWidth32
        io.CDC_MicroTask_Config.MatrixRegTensor_M := mVal
        io.CDC_MicroTask_Config.MatrixRegTensor_N := nVal
        io.CDC_MicroTask_Config.MatrixRegTensor_K := groups
        io.CDC_MicroTask_Config.MatrixRegId := cReg
        io.CDC_MicroTask_Config.Is_Transpose := false.B
        io.CDC_MicroTask_Config.Is_AfterOps_Tile := false.B
        if (EnableDifftest) {
          io.CDC_MicroTask_Config.pc.get := issueCtrl.pc.get
          io.CDC_MicroTask_Config.coreid.get := issueCtrl.coreid.get
        }

        io.MTE_MicroTask_Config.MicroTaskValid := true.B
        io.MTE_MicroTask_Config.computeType := mmaComputeType

        computeIssueEvent.eventType := 0.U
        computeIssueEvent.aReg := aReg
        computeIssueEvent.bReg := bReg
        computeIssueEvent.cReg := cReg
        computeIssueEvent.fifoIdx := issuePayload.fifoIdx
        computeIssueEvent.mtilem := mVal
        computeIssueEvent.mtilen := nVal
        computeIssueEvent.mtilek := computeKBytes(issueMma)
        computeIssueEvent.isMma := true.B
        computeIssueEvent.isFp := issueMma.isfp
        computeIssueEvent.slotId := issueSlotIdx
        computeIssueEvent.seqId := issuePayload.seqId
        computeIssueEventEn := true.B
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
        }

        when(issueLsu.isacc) {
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

        storeIssueEvent.eventType := 0.U
        storeIssueEvent.regId := regIdx
        storeIssueEvent.fifoIdx := issuePayload.fifoIdx
        storeIssueEvent.row := issueLsu.row
        storeIssueEvent.column := issueLsu.column
        storeIssueEvent.transpose := issueLsu.transpose
        storeIssueEvent.isAcc := issueLsu.isacc
        storeIssueEvent.slotId := issueSlotIdx
        storeIssueEvent.seqId := issuePayload.seqId
        storeIssueEventEn := true.B
      }

      is(TaskCtrlOpKind.Release) {
        val issueRelease = issueCtrl.data.asTypeOf(new AmuReleaseIO)

        releaseIssueEvent.eventType := 0.U
        releaseIssueEvent.msync := issueRelease.msyncRd
        releaseIssueEvent.slotId := issueSlotIdx
        releaseIssueEvent.seqId := issuePayload.seqId
        releaseIssueEventEn := true.B
      }

      is(TaskCtrlOpKind.NopLike) {
        // NopLike no-op: issue/complete in scheduler only.
      }
    }
  }

  // ===================== State update: done -> retire -> enqueue -> issue =====================
  for ((port, fu) <- scaleLoaders) {
    when(port.command.fire) {
      fu.busy := true.B
      fu.ownerSlot := issueSlotIdx
    }
    when(port.done.fire) {
      fu.busy := false.B
      slots(fu.ownerSlot).completed := true.B
    }
  }

  when(trLoader0Done) {
    val owner = fuTrLoader0.ownerSlot
    assert(slots(owner).valid, "TaskController: trLoader0 owner slot invalid on done")
    slots(owner).completed := true.B
    fuTrLoader0.busy := false.B
  }

  when(trLoader1Done) {
    val owner = fuTrLoader1.ownerSlot
    assert(slots(owner).valid, "TaskController: trLoader1 owner slot invalid on done")
    slots(owner).completed := true.B
    fuTrLoader1.busy := false.B
  }

  when(accLoader0Done) {
    val owner = fuAccLoader0.ownerSlot
    assert(slots(owner).valid, "TaskController: accMemory-load owner slot invalid on done")
    slots(owner).completed := true.B
    fuAccLoader0.busy := false.B
  }

  for ((done, fu) <- Seq((trStorer0Done, fuTrStorer0), (accStorer0Done, fuAccStorer0))) {
    when(done) {
      val owner = fu.ownerSlot
      assert(slots(owner).valid, "TaskController: store owner slot invalid on done")
      slots(owner).completed := true.B
      fu.busy := false.B
    }
  }

  when(trStorer0Done) { storePort := 0.U }

  when(adcDone) {
    mmaPortA := 0.U
    val owner = fuCompute.ownerSlot
    assert(slots(owner).valid, "TaskController: ADC owner slot invalid on done")
    assert(!slots(owner).readADone, "TaskController: duplicated ADC done")
    slots(owner).readADone := true.B

    val slotPayload = slotPayloads(owner)
    val mma = decodeMma(slotPayload.ctrl)
    computeReadAFinishEvent.eventType := 1.U
    computeReadAFinishEvent.aReg := mma.ms1(1, 0)
    computeReadAFinishEvent.bReg := mma.ms2(1, 0)
    computeReadAFinishEvent.cReg := mma.md(1, 0)
    computeReadAFinishEvent.fifoIdx := slotPayload.fifoIdx
    computeReadAFinishEvent.mtilem := mma.mtilem
    computeReadAFinishEvent.mtilen := mma.mtilen
    computeReadAFinishEvent.mtilek := computeKBytes(mma)
    computeReadAFinishEvent.isMma := true.B
    computeReadAFinishEvent.isFp := mma.isfp
    computeReadAFinishEvent.slotId := owner
    computeReadAFinishEvent.seqId := slotPayload.seqId
    computeReadAFinishEventEn := true.B
  }

  when(bdcDone) {
    mmaPortB := 0.U
    val owner = fuCompute.ownerSlot
    assert(slots(owner).valid, "TaskController: BDC owner slot invalid on done")
    assert(!slots(owner).readBDone, "TaskController: duplicated BDC done")
    slots(owner).readBDone := true.B

    val slotPayload = slotPayloads(owner)
    val mma = decodeMma(slotPayload.ctrl)
    computeReadBFinishEvent.eventType := 2.U
    computeReadBFinishEvent.aReg := mma.ms1(1, 0)
    computeReadBFinishEvent.bReg := mma.ms2(1, 0)
    computeReadBFinishEvent.cReg := mma.md(1, 0)
    computeReadBFinishEvent.fifoIdx := slotPayload.fifoIdx
    computeReadBFinishEvent.mtilem := mma.mtilem
    computeReadBFinishEvent.mtilen := mma.mtilen
    computeReadBFinishEvent.mtilek := computeKBytes(mma)
    computeReadBFinishEvent.isMma := true.B
    computeReadBFinishEvent.isFp := mma.isfp
    computeReadBFinishEvent.slotId := owner
    computeReadBFinishEvent.seqId := slotPayload.seqId
    computeReadBFinishEventEn := true.B
  }

  when(cdcDone) {
    val owner = fuCompute.ownerSlot
    assert(slots(owner).valid, "TaskController: CDC owner slot invalid on done")
    slots(owner).completed := true.B
    fuCompute.busy := false.B

    val slotPayload = slotPayloads(owner)
    val mma = decodeMma(slotPayload.ctrl)
    computeWriteCFinishEvent.eventType := 3.U
    computeWriteCFinishEvent.aReg := mma.ms1(1, 0)
    computeWriteCFinishEvent.bReg := mma.ms2(1, 0)
    computeWriteCFinishEvent.cReg := mma.md(1, 0)
    computeWriteCFinishEvent.fifoIdx := slotPayload.fifoIdx
    computeWriteCFinishEvent.mtilem := mma.mtilem
    computeWriteCFinishEvent.mtilen := mma.mtilen
    computeWriteCFinishEvent.mtilek := computeKBytes(mma)
    computeWriteCFinishEvent.isMma := true.B
    computeWriteCFinishEvent.isFp := mma.isfp
    computeWriteCFinishEvent.slotId := owner
    computeWriteCFinishEvent.seqId := slotPayload.seqId
    computeWriteCFinishEventEn := true.B
  }

  when(cdcDone) {
    val owner = fuCompute.ownerSlot
    // CDC can legally arrive in the same cycle as ADC/BDC.
    assert(slots(owner).readADone || adcDone, "TaskController: CDC done before ADC done")
    assert(slots(owner).readBDone || bdcDone, "TaskController: CDC done before BDC done")
  }

  when(retireFire) {
    slots(winHead).valid := false.B
  }

  val enqueueComplete = WireDefault(0.U(WinDepth.W))
  val enqueueReadA = WireDefault(0.U(WinDepth.W))
  val enqueueReadB = WireDefault(0.U(WinDepth.W))
  when(enqueueFire) {
    val newSlot = slots(enqueueSlotIdx)
    val newPayload = WireInit(0.U.asTypeOf(new IssueWindowPayload))
    newSlot.valid := true.B
    newSlot.issued := false.B
    newSlot.completed := false.B
    newSlot.readADone := false.B
    newSlot.readBDone := false.B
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
    when(deqIsMma) {
      val kNibbles = computeKNibbles(deqMma)
      val groupShift = log2Ceil(2 * ReduceWidthByte)
      val tail = kNibbles(groupShift - 1, 0)
      require(groupShift <= newPayload.tailBytesOrNibbles.getWidth)
      newPayload.beatsOrGroups := (kNibbles >> groupShift) +& tail.orR
      newPayload.tailBytesOrNibbles := tail
    }.elsewhen(deqIsLoad && deqLsu.isacc) {
      val inner = Mux(deqLsu.transpose, deqLsu.row, deqLsu.column)
      newPayload.beatsOrGroups := loadBeatCount(inner, deqLsu.widths)
      newPayload.tailBytesOrNibbles := loadByteCount(inner, deqLsu.widths)(log2Ceil(outsideDataWidthByte) - 1, 0)
    }.elsewhen(deqIsLoad) {
      newPayload.beatsOrGroups := trFullBeats +& trTailNibbles.orR
      newPayload.trOddTail := trTailNibbles(0)
      newPayload.tailBytesOrNibbles := (trTailNibbles >> 1) +& trTailNibbles(0)
    }
    newPayload.seqId := seqIdAlloc
    seqIdAlloc := seqIdAlloc + 1.U
    switch(deqOpKind) {
      is(TaskCtrlOpKind.LoadA, TaskCtrlOpKind.LoadB, TaskCtrlOpKind.LoadC,
         TaskCtrlOpKind.ScaleLoad, TaskCtrlOpKind.ZeroAcc, TaskCtrlOpKind.ZeroTr) {
        newPayload.fifoIdx := loadFifoIdxAlloc
        loadFifoIdxAlloc := loadFifoIdxAlloc + 1.U
      }
      is(TaskCtrlOpKind.Compute) {
        newPayload.fifoIdx := computeIssueIdx
        computeIssueIdx := computeIssueIdx + 1.U
      }
      is(TaskCtrlOpKind.Store) {
        newPayload.fifoIdx := storeIssueIdx
        storeIssueIdx := storeIssueIdx + 1.U
      }
    }

    val touched = access.readA | access.readB | access.storeSrc | access.dst
    val deqIsStore = deqOpKind === TaskCtrlOpKind.Store
    val depCompleteBits = Wire(Vec(WinDepth, Bool()))
    val depReadABits = Wire(Vec(WinDepth, Bool()))
    val depReadBBits = Wire(Vec(WinDepth, Bool()))

    for (j <- 0 until WinDepth) {
      // In-order admission makes every live slot except the retiring head older.
      val older = slots(j)
      val live = older.valid && !(retireFire && winHead === j.U)
      val payload = slotPayloads(j)
      val previous = payload.access

      // Loads may overlap each other. Order every memory pair involving a store.
      val olderStore = older.opKind === TaskCtrlOpKind.Store
      val ordered = (olderStore && (deqIsLoad || deqIsRelease)) || (deqIsStore && payload.ctrl.isMls())
      val waitWrite = (previous.dst & touched).orR
      val waitStore = (previous.storeSrc & access.dst).orR
      depCompleteBits(j) := live && (ordered || waitWrite || waitStore)
      depReadABits(j) := live && (previous.readA & access.dst).orR
      depReadBBits(j) := live && (previous.readB & access.dst).orR
    }

    enqueueComplete := depCompleteBits.asUInt
    enqueueReadA := depReadABits.asUInt
    enqueueReadB := depReadBBits.asUInt
    slotPayloads(enqueueSlotIdx) := newPayload
  }

  // Share one write enable across the three masks of each slot.
  // Enqueue takes priority when a full window reuses the retiring head.
  val retireOH = slotOH(winHead)
  for (i <- 0 until WinDepth) {
    val slot = slots(i)
    val insert = enqueueFire && enqueueSlotIdx === i.U
    val deps = slot.waitCompleteMask | slot.waitReadAMask | slot.waitReadBMask
    val hit = (deps & retireOH).orR
    val maskWrite = insert || (retireFire && slot.valid && hit)
    when(maskWrite) {
      slot.waitCompleteMask := Mux(insert, enqueueComplete, slot.waitCompleteMask & ~retireOH)
      slot.waitReadAMask := Mux(insert, enqueueReadA, slot.waitReadAMask & ~retireOH)
      slot.waitReadBMask := Mux(insert, enqueueReadB, slot.waitReadBMask & ~retireOH)
    }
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
      is(TaskCtrlOpKind.LoadC) {
        fuAccLoader0.busy := true.B
        fuAccLoader0.ownerSlot := issueSlotIdx
      }
      is(TaskCtrlOpKind.ZeroAcc) {
        fuAccLoader0.busy := true.B
        fuAccLoader0.ownerSlot := issueSlotIdx
      }
      is(TaskCtrlOpKind.Compute) {
        mmaPortA := issuePayload.access.readA
        mmaPortB := issuePayload.access.readB
        fuCompute.busy := true.B
        fuCompute.ownerSlot := issueSlotIdx
      }
      is(TaskCtrlOpKind.Store) {
        when(issueLsu.isacc) {
          fuAccStorer0.busy := true.B
          fuAccStorer0.ownerSlot := issueSlotIdx
        }.otherwise {
          storePort := issuePayload.access.storeSrc(TrMatrixRegCount - 1, 0)
          fuTrStorer0.busy := true.B
          fuTrStorer0.ownerSlot := issueSlotIdx
        }
      }
      is(TaskCtrlOpKind.Release) {
        slots(issueSlotIdx).completed := true.B
      }
      is(TaskCtrlOpKind.NopLike) {
        slots(issueSlotIdx).completed := true.B
      }
    }
  }

  // Pointer and count updates (retire + enqueue)
  when(retireFire && !enqueueFire) {
    winHead := (winHead + 1.U)(SlotIdxWidth - 1, 0)
    winCount := winCount - 1.U
  }.elsewhen(!retireFire && enqueueFire) {
    winTail := (winTail + 1.U)(SlotIdxWidth - 1, 0)
    winCount := winCount + 1.U
  }.elsewhen(retireFire && enqueueFire) {
    val nextHead = (winHead + 1.U)(SlotIdxWidth - 1, 0)
    when(windowFull) {
      // retire slot is immediately reused by enqueue; head/tail advance together by one.
      winHead := nextHead
      winTail := nextHead
      winCount := winCount
    }.otherwise {
      winHead := nextHead
      winTail := (winTail + 1.U)(SlotIdxWidth - 1, 0)
      winCount := winCount
    }
  }

  // ===================== Finish events (load/store) =====================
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

  when(storeDone) {
    val owner = Mux(trStorer0Done, fuTrStorer0.ownerSlot, fuAccStorer0.ownerSlot)
    val slotPayload = slotPayloads(owner)
    val lsu = decodeLsu(slotPayload.ctrl)

    storeFinishEvent.eventType := 1.U
    storeFinishEvent.regId := lsu.ms(1, 0)
    storeFinishEvent.fifoIdx := slotPayload.fifoIdx
    storeFinishEvent.row := lsu.row
    storeFinishEvent.column := lsu.column
    storeFinishEvent.transpose := lsu.transpose
    storeFinishEvent.isAcc := lsu.isacc
    storeFinishEvent.slotId := owner
    storeFinishEvent.seqId := slotPayload.seqId
    storeFinishEventEn := true.B
  }

  // ===================== Release DiffTest alignment =====================
  if (EnableDifftest) {
    val releaseFinish = CuteDifftest(new DiffAmuFinishEvent, delay = 3, dontCare = true)
    val releaseIssueOwnerSlot = issueSlotIdx

    releaseFinish.coreid := Mux(releaseDone, issueCtrl.coreid.get, 0.U)
    releaseFinish.index := 1.U
    releaseFinish.valid := releaseDone
    releaseFinish.pc := Mux(releaseDone, issueCtrl.pc.get, 0.U)

    when(releaseDone) {
      dontTouch(releaseIssueOwnerSlot)
    }
  }

  // ===================== ChiselDB log commit =====================
  loadEventTable.log(loadAllocateEvent, loadAllocateEventEn, "LoadAllocate", clock, reset)
  loadEventTable.log(loadIssueEvent, loadIssueEventEn, "LoadIssue", clock, reset)
  loadEventTable.log(loadAFinishEvent, loadAFinishEventEn, "LoadFinish", clock, reset)
  loadEventTable.log(loadBFinishEvent, loadBFinishEventEn, "LoadFinish", clock, reset)
  loadEventTable.log(loadCFinishEvent, loadCFinishEventEn, "LoadFinish", clock, reset)

  computeEventTable.log(computeIssueEvent, computeIssueEventEn, "ComputeIssue", clock, reset)
  computeEventTable.log(computeReadAFinishEvent, computeReadAFinishEventEn, "ComputeReadAFinish", clock, reset)
  computeEventTable.log(computeReadBFinishEvent, computeReadBFinishEventEn, "ComputeReadBFinish", clock, reset)
  computeEventTable.log(computeWriteCFinishEvent, computeWriteCFinishEventEn, "ComputeWriteCFinish", clock, reset)

  storeEventTable.log(storeIssueEvent, storeIssueEventEn, "StoreIssue", clock, reset)
  storeEventTable.log(storeFinishEvent, storeFinishEventEn, "StoreFinish", clock, reset)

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

  val mmaDoneType = decodeMmaComputeType(decodeMma(slotPayloads(fuCompute.ownerSlot).ctrl))
  io.perfProbe.ownedWork := ownedWork
  io.perfProbe.retire := retireFire
  io.perfProbe.trLoader0Done := loadAFinishEventEn
  io.perfProbe.trLoader1Done := loadBFinishEventEn
  io.perfProbe.accLoader0Done := loadCFinishEventEn
  io.perfProbe.storeDone := storeFinishEventEn
  io.perfProbe.compDone := computeWriteCFinishEventEn
  io.perfProbe.releaseDone := releaseDone
  io.perfProbe.mmaNonfpDone := computeWriteCFinishEventEn && !decodeMma(slotPayloads(fuCompute.ownerSlot).ctrl).isfp
  io.perfProbe.mmaFp16Done := computeWriteCFinishEventEn && (mmaDoneType === MteComputeType.F16F16F32)
  io.perfProbe.mmaBf16Done := computeWriteCFinishEventEn && (mmaDoneType === MteComputeType.BF16BF16F32)
  io.perfProbe.mmaTf32Done := computeWriteCFinishEventEn && (mmaDoneType === MteComputeType.TF32TF32F32)
  // Retain observer ABI: trLoader0/trLoader1 are physical TL0/TL1 activity, independent of opcode.
  io.perfProbe.trLoader0Active := fuTrLoader0.busy
  io.perfProbe.trLoader1Active := fuTrLoader1.busy
  io.perfProbe.accLoader0Active := fuAccLoader0.busy
  io.perfProbe.mteActive := fuCompute.busy
  io.perfProbe.accStorer0Active := fuAccStorer0.busy
}
