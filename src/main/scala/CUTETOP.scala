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

// The controller connections are adapted from Jinpeng Ye's OpenCUTE
// top level. Bin Yuan contributed the 40-bit timestamp counter.
// https://github.com/OpenCUTE/CUTE/blob/d6569cedde99f5cb4ae954504812c88cc2268673/src/main/scala/CUTETOP.scala


package cute

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import freechips.rocketchip.diplomacy.{LazyModule, LazyModuleImp}
import xscache.coupledL2.prefetch.MatrixPrefetchControl
// import boom.exu.ygjk._
// import scala.collection.parallel.Task

class CUTETopIO()(implicit p: Parameters) extends CuteBundle{
    val mmu2llc = Flipped(new MMU2TLIO)
    val ctrl2top = Flipped(new YGJKControl)
    val perf = Output(new CutePerfToCoreIO)
    val matrixPrefetch = Option.when(EnableMatrixPrefetch)(Output(new MatrixPrefetchControl))
}

/** Route ADC/BDC reads to the selected TR matrix register. */
class TrMatrixRegReadPortRouter(implicit p: Parameters) extends CuteModule {
    val io = IO(new Bundle {
        val clients = Vec(2, new TrDataControlMatrixRegIO)
        val regIds = Input(Vec(2, UInt(TrMatrixRegIdWidth.W)))
        val registers = Flipped(Vec(TrMatrixRegCount, new TrDataControlMatrixRegIO))
    })

    val selected = io.clients.zip(io.regIds).map { case (client, id) =>
        VecInit((0 until TrMatrixRegCount).map(r => client.BankAddr.valid && id === r.U))
    }
    for (regIdx <- 0 until TrMatrixRegCount) {
        val registerPort = io.registers(regIdx)
        val readers = selected.map(_(regIdx))
        // At (0, 0) both clients own the same synchronous return.
        when (readers.head && readers.last) {
            assert(io.clients.head.BankAddr.bits === io.clients.last.BankAddr.bits,
                "A shared TR read must address the same entry")
        }
        registerPort.BankAddr.valid := readers.reduce(_ || _)
        registerPort.BankAddr.bits := Mux(readers.head, io.clients.head.BankAddr.bits, io.clients.last.BankAddr.bits)
    }
    for ((client, requests) <- io.clients.zip(selected)) {
        val accepted = VecInit(requests.zip(io.registers).map { case (request, port) =>
            request && port.BankAddr.ready
        })
        client.BankAddr.ready := accepted.asUInt.orR
        val owners = RegNext(accepted, 0.U.asTypeOf(accepted))
        client.Data.valid := owners.asUInt.orR
        client.Data.bits := Mux1H(owners, io.registers.map(_.Data.bits))
        for ((owner, port) <- owners.zip(io.registers)) {
            when (owner) {
                assert(port.Data.valid, "TR MatrixReg read response must return after one cycle")
            }
        }
    }
}

class AccMemoryWrapper(contextName: String = "accMemory")(implicit p: Parameters) extends CuteModule {
    private val nameContext = VerilogNameHelper.sanitize(contextName)
    override def desiredName: String = s"${nameContext}Wrapper_${if (AccLoader0UseLegacyLoader) "Legacy" else "Multi"}"

    val io = IO(new Bundle {
        val ToMatrixRegIO = Flipped(new AccMemoryMatrixRegIO)
        val ConfigInfo = Flipped(new AccMemoryTaskConfigIO)
        val LoadLocalMMUIO = Flipped(new LocalMMUIO)
        val StoreLocalMMUIO = Flipped(new LocalMMUIO)
        val DebugInfo = Input(new DebugInfoIO)
        val LoadMatrixRegId = Output(UInt(AccMatrixRegIdWidth.W))
        val StoreMatrixRegId = Output(UInt(AccMatrixRegIdWidth.W))
        val perfProbe = Output(new AccLoadPerfProbe)
    })

    if (!AccLoader0UseLegacyLoader) {
        val inner = Module(new MultiChannelAccMemory).suggestName(s"${nameContext}_multi_memory")
        inner.io.ToMatrixRegIO <> io.ToMatrixRegIO
        inner.io.ConfigInfo <> io.ConfigInfo
        inner.io.LoadLocalMMUIO <> io.LoadLocalMMUIO
        inner.io.StoreLocalMMUIO <> io.StoreLocalMMUIO
        inner.io.DebugInfo <> io.DebugInfo
        io.LoadMatrixRegId := inner.io.LoadMatrixRegId
        io.StoreMatrixRegId := inner.io.StoreMatrixRegId
        io.perfProbe := inner.io.perfProbe
    } else {
        val inner = Module(new AccMemoryLegacy).suggestName(s"${nameContext}_legacy_memory")
        inner.io.ToMatrixRegIO <> io.ToMatrixRegIO
        inner.io.ConfigInfo <> io.ConfigInfo
        inner.io.LoadLocalMMUIO <> io.LoadLocalMMUIO
        inner.io.StoreLocalMMUIO <> io.StoreLocalMMUIO
        inner.io.DebugInfo <> io.DebugInfo
        io.LoadMatrixRegId := inner.io.LoadMatrixRegId
        io.StoreMatrixRegId := inner.io.StoreMatrixRegId
        io.perfProbe := 0.U.asTypeOf(new AccLoadPerfProbe)
    }
}

private[cute] object TrLoaderBackend {
    def apply(unit: Int, legacy: Boolean)(implicit p: Parameters): TrLineLoader =
        if (legacy) new TrLoaderLegacy(unit) else new MultiChannelTrLoader(unit)
}

class TrStorer0Wrapper(contextName: String = "trStorer0")(implicit p: Parameters) extends CuteModule {
    private val nameContext = VerilogNameHelper.sanitize(contextName)
    override def desiredName: String = s"${nameContext}Wrapper_${if (TrStorer0UseLegacyLoader) "Legacy" else "Multi"}"

    val io = IO(new TrStoreIO(TrStorer0RequestChannelCount))
    if (TrStorer0UseLegacyLoader) {
        val inner = Module(new TrStorerLegacy).suggestName(s"${nameContext}_legacy_storer")
        io <> inner.io
    } else {
        val inner = Module(new MultiChannelTrStorer(TrStorer0RequestChannelCount, nameContext))
            .suggestName(s"${nameContext}_multi_storer")
        io <> inner.io
    }
}

// Keep the existing Module entry point used by XSAI and standalone harnesses.
class CUTEV2Top()(implicit p: Parameters) extends CuteModule {
    private val outer = LazyModule(new LazyCUTEV2Top)
    val inner = Module(outer.module)
    val io = IO(new CUTETopIO)
    io <> inner.io
}

class LazyCUTEV2Top(implicit p: Parameters) extends LazyModule {
    val probeParams = MatrixRegWriteProbes.Params()
    // Probe positions retain their ABI: aLoad/bLoad denote physical TL0/TL1.
    val trLoader0Parameters = probeParams.parameters(probeParams.aLoad)
    val trLoader1Parameters = probeParams.parameters(probeParams.bLoad)
    val cdcParameters = probeParams.parameters(probeParams.mma)
    val accMemoryParameters = probeParams.parameters(probeParams.cLoad)

    lazy val module = new CUTEV2TopImp(this)
}

class CUTEV2TopImp(outer: LazyCUTEV2Top) extends LazyModuleImp(outer) with CUTEImplParameters{
    private def summarizeLoaderMode(mode: ResponseChannelHelper.LoaderMode): String = {
        if (mode.isLegacy) "legacy(1resp)"
        else s"bridge(${mode.responseChannelCount}resp)"
    }

    private def loaderBridgeConfigSummary: String = {
        val config = parsedLoaderBridgeChannelConfig
        Seq(
            s"trLoader0=${summarizeLoaderMode(config.trLoader0)}",
            s"trLoader1=${summarizeLoaderMode(config.trLoader1)}",
            s"AL0=${summarizeLoaderMode(config.accLoader0)}",
            s"AS0=${summarizeLoaderMode(config.accStorer0)}",
            s"TS0=${TrStorer0RequestChannelCount}req/${if (TrStorer0UseLegacyLoader) "1" else "all-lane"}ack",
            s"omegaInputQueue=$EnableOmegaInputQueue"
        ).mkString(s"${config.render} [", ", ", "]")
    }

    println(
        s"[CUTE][elab][CUTEV2Top] LoaderBridgeChannelConfig $loaderBridgeConfigSummary"
    )

    val io = IO(new CUTETopIO)

    val time_stamp = RegInit(0.U(40.W))
    time_stamp := time_stamp + 1.U

    private def loaderBridgeContext(loaderName: String, bankCount: Int, reqCount: Int, respCount: Int): String = {
        VerilogNameHelper.sanitize(s"${loaderName}_${bankCount}bank_${reqCount}req_${respCount}resp")
    }

    private def multiOrLegacyBridgeContext(
        loaderName: String,
        useLegacy: Boolean,
        bankCount: Int,
        reqCount: Int,
        respCount: Int
    ): String = {
        val baseContext = loaderBridgeContext(loaderName, bankCount, reqCount, respCount)
        if (useLegacy) VerilogNameHelper.sanitize(s"${baseContext}_legacy")
        else baseContext
    }

    def connectLoaderRequests(
        loader: LocalMMUIO,
        mmu: LocalMMUIO,
        channelCount: Int
    ): Unit = {
        for (i <- 0 until channelCount) {
            mmu.Request(i) <> loader.Request(i)
        }
        loader.ConherentRequsetSourceID := mmu.ConherentRequsetSourceID
        loader.nonConherentRequsetSourceID := mmu.nonConherentRequsetSourceID
    }

    def connectRequestChannels(
        loaderReq: Vec[DecoupledIO[MMURequestIO]],
        loaderCoherentId: Valid[UInt],
        loaderNonCoherentId: Valid[UInt],
        mmuReq: Vec[DecoupledIO[MMURequestIO]],
        mmuCoherentId: Valid[UInt],
        mmuNonCoherentId: Valid[UInt],
        channelCount: Int
    ): Unit = {
        for (i <- 0 until channelCount) {
            mmuReq(i) <> loaderReq(i)
        }
        loaderCoherentId := mmuCoherentId
        loaderNonCoherentId := mmuNonCoherentId
    }

    def connectRequestChannelsWithGroupedArbiter(
        loaderReq: Vec[DecoupledIO[MMURequestIO]],
        loaderCoherentId: Valid[UInt],
        loaderNonCoherentId: Valid[UInt],
        mmuReq: Vec[DecoupledIO[MMURequestIO]],
        mmuCoherentId: Valid[UInt],
        mmuNonCoherentId: Valid[UInt],
        channelCount: Int,
        reqChannelCount: Int,
        contextName: String
    ): Unit = {
        require(reqChannelCount >= 1 && reqChannelCount <= channelCount, s"reqChannelCount ($reqChannelCount) must be within [1, $channelCount]")

        val nameContext = VerilogNameHelper.sanitize(contextName)
        loaderCoherentId := mmuCoherentId
        loaderNonCoherentId := mmuNonCoherentId

        if (reqChannelCount == channelCount) {
            for (i <- 0 until channelCount) {
                mmuReq(i) <> loaderReq(i)
            }
        } else {
            require(channelCount % reqChannelCount == 0, s"channelCount ($channelCount) must be divisible by reqChannelCount ($reqChannelCount)")

            for (group <- 0 until reqChannelCount) {
                val banks = ResponseChannelHelper.banksInGroup(group, reqChannelCount, channelCount)
                val arb = Module(new Arbiter(new MMURequestIO, banks.size))
                    .suggestName(s"${nameContext}_req_group${group}_arb")

                for ((bank, idx) <- banks.zipWithIndex) {
                    arb.io.in(idx) <> loaderReq(bank)
                }

                mmuReq(group).valid := arb.io.out.valid
                mmuReq(group).bits := arb.io.out.bits
                arb.io.out.ready := mmuReq(group).ready
            }

            for (group <- reqChannelCount until channelCount) {
                mmuReq(group).valid := false.B
                mmuReq(group).bits := DontCare
            }
        }
    }

    def connectLoaderRequestsWithGroupedArbiter(
        loader: LocalMMUIO,
        mmu: LocalMMUIO,
        channelCount: Int,
        reqChannelCount: Int,
        contextName: String
    ): Unit = {
        connectRequestChannelsWithGroupedArbiter(
            loader.Request,
            loader.ConherentRequsetSourceID,
            loader.nonConherentRequsetSourceID,
            mmu.Request,
            mmu.ConherentRequsetSourceID,
            mmu.nonConherentRequsetSourceID,
            channelCount,
            reqChannelCount,
            contextName
        )
    }

    def connectWithResponseBridge(
        loader: LocalMMUIO,
        mmu: LocalMMUIO,
        channelCount: Int,
        respChannelCount: Int,
        reqChannelCount: Int,
        bankIdWidth: Int,
        bankIdOffset: Int,
        queueDepth: Int,
        hasDataPayload: Boolean,
        contextName: String,
        identityFriendlyInput: Boolean = false,
        serviceTraceActive: Bool = false.B,
        releaseDebug: Bool = false.B
    ): Unit = {
        val nameContext = VerilogNameHelper.sanitize(contextName)
        connectLoaderRequestsWithGroupedArbiter(loader, mmu, channelCount, reqChannelCount, nameContext)

        val bridge = Module(new ResponseChannelBridge(
            inputChannelCount = channelCount,
            respChannelCount = respChannelCount,
            bankCount = channelCount,
            queueDepth = queueDepth,
            dataWidth = outsideDataWidth,
            sourceIdWidth = 64,
            bankIdWidth = bankIdWidth,
            bankIdOffset = bankIdOffset,
            hasDataPayload = hasDataPayload,
            debugEnable = YJPDebugEnable,
            contextName = nameContext,
            identityFriendlyInput = identityFriendlyInput
        )).suggestName(s"${nameContext}_response_bridge")
        bridge.io.timeStamp := time_stamp
        bridge.io.serviceTraceActive := false.B
        bridge.io.releaseDebug := false.B

        for (i <- 0 until channelCount) {
            bridge.io.in(i).valid := mmu.Response(i).valid
            bridge.io.in(i).bits := mmu.Response(i).bits
            mmu.Response(i).ready := bridge.io.in(i).ready

            loader.Response(i).valid := bridge.io.out(i).valid
            loader.Response(i).bits := bridge.io.out(i).bits
            bridge.io.out(i).ready := loader.Response(i).ready
        }
    }

    def connectWithResponseArbiter(
        loader: LocalMMUIO,
        mmu: LocalMMUIO,
        channelCount: Int,
        contextName: String
    ): Unit = {
        connectLoaderRequests(loader, mmu, channelCount)

        // The legacy arbiter grants the lowest valid lane. Use the same
        // one-hot grant for the coordinates and data, avoiding a wide mux chain.
        val inputs = mmu.Response.take(channelCount)
        val valid = VecInit(inputs.map(_.valid)).asUInt
        val grant = PriorityEncoderOH(valid).suggestName(VerilogNameHelper.sanitize(contextName) + "_response_grant")
        val out = loader.Response(0)
        out.valid := valid.orR
        out.bits := Mux1H(grant.asBools, inputs.map(_.bits))
        for ((in, i) <- inputs.zipWithIndex) {
            in.ready := out.ready && (if (i == 0) true.B else !valid(i - 1, 0).orR)
        }
        for (i <- 1 until channelCount) {
            loader.Response(i).valid := false.B
            loader.Response(i).bits := DontCare
        }
    }
    
    // The parameterized bridge uses the same request and response width.  In
    // particular, CS1 must arbitrate all C-store banks onto request channel 0;
    // otherwise the nominal A1B1CL1CS1 baseline still issues C stores through
    // all eight CUTE-to-L2 channels.
    val cStoreRequestChannelCount =
        if (AccStorer0UseLegacyLoader) AccMatrixRegNBanks else AccStorer0BridgeResponseChannelCount
    val aRequestChannelCount =
        if (TrLoader0UseLegacyLoader) TrMatrixRegNBanks else TrLoader0ResponseChannelCount
    val bRequestChannelCount =
        if (TrLoader1UseLegacyLoader) TrMatrixRegNBanks else TrLoader1ResponseChannelCount
    val cLoadRequestChannelCount =
        if (AccLoader0UseLegacyLoader) AccMatrixRegNBanks else AccLoader0BridgeResponseChannelCount

    val trLoader0BridgeContext = multiOrLegacyBridgeContext(
        "trLoader0",
        TrLoader0UseLegacyLoader,
        TrMatrixRegNBanks,
        aRequestChannelCount,
        TrLoader0ResponseChannelCount
    )
    val trLoader1BridgeContext = multiOrLegacyBridgeContext(
        "trLoader1",
        TrLoader1UseLegacyLoader,
        TrMatrixRegNBanks,
        bRequestChannelCount,
        TrLoader1ResponseChannelCount
    )
    val accLoader0BridgeContext = multiOrLegacyBridgeContext(
        "CLoad",
        AccLoader0UseLegacyLoader,
        AccMatrixRegNBanks,
        cLoadRequestChannelCount,
        AccLoader0BridgeResponseChannelCount
    )
    val accStorer0BridgeContext = multiOrLegacyBridgeContext(
        "CStore",
        AccLoader0UseLegacyLoader,
        AccMatrixRegNBanks,
        cStoreRequestChannelCount,
        AccStorer0BridgeResponseChannelCount
    )
    val accMemoryContext = VerilogNameHelper.sanitize(s"AccMemory_${accLoader0BridgeContext}_${accStorer0BridgeContext}")

    val TrMatrixRegs = Seq.tabulate(TrMatrixRegCount)(i => Module(new TrXorArray).suggestName(s"trReg_$i")).toVector
    val ADC = Module(new ADataController)
    val trLoader0 = Module(TrLoaderBackend(0, TrLoader0UseLegacyLoader)(outer.trLoader0Parameters)).suggestName(s"${trLoader0BridgeContext}_wrapper")
    val BDC = Module(new BDataController)
    val trLoader1 = Module(TrLoaderBackend(1, TrLoader1UseLegacyLoader)(outer.trLoader1Parameters)).suggestName(s"${trLoader1BridgeContext}_wrapper")
    val trStorer0 = Module(new TrStorer0Wrapper("trStorer0")).suggestName("trStorer0_wrapper")

    val AccMatrixRegs = Seq.tabulate(AccMatrixRegCount)(i => Module(new AccMatrixReg(i))).toVector

    private val scaleLoaders = if (cuteMatrixExtension.enableScalingFactor)
        Seq.tabulate(2)(i => Module(new ScaleLoaderLegacy(i)).suggestName(s"scaleLoader$i")) else Seq.empty
    val CDC = Module(new CDataController()(outer.cdcParameters))
    val accMemory = Module(new AccMemoryWrapper(accMemoryContext)(outer.accMemoryParameters)).suggestName(s"${accMemoryContext}_wrapper")

    val TaskCtrl: BaseTaskController = Module(new TaskController)
    io.matrixPrefetch.zip(TaskCtrl.io.matrixPrefetch).foreach { case (to, from) => to := from }
    
    val MTE = Module(new MatrixTE)

    val MMU = Module(new LocalMMU)

    //debug reg
    val DebugTimeStampe = RegInit(0.U(32.W))
    DebugTimeStampe := DebugTimeStampe + 1.U

    TaskCtrl.io.DebugTimeStampe := DebugTimeStampe
    // Default ADC inputs.
    ADC.io.FromMatrixRegIO.Data.valid := false.B
    ADC.io.FromMatrixRegIO.BankAddr.ready := false.B
    ADC.io.ConfigInfo <> TaskCtrl.io.ADC_MicroTask_Config
    ADC.io.DebugInfo.DebugTimeStampe := DebugTimeStampe


    // Default trLoader0 inputs.
    trLoader0.io.ConfigInfo <> TaskCtrl.io.trLoader0Config
    if (!TrLoader0UseLegacyLoader) {
        connectWithResponseBridge(
            trLoader0.io.LocalMMUIO,
            MMU.io.trLoader0Memory,
            TrMatrixRegNBanks,
            TrLoader0ResponseChannelCount,
            aRequestChannelCount,
            log2Ceil(TrMatrixRegNBanks),
            log2Ceil(TrMatrixRegBankNEntries),
            ResponseBridgeQueueDepth,
            true,
            trLoader0BridgeContext,
            identityFriendlyInput = TrMatrixRegNBanks == 8 && TrLoader0ResponseChannelCount == 8
        )
    } else {
        connectWithResponseArbiter(trLoader0.io.LocalMMUIO, MMU.io.trLoader0Memory, TrMatrixRegNBanks, trLoader0BridgeContext)
    }


    // Default BDC inputs.
    BDC.io.FromMatrixRegIO.Data.valid := false.B
    BDC.io.FromMatrixRegIO.BankAddr.ready := false.B
    BDC.io.ConfigInfo <> TaskCtrl.io.BDC_MicroTask_Config
    BDC.io.DebugInfo.DebugTimeStampe := DebugTimeStampe


    // Default trLoader1 inputs.
    trLoader1.io.ConfigInfo <> TaskCtrl.io.trLoader1Config
    if (!TrLoader1UseLegacyLoader) {
        connectWithResponseBridge(
            trLoader1.io.LocalMMUIO,
            MMU.io.trLoader1Memory,
            TrMatrixRegNBanks,
            TrLoader1ResponseChannelCount,
            bRequestChannelCount,
            log2Ceil(TrMatrixRegNBanks),
            log2Ceil(TrMatrixRegBankNEntries),
            ResponseBridgeQueueDepth,
            true,
            trLoader1BridgeContext,
            identityFriendlyInput = TrMatrixRegNBanks == 8 && TrLoader1ResponseChannelCount == 8
        )
    } else {
        connectWithResponseArbiter(trLoader1.io.LocalMMUIO, MMU.io.trLoader1Memory, TrMatrixRegNBanks, trLoader1BridgeContext)
    }


    private val scaleLoadPorts = Seq(MMU.io.scaleLoader0Memory, MMU.io.scaleLoader1Memory)
    if (cuteMatrixExtension.enableScalingFactor) {
        for ((loader, i) <- scaleLoaders.zipWithIndex) {
            loader.io.control <> TaskCtrl.io.scaleLoaders.get(i)
            connectWithResponseArbiter(loader.io.memory, scaleLoadPorts(i), TrMatrixRegNBanks, s"SL${i}_legacy_1resp")
        }
    } else {
        for (port <- scaleLoadPorts :+ MMU.io.scaleStorer0Memory) {
            port.Request.foreach { req =>
                req.valid := false.B
                req.bits := 0.U.asTypeOf(req.bits)
            }
            port.Response.foreach(_.ready := false.B)
        }
    }

    // Default CDC inputs.
    CDC.io.FromMatrixRegIO.ReadResponseData := 0.U.asTypeOf(CDC.io.FromMatrixRegIO.ReadResponseData)
    CDC.io.FromMatrixRegIO.ReadWriteResponse := 0.U.asTypeOf(CDC.io.FromMatrixRegIO.ReadWriteResponse)
    CDC.io.ConfigInfo <> TaskCtrl.io.CDC_MicroTask_Config
    CDC.io.DebugInfo.DebugTimeStampe := DebugTimeStampe

    private val scaleStorer = Option.when(cuteMatrixExtension.enableScalingFactor)(Module(new ScaleStorerLegacy))
    private val storePort = TaskCtrl.io.trStorer0
    if (scaleStorer.isEmpty) {
        trStorer0.io.command <> storePort.command
        trStorer0.io.done <> storePort.done
    } else {
        val ss = scaleStorer.get
        val control = ss.io.control
        val cmd = storePort.command.bits
        val scale = cmd.widths === Bundles.MSew.scale
        trStorer0.io.command.bits := cmd
        trStorer0.io.command.valid := storePort.command.valid && !scale
        control.command.valid := storePort.command.valid && scale
        control.command.bits.regId := cmd.regId
        control.command.bits.base := cmd.base
        control.command.bits.stride := cmd.stride
        control.command.bits.rows := cmd.rows
        control.command.bits.groups := cmd.columns
        control.command.bits.transpose := cmd.transpose
        control.command.bits.zero := false.B
        control.command.bits.pc.zip(cmd.pc).foreach { case (to, from) => to := from }
        control.command.bits.coreid.zip(cmd.coreid).foreach { case (to, from) => to := from }
        storePort.command.ready := Mux(scale, control.command.ready, trStorer0.io.command.ready)
        trStorer0.io.done.ready := storePort.done.ready
        control.done.ready := storePort.done.ready
        storePort.done.valid := trStorer0.io.done.valid || control.done.valid
        storePort.done.bits := true.B
        assert(!(trStorer0.io.done.valid && control.done.valid))
        connectWithResponseArbiter(ss.io.memory, MMU.io.scaleStorer0Memory, TrMatrixRegNBanks, "SS0_legacy_1resp")
    }
    connectLoaderRequests(trStorer0.io.memory, MMU.io.trStorer0Memory, TrMatrixRegNBanks)
    if (TrStorer0UseLegacyLoader) {
        // All physical lanes remain reachable; the legacy interface delivers one ACK.
        val ack = Module(new Arbiter(new MMUResponseIO, TrMatrixRegNBanks))
        for (lane <- 0 until TrMatrixRegNBanks) {
            ack.io.in(lane) <> MMU.io.trStorer0Memory.Response(lane)
        }
        trStorer0.io.memory.Response(0) <> ack.io.out
        for (lane <- 1 until TrMatrixRegNBanks) {
            trStorer0.io.memory.Response(lane).valid := false.B
            trStorer0.io.memory.Response(lane).bits := 0.U.asTypeOf(new MMUResponseIO)
        }
    } else {
        trStorer0.io.memory.Response <> MMU.io.trStorer0Memory.Response
    }

    // Default accMemory inputs.
    accMemory.io.ConfigInfo <> TaskCtrl.io.accMemoryConfig
    accMemory.io.DebugInfo.DebugTimeStampe := DebugTimeStampe
    if (!AccLoader0UseLegacyLoader) {
        connectWithResponseBridge(
            accMemory.io.LoadLocalMMUIO,
            MMU.io.accLoader0Memory,
            AccMatrixRegNBanks,
            AccLoader0BridgeResponseChannelCount,
            cLoadRequestChannelCount,
            log2Ceil(AccMatrixRegNBanks),
            log2Ceil(AccMatrixRegBankNEntries),
            ResponseBridgeQueueDepth,
            true,
            accLoader0BridgeContext
        )
        if (AccStorer0DirectAckCountMode) {
            connectRequestChannelsWithGroupedArbiter(
                accMemory.io.StoreLocalMMUIO.Request,
                accMemory.io.StoreLocalMMUIO.ConherentRequsetSourceID,
                accMemory.io.StoreLocalMMUIO.nonConherentRequsetSourceID,
                MMU.io.accStorer0Memory.Request,
                MMU.io.accStorer0Memory.ConherentRequsetSourceID,
                MMU.io.accStorer0Memory.nonConherentRequsetSourceID,
                AccMatrixRegNBanks,
                cStoreRequestChannelCount,
                accStorer0BridgeContext
            )
            for (i <- 0 until AccMatrixRegNBanks) {
                accMemory.io.StoreLocalMMUIO.Response(i).valid := MMU.io.accStorer0Memory.Response(i).valid
                accMemory.io.StoreLocalMMUIO.Response(i).bits := MMU.io.accStorer0Memory.Response(i).bits
                MMU.io.accStorer0Memory.Response(i).ready := accMemory.io.StoreLocalMMUIO.Response(i).ready
            }
        } else {
            connectWithResponseBridge(
                accMemory.io.StoreLocalMMUIO,
                MMU.io.accStorer0Memory,
                AccMatrixRegNBanks,
                AccStorer0BridgeResponseChannelCount,
                cStoreRequestChannelCount,
                log2Ceil(AccMatrixRegNBanks),
                log2Ceil(AccMatrixRegBankNEntries),
                ResponseBridgeQueueDepth,
                false,
                accStorer0BridgeContext
            )
        }
    } else {
        connectWithResponseArbiter(
            accMemory.io.LoadLocalMMUIO,
            MMU.io.accLoader0Memory,
            AccMatrixRegNBanks,
            accLoader0BridgeContext
        )
        connectWithResponseArbiter(
            accMemory.io.StoreLocalMMUIO,
            MMU.io.accStorer0Memory,
            AccMatrixRegNBanks,
            accStorer0BridgeContext
        )
    }
    accMemory.io.ToMatrixRegIO.LoadReadWriteResponse := 0.U
    accMemory.io.ToMatrixRegIO.StoreReadWriteResponse := 0.U
    accMemory.io.ToMatrixRegIO.ReadRequestToMatrixReg.ReadResponseData := 0.U.asTypeOf(accMemory.io.ToMatrixRegIO.ReadRequestToMatrixReg.ReadResponseData)

    MTE.io.VectorA <> ADC.io.VectorA
    MTE.io.VectorB <> BDC.io.VectorB
    MTE.io.MatrixC <> CDC.io.Matrix_C
    MTE.io.MatrixD <> CDC.io.ResultMatrix_D
    MTE.io.ConfigInfo <> TaskCtrl.io.MTE_MicroTask_Config
    MTE.io.DebugInfo.DebugTimeStampe := DebugTimeStampe
    ADC.io.block := CDC.io.block
    BDC.io.block := CDC.io.block
    ADC.io.ComputeGo := MTE.io.ComputeGo
    BDC.io.ComputeGo := MTE.io.ComputeGo
    CDC.io.ComputeGo := MTE.io.ComputeGo
    
    // Connect to the CPU MMU or IOMMU in a future integration.
    MMU.io.LastLevelCacheTLIO <> io.mmu2llc

    io.ctrl2top <> TaskCtrl.io.ygjkctrl
    val perf = WireInit(0.U.asTypeOf(new CutePerfToCoreIO))
    perf.backendEvents(0) := TaskCtrl.io.perfProbe.ownedWork
    perf.backendEvents(1) := TaskCtrl.io.perfProbe.retire
    perf.backendEvents(2) := TaskCtrl.io.perfProbe.compDone
    perf.backendEvents(3) := TaskCtrl.io.perfProbe.releaseDone
    perf.backendEvents(4) := TaskCtrl.io.perfProbe.mteActive
    perf.backendEvents(5) := TaskCtrl.io.perfProbe.mmaNonfpDone
    perf.backendEvents(6) := TaskCtrl.io.perfProbe.mmaFp16Done
    perf.backendEvents(7) := TaskCtrl.io.perfProbe.mmaBf16Done
    perf.backendEvents(8) := TaskCtrl.io.perfProbe.mmaTf32Done
    perf.memEvents(0) := TaskCtrl.io.perfProbe.trLoader0Done
    perf.memEvents(1) := TaskCtrl.io.perfProbe.trLoader1Done
    perf.memEvents(2) := TaskCtrl.io.perfProbe.accLoader0Done
    perf.memEvents(3) := TaskCtrl.io.perfProbe.storeDone
    perf.memEvents(4) := TaskCtrl.io.perfProbe.trLoader0Active
    perf.memEvents(5) := TaskCtrl.io.perfProbe.trLoader1Active
    perf.memEvents(6) := TaskCtrl.io.perfProbe.accLoader0Active
    perf.memEvents(7) := TaskCtrl.io.perfProbe.accStorer0Active
    perf.memEvents(8) := MMU.io.perfProbe.rdReq
    perf.memEvents(9) := MMU.io.perfProbe.wrReq
    perf.memEvents(10) := MMU.io.perfProbe.rd32BReq
    perf.memEvents(11) := MMU.io.perfProbe.wr32BReq
    perf.localMMU := MMU.io.perfProbe
    perf.trLoader0 := trLoader0.io.perfProbe
    perf.trLoader1 := trLoader1.io.perfProbe
    perf.accLoader0 := accMemory.io.perfProbe
    io.perf := RegNext(perf, 0.U.asTypeOf(new CutePerfToCoreIO))

    // Assign default inputs for each MatrixReg.
    
    // ACC MatrixReg
    for (i <- 0 until AccMatrixRegCount){
        AccMatrixRegs(i).io.MatrixRegIO.FromDataController.ReadWriteRequest := 0.U
        AccMatrixRegs(i).io.MatrixRegIO.FromMemoryLoader.LoadReadWriteRequest := 0.U
        AccMatrixRegs(i).io.MatrixRegIO.FromMemoryLoader.StoreReadWriteRequest := 0.U
    }

    // Each FU has one permutation network, shared across its four possible TRs.
    val trLoaders = Seq(trLoader0, trLoader1)
    val writeRouters = trLoaders.map { loader =>
        val lanes = loader.io.lines.length
        val w = Module(new TrLineWriteRouter(Tensor_MN, Tensor_K, Matrix_MN, ReduceWidthByte, lanes,
            bankedInputs = lanes == 8, beatBytes = outsideDataWidthByte, predecoded = lanes == 1))
        w.io.exchange.zip(loader.io.exchange).foreach { case (dst, src) => dst := src }
        w.io.heads <> loader.io.lines
        w.io.enable := true.B
        w
    }
    for ((register, i) <- TrMatrixRegs.zipWithIndex) {
        // A loader owns its destination for the entire run, including response
        // bubbles. Idle register IDs are stale and must never select a payload.
        val owners = trLoaders.map(l => l.io.writing && l.io.MatrixRegId === i.U)
        assert(PopCount(owners) <= 1.U, "simultaneous TR loads must target different registers")
        for ((dest, bank) <- register.io.write.zipWithIndex) {
            val in = writeRouters.map(_.io.writes(bank))
            dest.valid := owners.zip(in).map { case (owner, port) => owner && port.valid }.reduce(_ || _)
            dest.bits := Mux(owners.head, in.head.bits, in(1).bits)
        }
    }

    val trReadRouter = Module(new TrMatrixRegReadPortRouter)
    val trReaders = Seq(ADC.io.FromMatrixRegIO, BDC.io.FromMatrixRegIO)
    val trReaderIds = Seq(ADC.io.MatrixRegId, BDC.io.MatrixRegId)
    // Predecode K in the init cycle. A zero remainder means a full final group.
    // Sample the mask with the read, before coordinates advance to the next block.
    val compute = TaskCtrl.io.MTE_MicroTask_Config
    val sameTR = RegEnable(ADC.io.MatrixRegId === BDC.io.MatrixRegId, RegNext(compute.MicroTaskValid, false.B))
    ADC.io.sameTR := sameTR
    BDC.io.sameTR := sameTR
    val tail = RegEnable(TaskCtrl.io.tailNibbles, compute.MicroTaskValid)
    val tailMask = RegEnable(VecInit((0 until 2 * ReduceWidthByte).map(i =>
        !tail.orR || i.U < tail)).asUInt, RegNext(compute.MicroTaskValid, false.B))
    val block = CDC.io.block
    val readFire = block.valid && MTE.io.ComputeGo
    val nibbleMask = RegEnable(Mux(block.bits.lastK, tailMask, Fill(2 * ReduceWidthByte, true.B)), readFire)
    val vectorMask = FillInterleaved(4, nibbleMask)
    // Route before ComputeGo resolves, then gate both SRAM issue and return ownership.
    for (c <- trReaders.indices) {
        trReadRouter.io.clients(c) <> trReaders(c)
        for ((dest, data) <- trReaders(c).Data.bits.zip(trReadRouter.io.clients(c).Data.bits)) {
            dest := data & vectorMask
        }
        trReadRouter.io.regIds(c) := trReaderIds(c)
    }
    for (r <- 0 until TrMatrixRegCount) {
        val port = TrMatrixRegs(r).io.compute
        val routed = trReadRouter.io.registers(r)
        port <> routed
        port.BankAddr.valid := routed.BankAddr.valid && MTE.io.ComputeGo
        routed.BankAddr.ready := port.BankAddr.ready && MTE.io.ComputeGo
    }

    if (scaleLoaders.nonEmpty) {
        val regs = Seq.tabulate(TrMatrixRegCount)(i => Module(new ScaleMatrixReg).suggestName(s"scaleReg_$i"))
        val ss = scaleStorer.get
        val storeSelect = UIntToOH(ss.io.regId, TrMatrixRegCount)
        val storeOwner = RegEnable(storeSelect, ss.io.read.valid)
        ss.io.data := Mux1H(storeOwner, regs.map(_.io.storeData))
        val kind = RegEnable(compute.computeType, compute.MicroTaskValid)
        val count = ScaleVecWidth(kind)
        val active = cuteFpeConfig.needsScale(kind)
        val readers = Seq(ADC.io.scaleRead.get, BDC.io.scaleRead.get)
        val readHits = readers.zip(trReaderIds).map { case (rd, id) =>
            VecInit(regs.indices.map(i => active && rd.valid && id === i.U))
        }
        for ((reg, i) <- regs.zipWithIndex) {
            reg.io.store.valid := ss.io.read.valid && storeSelect(i)
            reg.io.store.bits := ss.io.read.bits
            val owners = scaleLoaders.map(l => l.io.writing && l.io.regId === i.U)
            assert(PopCount(owners) <= 1.U, "simultaneous scale loads must target different registers")
            reg.io.write.valid := owners.zip(scaleLoaders).map { case (owner, l) => owner && l.io.write.valid }.reduce(_ || _)
            reg.io.write.bits := Mux(owners.head, scaleLoaders.head.io.write.bits, scaleLoaders.last.io.write.bits)
            val hits = readHits.map(_(i))
            when (hits.head && hits.last) {
                assert(readers.head.bits === readers.last.bits, "A shared scale read must address the same entry")
            }
            val addr = Mux(hits.head, readers.head.bits, readers.last.bits)
            reg.io.read.valid := hits.reduce(_ || _)
            reg.io.read.bits.row := addr.row
            reg.io.read.bits.group := addr.k * count
        }
        // Keep the full group stride. A scale participates iff its first
        // data nibble is active, including a partially populated group.
        val scaleMask = VecInit((0 until ScaleWidth / 8).map { j =>
            val used = Seq(16, 32, 64).filter(step => j * step < 2 * ReduceWidthByte).map { step =>
                count === (2 * ReduceWidthByte / step).U && nibbleMask(j * step)
            }.reduce(_ || _)
            Fill(8, used)
        }).asUInt
        for ((out, i) <- Seq(MTE.io.ScaleA.get, MTE.io.ScaleB.get).zipWithIndex) {
            val hits = readHits(i)
            val response = RegNext(hits, 0.U.asTypeOf(hits))
            val first = RegEnable(readers(i).bits.k * count, hits.asUInt.orR)
            val perRow = cuteMatrixExtension.scaleRowBytes(Tensor_K) / ReduceGroupSize
            val shift = if (perRow == 1) 0.U else first(log2Ceil(perRow)-1, 0) << 3
            val lanes = Mux1H(response, regs.map(_.io.data))
            val bits = VecInit(lanes.map(v => (v >> shift) & scaleMask)).asUInt
            MmaOperand.drive(out, bits, readFire && active, readers(i).valid && active, sameTR)
        }
    }

    val storeReads = Module(new TrLineReadRouter(Tensor_MN, Tensor_K, Matrix_MN, ReduceWidthByte,
        TrStorer0RequestChannelCount, outsideDataWidthByte))
    storeReads.io.request <> trStorer0.io.read
    storeReads.io.response <> trStorer0.io.result
    val storeSelect = UIntToOH(trStorer0.io.regId, TrMatrixRegCount)
    val storeOwner = RegEnable(storeSelect, storeReads.io.request.fire)
    storeReads.io.words := Mux1H(storeOwner, TrMatrixRegs.map(_.io.result))
    // TC orders stores against loads and reserves the TR read port until done.
    storeReads.io.enable := true.B
    for ((register, i) <- TrMatrixRegs.zipWithIndex) {
        register.io.read := storeReads.io.reads
        for ((port, request) <- register.io.read.zip(storeReads.io.reads)) {
            port.valid := storeSelect(i) && request.valid
        }
        when (storeReads.io.request.valid && storeSelect(i)) {
            assert(!register.io.compute.BankAddr.valid, "compute and store cannot own the same TR")
            assert(!register.io.write.map(_.valid).reduce(_ || _), "a store cannot overlap a write to its TR")
        }
    }

    for (regIdx <- 0 until AccMatrixRegCount) {
        val dest = AccMatrixRegs(regIdx).io.MatrixRegIO.FromMemoryLoader
        val loadSel = accMemory.io.LoadMatrixRegId === regIdx.U
        val storeSel = accMemory.io.StoreMatrixRegId === regIdx.U
        val loadWriteReq = accMemory.io.ToMatrixRegIO.LoadReadWriteRequest(MatrixRegTaskType.WriteFromMemoryLoaderIndex)
        val storeReadReq = accMemory.io.ToMatrixRegIO.StoreReadWriteRequest(MatrixRegTaskType.ReadFromMemoryLoaderIndex)

        when(loadSel && storeSel && loadWriteReq && storeReadReq) {
            assert(false.B, cf"[CUTETop] accMemory load/store target the same ACC MatrixReg($regIdx) in one cycle")
        }

        for (bank <- 0 until AccMatrixRegNBanks) {
            for (lane <- 0 until 2) {
                val src = accMemory.io.ToMatrixRegIO.ReadRequestToMatrixReg.BankAddr(bank)(lane)
                dest.ReadRequestToMatrixReg.BankAddr(bank)(lane).valid := storeSel && src.valid
                dest.ReadRequestToMatrixReg.BankAddr(bank)(lane).bits := src.bits
                val destWrite = dest.WriteRequestToMatrixReg.WriteRequest(bank)(lane)
                val srcWrite = accMemory.io.ToMatrixRegIO.WriteRequestToMatrixReg.WriteRequest(bank)(lane)
                destWrite.BankAddr.valid := loadSel && srcWrite.BankAddr.valid
                destWrite.Data.valid := loadSel && srcWrite.Data.valid
                destWrite.ByteMask.valid := loadSel && srcWrite.ByteMask.valid
                destWrite.BankAddr.bits := srcWrite.BankAddr.bits
                destWrite.Data.bits := srcWrite.Data.bits
                destWrite.ByteMask.bits := srcWrite.ByteMask.bits
            }
        }

        val loadReqForThisReg = Mux(loadSel, accMemory.io.ToMatrixRegIO.LoadReadWriteRequest, 0.U)
        val storeReqForThisReg = Mux(storeSel, accMemory.io.ToMatrixRegIO.StoreReadWriteRequest, 0.U)
        dest.LoadReadWriteRequest := loadReqForThisReg
        dest.StoreReadWriteRequest := storeReqForThisReg
    }

    val accLoader0SelVec = VecInit((0 until AccMatrixRegCount).map(i => accMemory.io.LoadMatrixRegId === i.U))
    val accStorer0SelVec = VecInit((0 until AccMatrixRegCount).map(i => accMemory.io.StoreMatrixRegId === i.U))
    // Select the register that received the read address in the previous cycle.
    val storeResponseSelect = RegNext(accStorer0SelVec)
    for (bank <- 0 until AccMatrixRegNBanks; lane <- 0 until 2) {
        val responses = AccMatrixRegs.map(_.io.MatrixRegIO.FromMemoryLoader.ReadRequestToMatrixReg.ReadResponseData(bank)(lane))
        accMemory.io.ToMatrixRegIO.ReadRequestToMatrixReg.ReadResponseData(bank)(lane) := Mux1H(storeResponseSelect, responses)
    }

    val accLoader0RwRespChoices = (0 until AccMatrixRegCount).map(i => accLoader0SelVec(i) -> AccMatrixRegs(i).io.MatrixRegIO.FromMemoryLoader.LoadReadWriteResponse)
    val accStorer0RwRespChoices = (0 until AccMatrixRegCount).map(i => accStorer0SelVec(i) -> AccMatrixRegs(i).io.MatrixRegIO.FromMemoryLoader.StoreReadWriteResponse)
    accMemory.io.ToMatrixRegIO.LoadReadWriteResponse := Mux1H(accLoader0RwRespChoices)
    accMemory.io.ToMatrixRegIO.StoreReadWriteResponse := Mux1H(accStorer0RwRespChoices)

    for (regIdx <- 0 until AccMatrixRegCount) {
        val dest = AccMatrixRegs(regIdx).io.MatrixRegIO.FromDataController
        
        when(CDC.io.MatrixRegId === regIdx.U) {
            for (bank <- 0 until AccMatrixRegNBanks) {
                dest.ReadBankAddr(bank).valid := CDC.io.FromMatrixRegIO.ReadBankAddr(bank).valid
                dest.WriteBankAddr(bank).valid := CDC.io.FromMatrixRegIO.WriteBankAddr(bank).valid
                dest.WriteRequestData(bank).valid := CDC.io.FromMatrixRegIO.WriteRequestData(bank).valid
            }
            dest.ReadWriteRequest := CDC.io.FromMatrixRegIO.ReadWriteRequest
        }.otherwise {
            for (bank <- 0 until AccMatrixRegNBanks) {
                dest.ReadBankAddr(bank).valid := false.B
                dest.WriteBankAddr(bank).valid := false.B
                dest.WriteRequestData(bank).valid := false.B
            }
        }

        for (bank <- 0 until AccMatrixRegNBanks) {
            dest.ReadBankAddr(bank).bits := CDC.io.FromMatrixRegIO.ReadBankAddr(bank).bits
            dest.WriteBankAddr(bank).bits := CDC.io.FromMatrixRegIO.WriteBankAddr(bank).bits
            dest.WriteRequestData(bank).bits := CDC.io.FromMatrixRegIO.WriteRequestData(bank).bits
        }
    }

    val cdcSelVec = VecInit((0 until AccMatrixRegCount).map(i => CDC.io.MatrixRegId === i.U))
    for (bank <- 0 until AccMatrixRegNBanks) {
        val cdcReadRespValidChoices = (0 until AccMatrixRegCount).map(i => cdcSelVec(i) ->
            AccMatrixRegs(i).io.MatrixRegIO.FromDataController.ReadResponseData(bank).valid
        )
        val cdcReadRespBitsChoices = (0 until AccMatrixRegCount).map(i => cdcSelVec(i) ->
            AccMatrixRegs(i).io.MatrixRegIO.FromDataController.ReadResponseData(bank).bits
        )
        CDC.io.FromMatrixRegIO.ReadResponseData(bank).valid := Mux1H(cdcReadRespValidChoices)
        CDC.io.FromMatrixRegIO.ReadResponseData(bank).bits := Mux1H(cdcReadRespBitsChoices)
    }
    val cdcRwRespChoices = (0 until AccMatrixRegCount).map(i =>
        cdcSelVec(i) -> AccMatrixRegs(i).io.MatrixRegIO.FromDataController.ReadWriteResponse
      )
    CDC.io.FromMatrixRegIO.ReadWriteResponse := Mux1H(cdcRwRespChoices)
}
