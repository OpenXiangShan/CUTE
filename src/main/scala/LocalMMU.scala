package cute

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import utility._

class LocalMMU()(implicit p: Parameters) extends CuteModule{
    val io = IO(new Bundle{
        val trLoader0Memory = (new LocalMMUIO)
        val trLoader1Memory = (new LocalMMUIO)
        val scaleLoader0Memory = new LocalMMUIO
        val scaleLoader1Memory = new LocalMMUIO
        val accLoader0Memory = (new LocalMMUIO)
        val accStorer0Memory = (new LocalMMUIO)
        val trStorer0Memory = new LocalMMUIO
        val scaleStorer0Memory = new LocalMMUIO
        val LastLevelCacheTLIO = Flipped(new MMU2TLIO)
        val perfProbe = Output(new LocalMMUPerfProbe)
    })

    val logTime = RegInit(0.U(64.W))
    logTime := logTime + 1.U

    // Scheduler indices and the low three source-ID bits use different orders.
    private val SourceTagWidth = 3
    private case class Source(
        port: LocalMMUIO,
        tag: UInt,
        route: ResponseChannelHelper.LoaderRouteDescriptor,
        write: Boolean = false,
        isAcc: Boolean = false,
        isA: Boolean = false
    )
    private val TrStore0Tag = 6.U(SourceTagWidth.W)
    private val ScaleStore0Tag = 7.U(SourceTagWidth.W)
    private val sources = {
        import LocalMMUSourceClass._
        val byClass = Map(
            AccLoader0   -> Source(io.accLoader0Memory,   2.U(SourceTagWidth.W), AccLoader0RouteDescriptor, isAcc = true),
            AccStorer0   -> Source(io.accStorer0Memory,   3.U(SourceTagWidth.W), AccStorer0RouteDescriptor, write = true, isAcc = true),
            TrLoader0    -> Source(io.trLoader0Memory,    0.U(SourceTagWidth.W), TrLoader0RouteDescriptor, isA = true),
            ScaleLoader0 -> Source(io.scaleLoader0Memory, 4.U(SourceTagWidth.W), TrLoader0RouteDescriptor),
            TrLoader1    -> Source(io.trLoader1Memory,    1.U(SourceTagWidth.W), TrLoader1RouteDescriptor),
            ScaleLoader1 -> Source(io.scaleLoader1Memory, 5.U(SourceTagWidth.W), TrLoader1RouteDescriptor),
            TrStorer0    -> Source(io.trStorer0Memory,    TrStore0Tag,          TrLoader0RouteDescriptor, write = true, isA = true),
            ScaleStorer0 -> Source(io.scaleStorer0Memory, ScaleStore0Tag,       TrLoader0RouteDescriptor, write = true)
        )
        Seq.tabulate(Count)(byClass)
    }

    def encodeSourceId(origId: UInt, tag: UInt): UInt = {
        (origId << SourceTagWidth) | tag
    }

    val AllocatedOrigIdFlagBit = 60
    def markAllocatedOrigId(id: UInt): UInt = {
        Cat(1.U(1.W), 0.U((AllocatedOrigIdFlagBit - LLCSourceMaxNumBitSize).W), id.pad(LLCSourceMaxNumBitSize))
    }
    def isAllocatedOrigId(id: UInt): Bool = id.pad(64)(AllocatedOrigIdFlagBit)
    def restoreLoaderSourceId(id: UInt): UInt = {
        val id64 = id.pad(64)
        Mux(
            isAllocatedOrigId(id64),
            Cat(0.U((64 - LLCSourceMaxNumBitSize).W), id64(LLCSourceMaxNumBitSize - 1, 0)),
            id64
        )
    }

    val allocatedBusy = RegInit(VecInit(Seq.fill(LLCSourceMaxNum)(false.B)))
    val allocatedTag = Reg(Vec(LLCSourceMaxNum, UInt(SourceTagWidth.W)))
    // Preserve the highest-free-slot priority without a cascaded index mux.
    val free = ~allocatedBusy.asUInt
    val allocateOH = Reverse(PriorityEncoderOH(Reverse(free)))
    val allocatedId = OHToUInt(allocateOH)
    val allocFull = !free.orR

    val scheduler = Module(new CollisionAwareLocalMMUScheduler(
        laneCount = TrMatrixRegNBanks,
        bankCount = TrMatrixRegNBanks,
        aResponseChannels = TrLoader0ResponseChannelCount,
        bResponseChannels = TrLoader1ResponseChannelCount,
        cLoadResponseChannels = AccLoader0BridgeResponseChannelCount,
        cStoreResponseChannels = AccStorer0BridgeResponseChannelCount,
        aLegacy = TrLoader0UseLegacyLoader,
        bLegacy = TrLoader1UseLegacyLoader,
        cLoadLegacy = AccLoader0UseLegacyLoader,
        cStoreLegacy = AccStorer0UseLegacyLoader || AccStorer0DirectAckCountMode
    ))

    // The combinational scheduler consumes this ID on the same fire as the loader.
    // No unaccepted request retains an earlier allocation across backpressure.
    for (source <- sources) {
        val mmuio = source.port
        mmuio.ConherentRequsetSourceID.valid := !allocFull
        mmuio.ConherentRequsetSourceID.bits := allocatedId
        mmuio.nonConherentRequsetSourceID := io.LastLevelCacheTLIO.nonConherentRequsetSourceID
    }

    for ((source, index) <- sources.zipWithIndex; i <- 0 until TrMatrixRegNBanks) {
        val req = source.port.Request(i)
        val candidate = scheduler.io.candidates(index)(i)
        val useAllocatedId = req.bits.UseAllocatedSourceID
        val effectiveOrigId = Mux(
            useAllocatedId,
            markAllocatedOrigId(allocatedId),
            req.bits.RequestSourceID
        )
        val legalType = req.bits.RequestType_isWrite === source.write.B

        candidate.valid := req.valid && legalType && (!useAllocatedId || !allocFull)
        candidate.bits.request := req.bits
        if (!source.write) {
            candidate.bits.request.MatrixTraceTag.foreach(_ := 0.U)
        }
        candidate.bits.request.MatrixIsAcc := source.isAcc.B
        candidate.bits.request.isA := source.isA.B
        candidate.bits.request.RequestSourceID := encodeSourceId(effectiveOrigId, source.tag)
        candidate.bits.physicalInput := IdealL2Banking.bankOf(req.bits.RequestAddr, L2NBanks)
        candidate.bits.returnBank := source.route.extractBankId(effectiveOrigId)
        req.ready := candidate.ready

        when(candidate.valid) {
            assert(candidate.bits.physicalInput < L2NBanks.U,
                cf"LocalMMU request lane $i selected invalid L2 bank ${candidate.bits.physicalInput}")
        }
    }

    for (i <- 0 until TrMatrixRegNBanks) {
        io.LastLevelCacheTLIO.Request(i) <> scheduler.io.llc(i)
    }

    // A single allocation port supplies all candidates. A tag is recorded
    // only for the accepted request that consumed the ID.
    val allocate = sources.map(_.port.Request.map(r => r.fire && r.bits.UseAllocatedSourceID).reduce(_ || _))
    assert(PopCount(allocate) <= 1.U, "only one allocated source ID is available each cycle")
    val allocateTag = Mux1H(allocate, sources.map(_.tag))

    // Decode ownership in parallel with the payload. The shared return bus is
    // meaningful only to the selected FU, and store ACKs never carry data.
    val returns = io.LastLevelCacheTLIO.Response.zipWithIndex.map { case (resp, i) =>
        val id = resp.bits.ReseponseSourceID
        val tag = id(SourceTagWidth - 1, 0)
        val origId = id >> SourceTagWidth
        val loaderId = restoreLoaderSourceId(origId)
        val selected = sources.map { source =>
            val out = source.port.Response(i)
            val hit = tag === source.tag
            out.valid := resp.valid && hit
            out.bits := resp.bits
            out.bits.ReseponseSourceID := loaderId
            if (source.write) {
                out.bits.ReseponseData := 0.U
            }
            hit -> out.ready
        }
        resp.ready := resp.valid && Mux1H(selected)
        val allocated = resp.fire && isAllocatedOrigId(origId) && tag =/= TrStore0Tag && tag =/= ScaleStore0Tag
        (allocated, origId(LLCSourceMaxNumBitSize - 1, 0), tag)
    }
    // Compare each returned ID with each slot directly. Multiple ports can
    // retire in the same cycle without a dynamic read of the whole tag table.
    for (slot <- 0 until LLCSourceMaxNum) {
        val retire = returns.map { case (valid, index, tag) =>
            valid && index === slot.U && allocatedTag(slot) === tag
        }.reduce(_ || _)
        when (allocateOH(slot) && allocate.reduce(_ || _)) {
            allocatedBusy(slot) := true.B
            allocatedTag(slot) := allocateTag
        }.elsewhen (retire) {
            allocatedBusy(slot) := false.B
        }
    }

    val outReqFire = VecInit(io.LastLevelCacheTLIO.Request.map(_.fire))
    val outReqIsWr = VecInit(io.LastLevelCacheTLIO.Request.map(_.bits.RequestType_isWrite))
    val outReqMask32B = VecInit(io.LastLevelCacheTLIO.Request.map(req => PopCount(req.bits.RequestMask) >> 5))
    val outReqRdFire = VecInit((0 until TrMatrixRegNBanks).map(i => outReqFire(i) && !outReqIsWr(i)))
    val outReqWrFire = VecInit((0 until TrMatrixRegNBanks).map(i => outReqFire(i) && outReqIsWr(i)))

    io.perfProbe.rdReq := outReqRdFire.asUInt.orR
    io.perfProbe.wrReq := outReqWrFire.asUInt.orR
    io.perfProbe.rd32BReq := (0 until TrMatrixRegNBanks).map(i => Mux(outReqRdFire(i), outReqMask32B(i), 0.U)).reduce(_ +& _)
    io.perfProbe.wr32BReq := (0 until TrMatrixRegNBanks).map(i => Mux(outReqWrFire(i), outReqMask32B(i), 0.U)).reduce(_ +& _)
    for (source <- 0 until LocalMMUSourceClass.Count) {
        io.perfProbe.offered(source) := PopCount(scheduler.io.candidates(source).map(_.valid))
        io.perfProbe.issued(source) := PopCount(scheduler.io.candidates(source).map(_.fire))
    }
    io.perfProbe.collisionMasked := scheduler.io.collisionMasked
    io.perfProbe.selectedOwner := scheduler.io.selectedOwner
    io.perfProbe.evaluated := scheduler.io.evaluated
    io.perfProbe.priorityBlocked := scheduler.io.priorityBlocked
    io.perfProbe.selectedFire := scheduler.io.selectedFire
    io.perfProbe.held := scheduler.io.held
    io.perfProbe.cLoadRefill := scheduler.io.cLoadRefill

    def countRequestFire(reqs: Vec[DecoupledIO[MMURequestIO]], predicate: DecoupledIO[MMURequestIO] => Bool): UInt = {
        PopCount(reqs.map(req => req.fire && predicate(req)))
    }
    def countAllRequestFire(reqs: Vec[DecoupledIO[MMURequestIO]]): UInt = {
        PopCount(reqs.map(_.fire))
    }

    XSPerfAccumulate("CUTE_MMU_A_rd_request", countRequestFire(io.trLoader0Memory.Request, req => !req.bits.RequestType_isWrite))
    XSPerfAccumulate("CUTE_MMU_A_wr_request", countRequestFire(io.trLoader0Memory.Request, req => req.bits.RequestType_isWrite))
    XSPerfAccumulate("CUTE_MMU_B_rd_request", countRequestFire(io.trLoader1Memory.Request, req => !req.bits.RequestType_isWrite))
    XSPerfAccumulate("CUTE_MMU_B_wr_request", countRequestFire(io.trLoader1Memory.Request, req => req.bits.RequestType_isWrite))
    XSPerfAccumulate("CUTE_MMU_CLoad_request", countAllRequestFire(io.accLoader0Memory.Request))
    XSPerfAccumulate("CUTE_MMU_CStore_request", countAllRequestFire(io.accStorer0Memory.Request))
    XSPerfAccumulate("CUTE_MMU_AS_rd_request", countRequestFire(io.scaleLoader0Memory.Request, req => !req.bits.RequestType_isWrite))
    XSPerfAccumulate("CUTE_MMU_BS_rd_request", countRequestFire(io.scaleLoader1Memory.Request, req => !req.bits.RequestType_isWrite))
}
