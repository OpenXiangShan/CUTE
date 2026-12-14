package cute

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import utility._

class LocalMMU(accLoadPrechecked: Boolean = false, productionRequests: Boolean = false)
    (implicit p: Parameters) extends CuteModule {
    val io = IO(new Bundle{
        val trLoader0Memory = (new LocalMMUIO)
        val trLoader1Memory = (new LocalMMUIO)
        val BSLocalMMUIO = (new LocalMMUIO)
        val ASLocalMMUIO = (new LocalMMUIO)
        val accLoader0Memory = (new LocalMMUIO)
        val accStorer0Memory = (new LocalMMUIO)
        val trStorer0Memory = new LocalMMUIO
        val LastLevelCacheTLIO = Flipped(new MMU2TLIO)
        val perfProbe = Output(new LocalMMUPerfProbe)
    })

    val logTime = RegInit(0.U(64.W))
    logTime := logTime + 1.U

    // Process up to eight memory-request channels in parallel.
    // Each physical channel handles its selected request independently.

    // Route requests and responses for the TR, ACC and optional scale memory clients.
    val abcss = Seq(io.trLoader0Memory, io.trLoader1Memory, io.accLoader0Memory, io.accStorer0Memory, io.ASLocalMMUIO, io.BSLocalMMUIO, io.trStorer0Memory)

    // Initialize all channels to false.B
    for (mmuio <- abcss; i <- 0 until TrMatrixRegNBanks) {
        mmuio.Request(i).ready := false.B
        mmuio.Response(i).valid := false.B
        mmuio.Response(i).bits := 0.U.asTypeOf(mmuio.Response(i).bits)
        mmuio.ConherentRequsetSourceID.valid := false.B
        mmuio.ConherentRequsetSourceID.bits := 0.U
        mmuio.nonConherentRequsetSourceID.valid := false.B
        mmuio.nonConherentRequsetSourceID.bits := 0.U
    }

    // Initialize LLC IO
    for (i <- 0 until TrMatrixRegNBanks) {
        io.LastLevelCacheTLIO.Request(i).valid := false.B
        io.LastLevelCacheTLIO.Request(i).bits := 0.U.asTypeOf(io.LastLevelCacheTLIO.Request(i).bits)
        // Default low; assert only for the selected memory client.
        io.LastLevelCacheTLIO.Request(i).bits.isA := false.B
        io.LastLevelCacheTLIO.Response(i).ready := false.B
    }

    // Low three bits identify the request source.
    // encodedId = (origId << 3) | sourceTag
    val SourceTagWidth = 3
    val TrLoad0Tag  = 0.U(SourceTagWidth.W) // TR loader 0 reads.
    val TrLoad1Tag  = 1.U(SourceTagWidth.W) // TR loader 1 reads.
    val AccLoad0Tag  = 2.U(SourceTagWidth.W) // ACC loader 0 reads; keep this tag consistent with CUTE2YGJK.
    val AccStore0Tag = 3.U(SourceTagWidth.W) // ACC storer 0 writes; keep this tag consistent with CUTE2YGJK.
    val ASReadTag = 4.U(SourceTagWidth.W) // A-side scale reads use their own source tag.
    val BSReadTag = 5.U(SourceTagWidth.W) // B-side scale reads use their own source tag.

    val TrStore0Tag = 6.U(SourceTagWidth.W)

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
    private val allocatedIssued = Option.when(FramedMemoryIssue)(
        RegInit(VecInit(Seq.fill(LLCSourceMaxNum)(false.B))))
    private val freeIds = ~allocatedBusy.asUInt
    private val freeIdGroups = freeIds.asBools.grouped(8).map(VecInit(_).asUInt).toSeq
    private val groupsWithSpace = VecInit(freeIdGroups.map(_.orR)).asUInt
    private val allocatedIdOH = VecInit(freeIdGroups.zipWithIndex.flatMap { case (group, index) =>
        val laterGroup = if (index == freeIdGroups.size - 1) false.B
            else groupsWithSpace(freeIdGroups.size - 1, index + 1).orR
        group.asBools.zipWithIndex.map { case (free, lane) =>
            val laterLane = if (lane == group.getWidth - 1) false.B
                else group(group.getWidth - 1, lane + 1).orR
            free && !laterLane && !laterGroup
        }
    }).asUInt
    val allocatedId = OHToUInt(allocatedIdOH).pad(LLCSourceMaxNumBitSize)
    val allocFull = !groupsWithSpace.orR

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
        cStoreLegacy = AccStorer0UseLegacyLoader || AccStorer0DirectAckCountMode,
        cLoadPrechecked = accLoadPrechecked,
        framedAdmission = FramedMemoryIssue
    ))

    val requestSources = Seq(
        io.accLoader0Memory.Request,
        io.accStorer0Memory.Request,
        io.trLoader0Memory.Request,
        io.ASLocalMMUIO.Request,
        io.trLoader1Memory.Request,
        io.BSLocalMMUIO.Request,
        io.trStorer0Memory.Request
    )
    val sourceTags = Seq(AccLoad0Tag, AccStore0Tag, TrLoad0Tag, ASReadTag, TrLoad1Tag, BSReadTag, TrStore0Tag)
    val routeDescriptors = Seq(
        AccLoader0RouteDescriptor,
        AccStorer0RouteDescriptor,
        TrLoader0RouteDescriptor,
        TrLoader0RouteDescriptor,
        TrLoader1RouteDescriptor,
        TrLoader1RouteDescriptor,
        TrLoader0RouteDescriptor
    )
    val sourceIsWrite = Seq(false, true, false, false, false, false, true)
    val sourceIsAcc = Seq(true, true, false, false, false, false, false)
    val sourceIsA = Seq(false, false, true, false, false, false, true)

    // The multi-channel production loaders generate their own response tags.
    private val mayAllocate = Seq(
        !productionRequests || AccLoader0UseLegacyLoader,
        !productionRequests || AccStorer0UseLegacyLoader,
        !productionRequests || TrLoader0UseLegacyLoader,
        true,
        !productionRequests || TrLoader1UseLegacyLoader,
        true,
        !productionRequests || TrStorer0UseLegacyLoader
    )

    // Allocation belongs to the loader fire (frame admission in framed mode).
    // A stalled offer has no reservation and can observe a different free ID.
    for (mmuio <- abcss) {
        mmuio.ConherentRequsetSourceID.valid := !allocFull
        mmuio.ConherentRequsetSourceID.bits := allocatedId
        mmuio.nonConherentRequsetSourceID := io.LastLevelCacheTLIO.nonConherentRequsetSourceID
    }

    private class CLoadOfferFrame extends Bundle {
        val lanes = UInt(TrMatrixRegNBanks.W)
        val request = Vec(TrMatrixRegNBanks, new MMURequestIO)
    }
    private val cLoadOfferFrame = Option.when(FramedMemoryIssue && accLoadPrechecked) {
        val requests = io.accLoader0Memory.Request
        val offers = Module(new MemoryHeadQueue(new CLoadOfferFrame)).io
        val consumed = RegInit(0.U(TrMatrixRegNBanks.W))
        val canAllocate = mayAllocate(LocalMMUSourceClass.AccLoader0)
        val allocated = canAllocate.B && VecInit(requests.map(req =>
            req.valid && req.bits.UseAllocatedSourceID)).asUInt.orR
        val arriving = VecInit(requests.map(req => req.valid && !req.bits.RequestType_isWrite)).asUInt
        val selected = scheduler.io.selectedFire(LocalMMUSourceClass.AccLoader0)
        val pending = offers.deq.bits.lanes & ~consumed
        val waiting = canAllocate.B && offers.deq.valid && requests.indices.map { lane =>
            offers.deq.bits.lanes(lane) && offers.deq.bits.request(lane).UseAllocatedSourceID
        }.reduce(_ || _)
        offers.enq.valid := arriving.orR && !waiting && (!allocated || !offers.deq.valid)
        offers.enq.bits.lanes := arriving
        offers.enq.bits.request := VecInit(requests.map(_.bits))
        offers.deq.ready := (pending & ~selected) === 0.U
        when(offers.deq.valid) {
            assert((selected & ~pending) === 0.U)
            consumed := Mux(offers.deq.fire, 0.U, consumed | selected)
        }
        for ((request, lane) <- requests.zipWithIndex) {
            val head = offers.deq.bits.request(lane)
            request.ready := Mux(waiting, selected(lane),
                offers.enq.ready && !allocated && !request.bits.RequestType_isWrite)
            when(waiting && pending(lane)) {
                assert(request.valid && !request.bits.RequestType_isWrite)
                assert(request.bits.RequestAddr === head.RequestAddr)
                assert(request.bits.RequestConherent === head.RequestConherent)
                assert(request.bits.RequestMask === head.RequestMask)
                assert(request.bits.IsTranspose === head.IsTranspose)
                assert(request.bits.UseAllocatedSourceID === head.UseAllocatedSourceID)
                when(!head.UseAllocatedSourceID) {
                    assert(request.bits.RequestSourceID === head.RequestSourceID)
                }
            }
        }
        (Mux(offers.deq.valid, pending, 0.U), offers.deq.bits.request)
    }

    private class CStoreOfferHeader extends Bundle {
        val address = UInt(MMUAddrWidth.W)
        val coherent = Bool()
        val sourceId = UInt(64.W)
        val transpose = Bool()
        val allocated = Bool()
        val mask = UInt(MMUMaskWidth.W)
        val dataSlot = UInt(3.W)
        val prefetchTag = Option.when(EnableMatrixPrefetch)(UInt(CuteMatrixTraceTag.width.W))
        val traceTag = Option.when(EnableMatrixPrefetch)(UInt(CuteMatrixTraceTag.width.W))
    }
    private class StoreLaneBuffer(source: Int, lane: Int) {
        val queue = Module(new Queue(new CStoreOfferHeader, entries = 2, pipe = false, flow = false))
            .suggestName(s"${LocalMMUSourceClass.names(source)}OfferQueue_$lane").io
        val payload = Reg(Vec(3, UInt(MMUDataWidth.W)))
        val busy = RegInit(0.U(3.W))
        val allocate = Wire(UInt(3.W))
        val candidateSlot = Wire(UInt(3.W))
    }

    private val storeSources = requestSources.indices.filter(sourceIsWrite)
    private val storeBuffers = if (FramedMemoryIssue) {
        storeSources.map { source =>
            source -> Seq.tabulate(TrMatrixRegNBanks)(lane => new StoreLaneBuffer(source, lane))
        }.toMap
    } else Map.empty[Int, Seq[StoreLaneBuffer]]

    for (source <- 0 until LocalMMUSourceClass.Count; i <- 0 until TrMatrixRegNBanks) {
        val req = requestSources(source)(i)
        val candidate = scheduler.io.candidates(source)(i)
        val storeOffer = storeBuffers.get(source).map(_(i))
        val cLoadOffer = if (source == LocalMMUSourceClass.AccLoader0) cLoadOfferFrame else None
        val requestValid = WireDefault(req.valid)
        val requestBits = WireDefault(req.bits)
        cLoadOffer.foreach { case (valid, bits) =>
            requestValid := valid(i)
            requestBits := bits(i)
        }
        if (FramedMemoryIssue && cLoadOffer.isEmpty && storeOffer.isEmpty) {
            val queue = Module(new MemoryHeadQueue(new MMURequestIO))
                .suggestName(s"readOffer_${LocalMMUSourceClass.names(source)}_$i").io
            val allocated = mayAllocate(source).B && req.bits.UseAllocatedSourceID
            val waiting = queue.deq.valid && queue.deq.bits.UseAllocatedSourceID
            val withdrawn = waiting && !req.valid
            queue.enq.valid := req.valid && !req.bits.RequestType_isWrite &&
                !waiting && (!allocated || !queue.deq.valid)
            queue.enq.bits := req.bits
            queue.enq.bits.RequestData := 0.U
            queue.enq.bits.UseAllocatedSourceID := allocated
            queue.deq.ready := candidate.ready || withdrawn
            requestBits := queue.deq.bits
            requestValid := queue.deq.valid && !withdrawn
            req.ready := Mux(allocated, waiting && candidate.ready,
                queue.enq.ready && !waiting && !req.bits.RequestType_isWrite)
            when(waiting && req.valid) {
                assert(allocated && !req.bits.RequestType_isWrite)
                assert(req.bits.RequestAddr === queue.deq.bits.RequestAddr)
                assert(req.bits.RequestMask === queue.deq.bits.RequestMask)
                assert(req.bits.RequestConherent === queue.deq.bits.RequestConherent)
                assert(req.bits.IsTranspose === queue.deq.bits.IsTranspose)
            }
        }
        storeOffer.foreach { buffer =>
            val queue = buffer.queue
            val freeSlot = PriorityEncoderOH(~buffer.busy)
            val head = queue.deq.bits
            val allocated = mayAllocate(source).B && req.bits.UseAllocatedSourceID
            val waiting = queue.deq.valid && head.allocated
            val withdrawn = waiting && !req.valid
            val free = freeSlot.orR
            requestValid := queue.deq.valid && (!waiting || (!withdrawn && free))
            requestBits := 0.U.asTypeOf(requestBits)
            requestBits.RequestAddr := head.address
            requestBits.RequestConherent := head.coherent
            requestBits.RequestSourceID := head.sourceId
            requestBits.RequestType_isWrite := true.B
            requestBits.UseAllocatedSourceID := head.allocated
            requestBits.IsTranspose := head.transpose
            requestBits.RequestMask := head.mask
            requestBits.MatrixPrefetchTag.zip(head.prefetchTag).foreach { case (to, from) => to := from }
            requestBits.MatrixTraceTag.zip(head.traceTag).foreach { case (to, from) => to := from }
            buffer.candidateSlot := Mux(waiting, freeSlot, head.dataSlot)
            queue.deq.ready := candidate.ready || withdrawn
            queue.enq.valid := req.valid && req.bits.RequestType_isWrite && !waiting &&
                Mux(allocated, !queue.deq.valid, free)
            queue.enq.bits.address := req.bits.RequestAddr
            queue.enq.bits.coherent := req.bits.RequestConherent
            queue.enq.bits.sourceId := req.bits.RequestSourceID
            queue.enq.bits.transpose := req.bits.IsTranspose
            queue.enq.bits.allocated := allocated
            queue.enq.bits.mask := req.bits.RequestMask
            queue.enq.bits.dataSlot := freeSlot
            queue.enq.bits.prefetchTag.zip(req.bits.MatrixPrefetchTag).foreach { case (to, from) => to := from }
            queue.enq.bits.traceTag.zip(req.bits.MatrixTraceTag).foreach { case (to, from) => to := from }
            req.ready := Mux(allocated, waiting && candidate.ready,
                queue.enq.ready && !waiting && free && req.bits.RequestType_isWrite)
            when(waiting && req.valid) {
                assert(allocated && req.bits.RequestType_isWrite)
                assert(req.bits.RequestAddr === head.address && req.bits.RequestMask === head.mask)
                assert(req.bits.RequestConherent === head.coherent && req.bits.IsTranspose === head.transpose)
            }
            buffer.allocate := Mux(req.fire, freeSlot, 0.U)
            for (slot <- 0 until 3) {
                when(buffer.allocate(slot)) { buffer.payload(slot) := req.bits.RequestData }
            }
        }
        val useAllocatedId = (!FramedMemoryIssue || mayAllocate(source)).B && requestBits.UseAllocatedSourceID
        if (FramedMemoryIssue && !mayAllocate(source)) {
            when(req.valid) { assert(!req.bits.UseAllocatedSourceID) }
        }
        val effectiveOrigId = Mux(
            useAllocatedId,
            markAllocatedOrigId(allocatedId),
            requestBits.RequestSourceID
        )
        val legalType = requestBits.RequestType_isWrite === sourceIsWrite(source).B

        candidate.valid := requestValid && legalType && (!useAllocatedId || !allocFull)
        candidate.bits.request := requestBits
        if (FramedMemoryIssue) {
            candidate.bits.request.RequestType_isWrite := sourceIsWrite(source).B
            candidate.bits.request.UseAllocatedSourceID := useAllocatedId
        }
        if (!sourceIsWrite(source)) {
            candidate.bits.request.MatrixTraceTag.foreach(_ := 0.U)
        }
        candidate.bits.request.MatrixIsAcc := sourceIsAcc(source).B
        candidate.bits.request.isA := sourceIsA(source).B
        candidate.bits.request.RequestSourceID := encodeSourceId(effectiveOrigId, sourceTags(source))
        candidate.bits.physicalInput := IdealL2Banking.bankOf(requestBits.RequestAddr, L2NBanks)
        candidate.bits.returnBank := routeDescriptors(source).extractBankId(effectiveOrigId)
        if (!FramedMemoryIssue) {
            req.ready := candidate.ready
        }

        when(candidate.valid) {
            assert(candidate.bits.physicalInput < L2NBanks.U,
                cf"LocalMMU request lane $i selected invalid L2 bank ${candidate.bits.physicalInput}")
        }

        if (FramedMemoryIssue && source == LocalMMUSourceClass.AccLoader0) {
            when(req.fire && req.bits.UseAllocatedSourceID) {
                assert(candidate.fire && useAllocatedId,
                    "Allocated CLoad loader fire must coincide with ID allocation")
                assert(candidate.bits.request.RequestSourceID === encodeSourceId(markAllocatedOrigId(allocatedId), sourceTags(source)),
                    "Allocated CLoad must encode the ID offered at loader fire")
            }
        }
        when(candidate.fire && useAllocatedId) {
            assert(!allocatedBusy(allocatedId), "LocalMMU reallocated a busy ID")
            allocatedBusy(allocatedId) := true.B
            allocatedTag(allocatedId) := sourceTags(source)
        }
    }

    if (FramedMemoryIssue) {
        class IssueHeader extends Bundle {
            val address = UInt(MMUAddrWidth.W)
            val sourceId = UInt(64.W)
            val physicalBank = UInt(log2Ceil(L2NBanks).W)
            val mask = UInt(MMUMaskWidth.W)
            val coherent = Bool()
            val write = Bool()
            val allocated = Bool()
            val dataSlot = UInt(3.W)
            val isTrStore = Bool()
            val isA = Bool()
            val isAcc = Bool()
            val transpose = Bool()
            val prefetchTag = Option.when(EnableMatrixPrefetch)(UInt(CuteMatrixTraceTag.width.W))
            val traceTag = Option.when(EnableMatrixPrefetch)(UInt(CuteMatrixTraceTag.width.W))
        }
        class IssueFrame extends Bundle {
            val lanes = UInt(TrMatrixRegNBanks.W)
            val header = Vec(TrMatrixRegNBanks, new IssueHeader)
        }

        val frames = Module(new MemoryHeadQueue(new IssueFrame))
        val consumed = RegInit(0.U(TrMatrixRegNBanks.W))
        val pending = frames.io.deq.bits.lanes & ~consumed
        val grants = scheduler.io.sourceGrant
        val offers = grants.reduce(_ | _)
        val allocatedOffers = scheduler.io.candidates.zipWithIndex.map { case (candidates, source) =>
            grants(source) & VecInit(candidates.map(_.bits.request.UseAllocatedSourceID)).asUInt
        }.reduce(_ | _)
        val allocPermit = VecInit(allocatedOffers.asBools.zipWithIndex.map { case (offered, lane) =>
            val earlierOffer = if (lane == 0) false.B else allocatedOffers(lane - 1, 0).orR
            offered && !earlierOffer
        }).asUInt
        val admitted = (offers & ~allocatedOffers) | allocPermit
        scheduler.io.frameSpace.get := frames.io.enq.ready
        scheduler.io.allocPermit.get := allocPermit
        val winner = scheduler.io.frameWinner.get
        frames.io.enq.valid := winner.orR
        assert(winner.orR === admitted.orR)
        frames.io.enq.bits.lanes := admitted
        val sourceFires = scheduler.io.selectedFire
        assert(sourceFires.reduce(_ | _) === Mux(frames.io.enq.fire, admitted, 0.U))
        assert(PopCount(sourceFires.reduce(_ | _) & allocatedOffers) <= 1.U)
        val issueFire = VecInit(io.LastLevelCacheTLIO.Request.map(_.fire)).asUInt
        frames.io.deq.ready := (pending & ~issueFire) === 0.U

        when(frames.io.deq.valid) {
            consumed := Mux(frames.io.deq.fire, 0.U, consumed | issueFire)
            assert((issueFire & ~pending) === 0.U, "LocalMMU issued a consumed frame lane")
        }
        for (lane <- 0 until TrMatrixRegNBanks) {
            val in = scheduler.io.llc(lane)
            in.ready := false.B
            val candidates = scheduler.io.candidates.map(_(lane).bits)
            val selected = Mux1H(winner.asBools, candidates.map(_.request).toSeq)
            val h = frames.io.enq.bits.header(lane)
            h.address := selected.RequestAddr
            h.sourceId := selected.RequestSourceID
            h.physicalBank := Mux1H(winner.asBools, candidates.map(_.physicalInput).toSeq)
            h.mask := selected.RequestMask
            h.coherent := selected.RequestConherent
            h.write := selected.RequestType_isWrite
            h.allocated := selected.UseAllocatedSourceID
            h.isTrStore := winner(LocalMMUSourceClass.TrStorer0)
            h.dataSlot := Mux1H(storeSources.map(source => winner(source) -> storeBuffers(source)(lane).candidateSlot))
            h.isA := selected.isA
            h.isAcc := selected.MatrixIsAcc
            h.transpose := selected.IsTranspose
            h.prefetchTag.zip(selected.MatrixPrefetchTag).foreach { case (to, from) => to := from }
            h.traceTag.zip(selected.MatrixTraceTag).foreach { case (to, from) => to := from }
            when(admitted(lane)) {
                assert(in.valid && selected.asUInt === in.bits.asUInt)
                assert(h.physicalBank === IdealL2Banking.bankOf(h.address, L2NBanks))
                assert(h.write === selected.RequestType_isWrite)
            }

            val out = io.LastLevelCacheTLIO.Request(lane)
            val head = frames.io.deq.bits.header(lane)
            out.valid := frames.io.deq.valid && pending(lane)
            out.bits.RequestAddr := head.address
            out.bits.RequestSourceID := head.sourceId
            out.bits.RequestMask := head.mask
            out.bits.RequestConherent := head.coherent
            out.bits.RequestType_isWrite := head.write
            out.bits.UseAllocatedSourceID := head.allocated
            out.bits.isA := head.isA
            out.bits.MatrixIsAcc := head.isAcc
            out.bits.IsTranspose := head.transpose
            out.bits.MatrixPrefetchTag.zip(head.prefetchTag).foreach { case (to, from) => to := from }
            out.bits.MatrixTraceTag.zip(head.traceTag).foreach { case (to, from) => to := from }
            val payloadSelections = storeSources.flatMap { source =>
                val buffer = storeBuffers(source)(lane)
                val thisStore = head.isTrStore === (source == LocalMMUSourceClass.TrStorer0).B
                val selectedStore = out.valid && head.write && thisStore
                val release = Mux(selectedStore && out.ready, head.dataSlot, 0.U(3.W))
                assert((release & buffer.busy) === release)
                assert((buffer.allocate & buffer.busy) === 0.U)
                assert(PopCount(buffer.allocate) === requestSources(source)(lane).fire.asUInt)
                when(selectedStore) {
                    assert(PopCount(head.dataSlot) === 1.U)
                    assert((head.dataSlot & buffer.busy) === head.dataSlot)
                }
                when(release.orR || buffer.allocate.orR) {
                    buffer.busy := (buffer.busy & ~release) | buffer.allocate
                }
                (0 until 3).map(slot => (selectedStore && head.dataSlot(slot)) -> buffer.payload(slot))
            }
            out.bits.RequestData := Cat((0 until MMUDataWidth by 64).reverse.map { low =>
                Mux1H(payloadSelections.map { case (select, data) => select -> data(low + 63, low) })
            })

            when(out.fire && head.allocated) {
                val id = head.sourceId(SourceTagWidth + LLCSourceMaxNumBitSize - 1, SourceTagWidth)
                assert(allocatedBusy(id) && !allocatedIssued.get(id), "LLC allocated ID issued twice")
                allocatedIssued.get(id) := true.B
            }

            val stalled = out.valid && !out.ready
            val previous = RegEnable(out.bits, stalled)
            when(RegNext(stalled, false.B)) {
                assert(out.valid && out.bits.asUInt === previous.asUInt, "LLC frame lane changed while stalled")
            }
            for (earlier <- 0 until lane) {
                when(out.valid && pending(earlier)) {
                    assert(head.physicalBank =/= frames.io.deq.bits.header(earlier).physicalBank)
                    assert(head.sourceId(SourceTagWidth - 1, 0) ===
                        frames.io.deq.bits.header(earlier).sourceId(SourceTagWidth - 1, 0))
                }
            }
        }
    } else {
        for (i <- 0 until TrMatrixRegNBanks) {
            scheduler.io.llc(i) <> io.LastLevelCacheTLIO.Request(i)
        }
    }

    // Route parallel responses using the low source-tag bits of encodedId.
    for (i <- 0 until TrMatrixRegNBanks) {
        val llc_response = io.LastLevelCacheTLIO.Response(i)
        val a_mmu_response = io.trLoader0Memory.Response(i)
        val b_mmu_response = io.trLoader1Memory.Response(i)
        val c_mmu_response = io.accLoader0Memory.Response(i)
        val c_store_mmu_response = io.accStorer0Memory.Response(i)
        val as_mmu_response = io.ASLocalMMUIO.Response(i)
        val bs_mmu_response = io.BSLocalMMUIO.Response(i)

        val encodedId = llc_response.bits.ReseponseSourceID
        val tag = encodedId(SourceTagWidth - 1, 0)
        val origId = Wire(UInt(64.W))
        origId := encodedId >> SourceTagWidth
        val loaderSourceId = Wire(UInt(64.W))
        loaderSourceId := restoreLoaderSourceId(origId)
        val data = llc_response.bits.ReseponseData

        // Default ready low; override it for the selected response destination.
        llc_response.ready := false.B

        when(llc_response.fire && isAllocatedOrigId(origId)) {
            val id = origId(LLCSourceMaxNumBitSize - 1, 0)
            for (issued <- allocatedIssued) {
                val issuingNow = io.LastLevelCacheTLIO.Request.map { req =>
                    req.fire && req.bits.UseAllocatedSourceID && req.bits.RequestSourceID === encodedId
                }.reduce(_ || _)
                assert(allocatedBusy(id) && allocatedTag(id) === tag && (issued(id) || issuingNow),
                    "LLC returned an allocated ID without a matching issue")
                issued(id) := false.B
            }
            when(allocatedBusy(id) && allocatedTag(id) === tag) { allocatedBusy(id) := false.B }
        }

        // Response tags identify physical FUs, independently of the A/B opcode.
        when(llc_response.valid) {
            when(tag === TrLoad0Tag) {
                a_mmu_response.valid := true.B
                a_mmu_response.bits := llc_response.bits
                a_mmu_response.bits.ReseponseSourceID := loaderSourceId
                llc_response.ready := a_mmu_response.ready
            }.elsewhen(tag === TrLoad1Tag) {
                b_mmu_response.valid := true.B
                b_mmu_response.bits := llc_response.bits
                b_mmu_response.bits.ReseponseSourceID := loaderSourceId
                llc_response.ready := b_mmu_response.ready
            }.elsewhen(tag === ASReadTag) {
                as_mmu_response.valid := true.B
                as_mmu_response.bits := llc_response.bits
                as_mmu_response.bits.ReseponseSourceID := loaderSourceId
                llc_response.ready := as_mmu_response.ready
            }.elsewhen(tag === BSReadTag) {
                bs_mmu_response.valid := true.B
                bs_mmu_response.bits := llc_response.bits
                bs_mmu_response.bits.ReseponseSourceID := loaderSourceId
                llc_response.ready := bs_mmu_response.ready
            }.elsewhen(tag === AccLoad0Tag) {
                c_mmu_response.valid := true.B
                c_mmu_response.bits := llc_response.bits
                c_mmu_response.bits.ReseponseSourceID := loaderSourceId
                llc_response.ready := c_mmu_response.ready
            }.elsewhen(tag === AccStore0Tag) {
                c_store_mmu_response.valid := true.B
                c_store_mmu_response.bits := llc_response.bits
                // Store acknowledgements carry no data. The shared response data
                // bus may change while an ACK is stalled, so do not forward it
                // into the response bridge's queued payload or stability checks.
                c_store_mmu_response.bits.ReseponseData := 0.U
                c_store_mmu_response.bits.ReseponseSourceID := loaderSourceId
                llc_response.ready := c_store_mmu_response.ready
            }.elsewhen(tag === TrStore0Tag) {
                val response = io.trStorer0Memory.Response(i)
                response.valid := true.B
                response.bits := llc_response.bits
                response.bits.ReseponseData := 0.U
                response.bits.ReseponseSourceID := loaderSourceId
                llc_response.ready := response.ready
            }.otherwise{
                assert(false.B, cf"Unsupported tag ${tag} in LLC response routing")
            }
        }

        Seq(
          ("A", a_mmu_response),
          ("B", b_mmu_response),
          ("AS", as_mmu_response),
          ("BS", bs_mmu_response),
          ("CLoad", c_mmu_response),
          ("CStore", c_store_mmu_response)
        ).foreach { case (targetName, resp) =>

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
        io.perfProbe.issued(source) := (if (FramedMemoryIssue) {
            PopCount(io.LastLevelCacheTLIO.Request.map(req =>
                req.fire && req.bits.RequestSourceID(SourceTagWidth - 1, 0) === sourceTags(source)))
        } else PopCount(scheduler.io.candidates(source).map(_.fire)))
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
    XSPerfAccumulate("CUTE_MMU_AS_rd_request", countRequestFire(io.ASLocalMMUIO.Request, req => !req.bits.RequestType_isWrite))
    XSPerfAccumulate("CUTE_MMU_BS_rd_request", countRequestFire(io.BSLocalMMUIO.Request, req => !req.bits.RequestType_isWrite))
}
