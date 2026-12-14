package cute

import chisel3._
import chisel3.util._
import difftest._
import org.chipsalliance.cde.config._
import freechips.rocketchip.util.SeqToAugmentedSeq
import xscache.coupledL2.prefetch.{MatrixPrefetchStream, MatrixPrefetchTagCodec}

// Configurable ACC memory path: load and store accumulator register data.
// Load data from memory into register storage.

// Data primarily arrives through the external memory interface.
// The shared memory unit accepts loader address requests and returns their data.
// Future virtual-memory integration would need OS support for swapping, lazy allocation and copy-on-write.
// Address translation, when supported, belongs in LocalMMU; the current CUTE path uses physical addresses.

// Split each tensor into register-sized transfers and fill the register banks.

object AccLoadPerfectBatchSelector {
    val beatLut = Seq(
              Seq(0, 1, 2, 3, 5, 6, 7, 0),
              Seq(1, 2, 3, 4, 4, 5, 6, 7),
              Seq(2, 7, 4, 1, 7, 4, 1, 6),
              Seq(3, 0, 5, 2, 6, 3, 0, 5),
              Seq(4, 5, 6, 7, 1, 2, 3, 4),
              Seq(5, 6, 7, 0, 0, 1, 2, 3),
              Seq(6, 3, 0, 5, 3, 0, 5, 2),
              Seq(7, 4, 1, 6, 2, 7, 4, 1))

    // Later row groups advance by eight strides, preserving address[8:6].
    // Check every phase of each aligned base/stride class at elaboration.
    val compatibleTemplates: Seq[Boolean] = for (stride <- 0 until 8; base <- 0 until 8) yield {
        beatLut.forall { beats =>
            val inputs = beats.indices.map(bank => (base + bank * stride + beats(bank)) & 7)
            var positions = inputs
            inputs.distinct.size == 8 && (0 until 3).forall { stage =>
                val outputs = positions.indices.map { bank =>
                    (positions(bank) & 6) | ((bank >> (2 - stage)) & 1)
                }
                positions = outputs.map(OmegaTopology.perfectShuffle(_, 8))
                outputs.distinct.size == 8
            }
        }
    }

    def select(
      valid: Seq[Bool],
      address: Seq[UInt],
      destination: Seq[UInt],
      retained: Seq[Bool],
      seedPointer: UInt,
      l2BankCount: Int
    ): UInt = {
        require(valid.nonEmpty && isPow2(valid.size))
        require(address.size == valid.size && destination.size == valid.size && retained.size == valid.size)
        require(isPow2(l2BankCount))
        val laneCount = valid.size
        val laneWidth = log2Ceil(laneCount max 2)
        val validVec = VecInit(valid)
        val validMask = validVec.asUInt
        val retainedMask = VecInit(retained).asUInt
        val rotatedValid = Wire(Vec(laneCount, Bool()))
        for (offset <- 0 until laneCount) {
            val lane = (seedPointer + offset.U)(laneWidth - 1, 0)
            rotatedValid(offset) := validVec(lane)
        }
        val seedOffset = PriorityEncoder(rotatedValid.asUInt)
        val seedLane = (seedPointer + seedOffset)(laneWidth - 1, 0)
        val seedMask = Mux(retainedMask.orR || !validMask.orR, 0.U, UIntToOH(seedLane, laneCount))
        val stages = Seq.fill(laneCount + 1)(Wire(UInt(laneCount.W)))
        stages.head := retainedMask | seedMask
        val banks = address.map(IdealL2Banking.bankOf(_, l2BankCount))

        for (lane <- 0 until laneCount) {
            val current = stages(lane)
            val candidateBit = UIntToOH(lane.U, laneCount)
            val tentative = current | candidateBit
            val bankConflict = (0 until laneCount).map { selectedLane =>
                current(selectedLane) && banks(selectedLane) === banks(lane)
            }.reduce(_ || _)
            val validByBank = Wire(Vec(laneCount, Bool()))
            val destinationByBank = Wire(Vec(laneCount, UInt(destination.head.getWidth.W)))
            for (sourceBank <- 0 until laneCount) {
                val bankMatches = (0 until laneCount).map { selectedLane =>
                    tentative(selectedLane) && banks(selectedLane) === sourceBank.U
                }
                validByBank(sourceBank) := bankMatches.reduce(_ || _)
                destinationByBank(sourceBank) := Mux1H(bankMatches, destination)
            }
            val survivor = OmegaTopology.survivorMask(validByBank, destinationByBank)
            val routeCompatible = (survivor & validByBank.asUInt) === validByBank.asUInt
            val add = valid(lane) && !current(lane) && !bankConflict && routeCompatible
            stages(lane + 1) := Mux(add, tentative, current)
        }

        Mux(stages.last.orR, stages.last, PriorityEncoderOH(validMask))
    }
}

class MultiChannelAccMemory(implicit p: Parameters) extends CuteModule with AccStorePath {
    class AccLoadSourceId(implicit p: Parameters) extends CuteBundle{
        val MatrixRegBankId =UInt(log2Ceil(AccMatrixRegNBanks).W)
        val MatrixRegAddr = UInt(log2Ceil(AccMatrixRegBankNEntries).W)
        val MatrixRegisTail = Bool()
    }
    private val AccLoadSourceIdAddrWidth = log2Ceil(AccMatrixRegBankNEntries)
    private val AccLoadSourceIdBankWidth = log2Ceil(AccMatrixRegNBanks)
    private val AccLoadSourceIdTailOffset = AccLoadSourceIdAddrWidth + AccLoadSourceIdBankWidth

    private def encodeAccLoadSourceId(bank: UInt, addr: UInt, isTail: Bool): UInt =
        Cat(isTail, bank(AccLoadSourceIdBankWidth - 1, 0), addr(AccLoadSourceIdAddrWidth - 1, 0))

    private def decodeAccLoadSourceId(source: UInt): AccLoadSourceId = {
        val decoded = Wire(new AccLoadSourceId)
        decoded.MatrixRegAddr := source(AccLoadSourceIdAddrWidth - 1, 0)
        decoded.MatrixRegBankId := source(AccLoadSourceIdTailOffset - 1, AccLoadSourceIdAddrWidth)
        decoded.MatrixRegisTail := source(AccLoadSourceIdTailOffset)
        decoded
    }


    val io = IO(new Bundle{
        val ToMatrixRegIO = Flipped(new AccMemoryMatrixRegIO)
        val ConfigInfo = Flipped(new AccMemoryTaskConfigIO)
        val LoadLocalMMUIO = Flipped(new LocalMMUIO)
        val StoreLocalMMUIO = Flipped(new LocalMMUIO)
        val DebugInfo = Input(new DebugInfoIO)
        val LoadMatrixRegId = Output(UInt(AccMatrixRegIdWidth.W))
        val StoreMatrixRegId = Output(UInt(AccMatrixRegIdWidth.W))
        val perfProbe = Output(new AccLoadPerfProbe)
    })

    println(s"[CUTE] CMatrix: RegBanks ${AccMatrixRegNBanks} BankEntries ${AccMatrixRegBankNEntries}")

    // Expose the common ToMatrixRegIO interface.

    io.ConfigInfo.LoadMicroTaskEndValid := false.B
    io.ConfigInfo.StoreMicroTaskEndValid := false.B
    io.ConfigInfo.LoadMicroTaskReady := false.B
    io.ConfigInfo.StoreMicroTaskReady := false.B
    io.perfProbe := 0.U.asTypeOf(new AccLoadPerfProbe)
    io.ToMatrixRegIO.WriteRequestToMatrixReg.WriteRequest :=
        0.U.asTypeOf(io.ToMatrixRegIO.WriteRequestToMatrixReg.WriteRequest)
    io.ToMatrixRegIO.WriteRequestToMatrixReg.WriteRequest.foreach(_.foreach { write =>
        write.ByteMask.bits := Fill(AccMatrixRegEntryByteSize, true.B)
    })
    for (i <- 0 until AccMatrixRegNBanks) {
        io.LoadLocalMMUIO.Request(i).valid := false.B
        io.LoadLocalMMUIO.Request(i).bits := 0.U.asTypeOf(io.LoadLocalMMUIO.Request(i).bits)
        io.LoadLocalMMUIO.Request(i).bits.RequestMask := Fill(MMUMaskWidth, 1.U(1.W))
        io.LoadLocalMMUIO.Request(i).bits.IsTranspose := false.B
        io.LoadLocalMMUIO.Response(i).ready := false.B
        io.StoreLocalMMUIO.Request(i).valid := false.B
        io.StoreLocalMMUIO.Request(i).bits := 0.U.asTypeOf(io.StoreLocalMMUIO.Request(i).bits)
        io.StoreLocalMMUIO.Request(i).bits.RequestMask := Fill(MMUMaskWidth, 1.U(1.W))
        io.StoreLocalMMUIO.Request(i).bits.IsTranspose := false.B
        io.StoreLocalMMUIO.Response(i).ready := false.B
    }


    val ConfigInfo = io.ConfigInfo
    val CurrentLoadMatrixRegId = RegInit(0.U(AccMatrixRegIdWidth.W))
    val CurrentStoreMatrixRegId = RegInit(0.U(AccMatrixRegIdWidth.W))
    io.LoadMatrixRegId := CurrentLoadMatrixRegId
    io.StoreMatrixRegId := CurrentStoreMatrixRegId

    val LoadPcReg = if (EnableDifftest) Some(RegInit(0.U(64.W))) else None
    val StorePcReg = if (EnableDifftest) Some(RegInit(0.U(64.W))) else None

    val LoadCoreidReg = Option.when(EnableDifftest)(RegInit(0.U(8.W)))
    val StoreCoreidReg = Option.when(EnableDifftest)(RegInit(0.U(8.W)))

    if (EnableDifftest) {
        DifftestModule.addCppMacro("CONFIG_DIFF_AMU_C_WORDS_PER_BANK", AccMatrixRegEntryBitSize / 64)
        DifftestModule.addCppMacro("CONFIG_DIFF_AMU_C_REG_SIZE_BYTES", AccMatrixRegSize)

        val loadWriteAny = io.ToMatrixRegIO.WriteRequestToMatrixReg.BankAddr.map(_.valid).reduce(_||_)
        val loadFinishAny = io.ConfigInfo.LoadMicroTaskEndValid && io.ConfigInfo.LoadMicroTaskEndReady
        val storeFinishAny = io.ConfigInfo.StoreMicroTaskEndValid && io.ConfigInfo.StoreMicroTaskEndReady

        val probeWrites = MatrixRegWriteProbes.genWriteProbes(MatrixRegWriteProbes.cLoadHash, ports = 2)
        val difftestLoadFinish = probeWrites(0)
        difftestLoadFinish.coreid := LoadCoreidReg.get
        difftestLoadFinish.index := 2.U
        difftestLoadFinish.valid := loadWriteAny || loadFinishAny
        difftestLoadFinish.pc := LoadPcReg.get

        val eventWordsPerBank = difftestLoadFinish.data.length / AccMatrixRegNBanks
        val cMRegWordsPerBank = AccMatrixRegEntryBitSize / 64
        require(difftestLoadFinish.data.length % AccMatrixRegNBanks == 0, "DiffAmuWritebackEvent.data should divide by C bank count")
        require(AccMatrixRegEntryBitSize % 64 == 0, s"AccMatrixRegEntryBitSize must be 64-bit aligned, got $AccMatrixRegEntryBitSize")
        require(cMRegWordsPerBank <= eventWordsPerBank, s"DiffAmuWritebackEvent only supports up to $eventWordsPerBank words per C bank, got $cMRegWordsPerBank")
        difftestLoadFinish.bankValid := VecInit(io.ToMatrixRegIO.WriteRequestToMatrixReg.BankAddr.map(_.valid)).asUInt
        for (i <- 0 until AccMatrixRegNBanks) {
          difftestLoadFinish.bankAddr(i) := AccBlockLayout.remap(io.ToMatrixRegIO.WriteRequestToMatrixReg.BankAddr(i).bits, Tensor_MN / Matrix_MN)
          difftestLoadFinish.bankMask.get(i) := io.ToMatrixRegIO.WriteRequestToMatrixReg.ByteMask(i).bits
          for (w <- 0 until eventWordsPerBank) {
            if (w < cMRegWordsPerBank) {
              val lo = w * 64
              val hi = lo + 63
              difftestLoadFinish.data(i * eventWordsPerBank + w) := io.ToMatrixRegIO.WriteRequestToMatrixReg.Data(i).bits(hi, lo)
            } else {
              difftestLoadFinish.data(i * eventWordsPerBank + w) := 0.U(64.W)
            }
          }
        }
        difftestLoadFinish.finish := loadFinishAny

        val difftestLoadFinishLane1 = probeWrites(1)
        difftestLoadFinishLane1.coreid := difftestLoadFinish.coreid
        difftestLoadFinishLane1.index := 2.U
        difftestLoadFinishLane1.valid := io.ToMatrixRegIO.WriteRequestToMatrixReg.WriteRequest.map(_(1).BankAddr.valid).reduce(_ || _)
        difftestLoadFinishLane1.pc := LoadPcReg.get
        difftestLoadFinishLane1.bankValid := VecInit(
          io.ToMatrixRegIO.WriteRequestToMatrixReg.WriteRequest.map(_(1).BankAddr.valid)
        ).asUInt
        for (i <- 0 until AccMatrixRegNBanks) {
          val write = io.ToMatrixRegIO.WriteRequestToMatrixReg.WriteRequest(i)(1)
          difftestLoadFinishLane1.bankAddr(i) := AccBlockLayout.remap(write.BankAddr.bits, Tensor_MN / Matrix_MN)
          difftestLoadFinishLane1.bankMask.get(i) := write.ByteMask.bits
          for (w <- 0 until eventWordsPerBank) {
            if (w < cMRegWordsPerBank) {
              difftestLoadFinishLane1.data(i * eventWordsPerBank + w) := write.Data.bits(w * 64 + 63, w * 64)
            } else {
              difftestLoadFinishLane1.data(i * eventWordsPerBank + w) := 0.U(64.W)
            }
          }
        }
        difftestLoadFinishLane1.finish := false.B

        val difftestStoreFinish = CuteDifftest(new DiffAmuFinishEvent, delay = 0, dontCare = true)
        difftestStoreFinish.coreid := StoreCoreidReg.get
        difftestStoreFinish.index := 0.U
        difftestStoreFinish.valid := storeFinishAny
        difftestStoreFinish.pc := StorePcReg.get
    }

    val LoadMatrixRegTensor_M = RegInit(0.U(MatrixRegMaxTensorDimBitSize.W))
    val LoadMatrixRegTensor_N = RegInit(0.U(MatrixRegMaxTensorDimBitSize.W))
    val StoreMatrixRegTensor_M = RegInit(0.U(MatrixRegMaxTensorDimBitSize.W))
    val StoreMatrixRegTensor_N = RegInit(0.U(MatrixRegMaxTensorDimBitSize.W))

    // Memory-read state machine, including pipeline draining.
    val s_load_idle :: s_load_init :: s_load_working :: s_load_end :: Nil = Enum(4)
    val memoryload_state = RegInit(s_load_idle)
    val MemoryOrder_LoadConfig = RegInit(MemoryOrderType.OrderTypeUndef)

    // Memory-write state machine, including pipeline draining.
    val s_store_idle :: s_store_init :: s_store_working :: s_store_end :: Nil = Enum(4)
    val memorystore_state = RegInit(s_store_idle)

    val LoadTensorBlockBaseAddr = Reg(UInt(MMUAddrWidth.W))
    val StoreTensorBlockBaseAddr = Reg(UInt(MMUAddrWidth.W))

    val IsLoadConherent = RegInit(true.B)
    val IsStoreConherent = RegInit(true.B)
    val IsLoadTranspose = RegInit(false.B)
    val IsStoreTranspose = RegInit(false.B)

    val HasScarhpadRead = WireInit(false.B)
    val HasScarhpadWrite = WireInit(false.B)
    io.ToMatrixRegIO.LoadReadWriteRequest := Cat(0.U(1.W), Cat(HasScarhpadWrite,Cat(0.U(1.W),0.U(1.W))))
    io.ToMatrixRegIO.StoreReadWriteRequest := Cat(HasScarhpadRead, Cat(0.U(1.W),Cat(0.U(1.W),0.U(1.W))))

    val ApplicationTensor_C_Stride_M = RegInit(0.U(MMUAddrWidth.W))
    val ApplicationTensor_D_Stride_M = RegInit(0.U(MMUAddrWidth.W))
    val HasTail = RegInit(false.B)
    val TailByteMask = RegInit(0.U(log2Ceil(outsideDataWidthByte + 1).W))
    val N_Beat_Count = RegInit(0.U(MatrixRegMaxTensorDimBitSize.W))

    val Is_ZeroLoad = RegInit(false.B)
    val Is_FullLoad = RegInit(false.B)
    val Is_RepeatRowLoad = RegInit(false.B)
    val PrefetchTaskId = Option.when(EnableMatrixPrefetch)(RegInit(0.U(MatrixPrefetchTagCodec.taskIdWidth.W)))
    val PrefetchStream = Option.when(EnableMatrixPrefetch)(RegInit(MatrixPrefetchStream.none))
    val StoreTraceTag = Option.when(EnableMatrixPrefetch)(RegInit(0.U(MatrixPrefetchTagCodec.width.W)))

    val C_DataWidth = RegInit(0.U(ElementDataType.DataTypeBitWidth.W))
    val CLoadTaskStartCycle = RegInit(0.U(64.W))

    io.ConfigInfo.LoadMicroTaskReady := memoryload_state === s_load_idle
    io.ConfigInfo.StoreMicroTaskReady := memorystore_state === s_store_idle

    private val acceptLoad = ConfigInfo.LoadMicroTaskValid && ConfigInfo.LoadMicroTaskReady
    when(acceptLoad) {
        CLoadTaskStartCycle := io.DebugInfo.DebugTimeStampe
        CurrentLoadMatrixRegId := io.ConfigInfo.MatrixRegId
        when(io.ConfigInfo.LoadTaskInfo.Is_FullLoad &&
            io.ConfigInfo.MatrixRegTensor_M =/= 0.U && io.ConfigInfo.MatrixRegTensor_N =/= 0.U) {
            // TODO: Unaligned accesses need split memory transactions.
            assert(io.ConfigInfo.ApplicationTensor_C.BlockTensor_C_BaseVaddr % outsideDataWidthByte.U === 0.U)
            when(io.ConfigInfo.MatrixRegTensor_M > 1.U) {
                assert(io.ConfigInfo.ApplicationTensor_C.ApplicationTensor_C_Stride_M % outsideDataWidthByte.U === 0.U)
            }
        }
        LoadTensorBlockBaseAddr := io.ConfigInfo.ApplicationTensor_C.BlockTensor_C_BaseVaddr
        ApplicationTensor_C_Stride_M := io.ConfigInfo.ApplicationTensor_C.ApplicationTensor_C_Stride_M
        IsLoadTranspose := io.ConfigInfo.Is_Transpose
        IsLoadConherent := io.ConfigInfo.Conherent
        LoadMatrixRegTensor_M := io.ConfigInfo.MatrixRegTensor_M
        LoadMatrixRegTensor_N := io.ConfigInfo.MatrixRegTensor_N
        HasTail := io.ConfigInfo.ApplicationTensor_C.HasTail
        TailByteMask := io.ConfigInfo.ApplicationTensor_C.TailByteMask
        N_Beat_Count := io.ConfigInfo.ApplicationTensor_C.N_Beat_Count

        Is_ZeroLoad := io.ConfigInfo.LoadTaskInfo.Is_ZeroLoad
        Is_FullLoad := io.ConfigInfo.LoadTaskInfo.Is_FullLoad
        Is_RepeatRowLoad := io.ConfigInfo.LoadTaskInfo.Is_RepeatRowLoad
        PrefetchTaskId.zip(io.ConfigInfo.PrefetchTaskId).foreach { case (to, from) => to := from }
        PrefetchStream.zip(io.ConfigInfo.PrefetchStream).foreach { case (to, from) => to := from }
        val peDataType = new FReducePEDataType
        C_DataWidth := peDataType.CdataByteWidth(io.ConfigInfo.ApplicationTensor_C.dataType)
        memoryload_state := s_load_init

        if (EnableDifftest) {
            LoadPcReg.get := io.ConfigInfo.pc.get
            LoadCoreidReg.get := io.ConfigInfo.coreid.get
        }
    }

    when(io.ConfigInfo.StoreMicroTaskValid && io.ConfigInfo.StoreMicroTaskReady) {
        CurrentStoreMatrixRegId := io.ConfigInfo.MatrixRegId
        StoreTensorBlockBaseAddr := io.ConfigInfo.ApplicationTensor_D.BlockTensor_D_BaseVaddr
        IsStoreConherent := io.ConfigInfo.Conherent
        ApplicationTensor_D_Stride_M := io.ConfigInfo.ApplicationTensor_D.ApplicationTensor_D_Stride_M
        IsStoreTranspose := io.ConfigInfo.Is_Transpose
        StoreMatrixRegTensor_M := io.ConfigInfo.MatrixRegTensor_M
        StoreMatrixRegTensor_N := io.ConfigInfo.MatrixRegTensor_N
        StoreTraceTag.zip(io.ConfigInfo.StoreTraceTag).foreach { case (to, from) => to := from }
        memorystore_state := s_store_init

        if (EnableDifftest) {
            StorePcReg.get := io.ConfigInfo.pc.get
            StoreCoreidReg.get := io.ConfigInfo.coreid.get
        }
    }

    assert(!(io.ConfigInfo.LoadMicroTaskValid && io.ConfigInfo.StoreMicroTaskValid),
      "MultiChannelAccMemory: split channels share one config payload, load/store valid cannot be high together")



    // Design note: contiguous tensor virtual ranges would be the responsibility of the OS and compiler.

    // Reorder accumulator data before writing it to memory.
    // Likewise, reorder memory data before writing it into the scratchpad.


    // Design alternative: release consumed data early to reduce storage, at the cost of more SRAM ports instead of double buffering.
    // LLC transfer bandwidth is matched to the per-bank entry size.

    // Read the accumulator data through LLC, where it is expected to be cached.
    // Initialize registers in s_load_init.
    // Issue and receive data in s_load_working.
    // Complete the transfer in s_load_end.
    val TotalLoadSize = RegInit(0.U((log2Ceil(Tensor_MN*Tensor_MN)).W)) // Completed memory beats for full load, register writes for zero load.
    val TotalRequestSize = Seq.fill(AccMatrixRegNBanks){RegInit(0.U((log2Ceil(Tensor_MN*Tensor_MN)).W))} // Total number of memory requests issued.
    val CurrentLoaded_BlockTensor_M_Iter = Seq.fill(AccMatrixRegNBanks){RegInit(0.U(MatrixRegMaxTensorDimBitSize.W))}
    val CurrentLoaded_BlockTensor_N_Iter = Seq.fill(AccMatrixRegNBanks){RegInit(0.U(MatrixRegMaxTensorDimBitSize.W))}
    val CLoadTotalFired = RegInit(0.U((log2Ceil(Tensor_MN * Tensor_MN * 2).max(1)).W))
    val CLoadPerfectBatches = RegInit(0.U((log2Ceil(Tensor_MN * Tensor_MN).max(1)).W))
    val CLoadPerfectRequests = RegInit(0.U((log2Ceil(Tensor_MN * Tensor_MN * 2).max(1)).W))
    val CLoadFireVec = WireInit(VecInit(Seq.fill(AccMatrixRegNBanks)(false.B)))
    private val delayedLoadFire = Option.when(FramedMemoryIssue) {
        val fire = RegInit(0.U(AccMatrixRegNBanks.W))
        fire := CLoadFireVec.asUInt
        fire
    }
    for (fire <- delayedLoadFire) {
        when(fire.orR) {
            CLoadTotalFired := CLoadTotalFired + PopCount(fire)
        }
        when(fire.andR) {
            CLoadPerfectBatches := CLoadPerfectBatches + 1.U
            CLoadPerfectRequests := CLoadPerfectRequests + AccMatrixRegNBanks.U
        }
    }
    val CLoadPerfectBatch = WireInit(false.B)
    val CLoadRetainedValid = RegInit(VecInit(Seq.fill(AccMatrixRegNBanks)(false.B)))
    val CLoadSeedPointer = RegInit(0.U(log2Ceil(AccMatrixRegNBanks max 2).W))
    // The C response queues are per register bank and accept out-of-order
    // responses.  Keep an issued bitmap per lane instead of deriving progress
    // from a single head iterator.  The combinational reducer only looks at a
    // bounded four-entry window; a retained entry is immutable until fire.
    val CScoreboardDepth = Tensor_MN * 8
    val CScoreboardIndexWidth = log2Ceil(CScoreboardDepth max 2)
    val CLoadIssued = Seq.fill(AccMatrixRegNBanks) {
        RegInit(VecInit(Seq.fill(CScoreboardDepth)(false.B)))
    }
    val CLoadRetainedIndex = Seq.fill(AccMatrixRegNBanks) {
        RegInit(0.U(CScoreboardIndexWidth.W))
    }
    val CLoadWindowBase = Seq.fill(AccMatrixRegNBanks) {
        RegInit(0.U(CScoreboardIndexWidth.W))
    }

    io.perfProbe.loadTotalFired := CLoadTotalFired
    io.perfProbe.loadPerfectBatches := CLoadPerfectBatches
    io.perfProbe.loadPerfectRequests := CLoadPerfectRequests
    io.perfProbe.loadPerfectBatch := CLoadPerfectBatch

    // Map each in-flight source ID to its register bank and address.
    // This is a register table indexed by source ID.

    val MaxRequestIter = RegInit(0.U((log2Ceil(Tensor_MN*Tensor_MN)).W))

    private val fillQueueMetaWidth = AccLoadSourceIdAddrWidth + 1
    private def fillQueue(width: Int, name: String): QueueIO[UInt] = {
        if (FramedMemoryIssue && AccLoader0FillQueueDepth == 2) {
            Module(new MemoryHeadQueue(UInt(width.W))).suggestName(name).io
        } else {
            Module(new Queue(UInt(width.W), AccLoader0FillQueueDepth, pipe = !FramedMemoryIssue))
                .suggestName(name).io
        }
    }
    val fillDataQueues = Seq.tabulate(AccMatrixRegNBanks)(bank =>
        fillQueue(outsideDataWidth, s"accLoader0_bank${bank}_fill_data_queue"))
    val fillMetaQueues = Seq.tabulate(AccMatrixRegNBanks)(bank =>
        fillQueue(fillQueueMetaWidth, s"accLoader0_bank${bank}_fill_meta_queue"))
    private val fillEnabled = Option.when(FramedMemoryIssue)(
        RegInit(VecInit(Seq.fill(AccMatrixRegNBanks)(false.B))))
    // init fill queue input ports
    for (i <- 0 until AccMatrixRegNBanks) {
        fillDataQueues(i).enq.valid := false.B
        val incoming = io.LoadLocalMMUIO.Response(i).bits
        val incomingId = decodeAccLoadSourceId(incoming.ReseponseSourceID)
        fillDataQueues(i).enq.bits := (if (FramedMemoryIssue) incoming.ReseponseData else 0.U)
        fillDataQueues(i).deq.ready := false.B
        fillMetaQueues(i).enq.valid := false.B
        fillMetaQueues(i).enq.bits := (if (FramedMemoryIssue)
            Cat(incomingId.MatrixRegisTail, incomingId.MatrixRegAddr) else 0.U)
        fillMetaQueues(i).deq.ready := false.B
        if (FramedMemoryIssue) {
            val response = io.LoadLocalMMUIO.Response(i)
            val enabled = fillEnabled.get(i)
            response.ready := enabled && fillDataQueues(i).enq.ready && fillMetaQueues(i).enq.ready
            fillDataQueues(i).enq.valid := enabled && response.valid
            fillMetaQueues(i).enq.valid := enabled && response.valid
            assert(response.fire === fillDataQueues(i).enq.fire)
            when(response.fire) {
                assert(memoryload_state === s_load_working && Is_FullLoad,
                    "CML response requires an active full-load task")
                assert(incomingId.MatrixRegBankId === i.U,
                    "CML response bank differs from its fill queue")
            }
        }

        assert(
            fillDataQueues(i).enq.ready === fillMetaQueues(i).enq.ready,
            s"CML bank $i fill enqueue queues diverged"
        )
        assert(
            fillDataQueues(i).deq.valid === fillMetaQueues(i).deq.valid,
            s"CML bank $i fill dequeue queues diverged"
        )
        assert(fillDataQueues(i).enq.fire === fillMetaQueues(i).enq.fire)
        assert(fillDataQueues(i).deq.fire === fillMetaQueues(i).deq.fire)
    }

    val MAX_Fill_Times = outsideDataWidthByte/AccMatrixRegEntryByteSize

    val Repeat_Fill_Is_Working = RegInit(false.B)// Whether a repeated fill is active.
    val Repeat_Fill_Times = RegInit(0.U(log2Ceil(Tensor_MN).W))// Number of times this data must be written back.
    val Repeat_Fill_Group_Times = RegInit(0.U(log2Ceil(outsideDataWidthByte/AccMatrixRegEntryByteSize).W))// Number of times this data must be written back.
    val Repeat_Fill_Table_Index = RegInit(0.U(log2Ceil(AccLoader0ReadFromMemoryFIFODepth).W))// Index of this response in the fill FIFO.
    val Repeat_Fill_Request_Infight = RegInit(0.U(log2Ceil(AccLoader0ReadFromMemoryFIFODepth).W))// Track in-flight requests so their multi-cycle fills cannot overrun the available entries.

    io.LoadLocalMMUIO.Request.foreach(_.valid := false.B)
    io.StoreLocalMMUIO.Request.foreach(_.valid := false.B)

    private class CLoadBatch extends Bundle {
        val valid = UInt(AccMatrixRegNBanks.W)
        val address = Vec(AccMatrixRegNBanks, UInt(MMUAddrWidth.W))
        val id = Vec(AccMatrixRegNBanks, UInt((AccLoadSourceIdTailOffset + 1).W))
    }

    private val cLoadPlan = Option.when(FramedMemoryIssue) {
        require(AccMatrixRegNBanks == 8 && L2NBanks == 8 && outsideDataWidthByte == 64)
        require(AccLoader0BridgeResponseChannelCount == AccMatrixRegNBanks)
        Module(new MemoryHeadQueue(new CLoadBatch))
    }
    private val planFires = Option.when(FramedMemoryIssue)(Wire(Vec(AccMatrixRegNBanks, Bool())))
    private val cLoadDescriptorValid = Option.when(FramedMemoryIssue)(RegInit(false.B))

    for (plan <- cLoadPlan) {
        val seedOffsets = Reg(Vec(8, UInt(MMUAddrWidth.W)))
        val rowStep = Reg(UInt(MMUAddrWidth.W))
        val beatAddresses = Seq.fill(8)(new SplitBeatAddress(MMUAddrWidth))
        val fallbackGroupDelta = Reg(UInt(MMUAddrWidth.W))
        val templateGroupDelta = Reg(Vec(8, UInt(MMUAddrWidth.W)))
        val templateDelta = Reg(Vec(8, UInt(MMUAddrWidth.W)))
        def templateOffset(phase: Int, bank: Int): UInt = {
            val beats = AccLoadPerfectBatchSelector.beatLut
            val next = (phase + 1) % beats.size
            val delta = BigInt((beats(next)(bank) - beats(phase)(bank)) * outsideDataWidthByte)
            (delta & ((BigInt(1) << MMUAddrWidth) - 1)).U(MMUAddrWidth.W)
        }
        when(acceptLoad) {
            val stride = ConfigInfo.ApplicationTensor_C.ApplicationTensor_C_Stride_M
            rowStep := stride << 3
            for (bank <- 0 until 8) {
                seedOffsets(bank) := (bank match {
                    case 0 => 0.U
                    case 1 => stride
                    case 2 => stride << 1
                    case 3 => MemoryAddressAdd(stride, stride << 1)
                    case 4 => stride << 2
                    case 5 => MemoryAddressAdd(stride, stride << 2)
                    case 6 => MemoryAddressAdd(stride << 1, stride << 2)
                    case 7 => MemoryAddressAdd.subtract((stride << 3)(MMUAddrWidth - 1, 0), stride)
                })
            }
        }
        val init = RegNext(acceptLoad, false.B)
        val producing = RegInit(false.B)
        val seedNextRow = RegNext(init, false.B)
        when(seedNextRow) {
            producing := Is_FullLoad && N_Beat_Count =/= 0.U
            fallbackGroupDelta := MemoryAddressAdd.subtract(rowStep,
                (N_Beat_Count - 1.U) << log2Ceil(outsideDataWidthByte))
            for (bank <- 0 until 8) {
                templateGroupDelta(bank) := MemoryAddressAdd(rowStep, templateOffset(7, bank))
            }
        }
        when(memoryload_state === s_load_end) { producing := false.B }

        val phase = RegInit(0.U(3.W))
        val phaseBeat = Reg(Vec(8, UInt(3.W)))
        val useTemplate = Reg(Bool())
        val beforeLastBeat = Reg(UInt(MatrixRegMaxTensorDimBitSize.W))
        val singleBeat = Reg(Bool())
        val searchMask = RegInit("hff".U(8.W))
        val served = RegInit(0.U(8.W))
        val pending = plan.io.deq.bits.valid & ~served
        val fires = CLoadFireVec.asUInt

        planFires.get := VecInit((0 until 8).map(lane => plan.io.deq.valid && pending(lane)))
        plan.io.deq.ready := (pending & ~fires) === 0.U
        when(plan.io.deq.valid) {
            served := Mux(plan.io.deq.fire, 0.U, served | fires)
            assert((fires & ~pending) === 0.U, "CLoad fired a consumed batch lane")
        }
        val baseBank = IdealL2Banking.bankOf(LoadTensorBlockBaseAddr, 8)
        val strideBank = IdealL2Banking.bankOf(ApplicationTensor_C_Stride_M, 8)
        val aligned = !LoadTensorBlockBaseAddr(5, 0).orR && !ApplicationTensor_C_Stride_M(5, 0).orR
        val alignedTemplate = aligned && N_Beat_Count === 8.U &&
            VecInit(AccLoadPerfectBatchSelector.compatibleTemplates.map(_.B))(Cat(strideBank, baseBank))
        when(init) {
            assert(plan.io.count === 0.U && served === 0.U && !cLoadDescriptorValid.get)
            useTemplate := alignedTemplate
            phase := 0.U
            beforeLastBeat := N_Beat_Count - 2.U
            singleBeat := N_Beat_Count === 1.U
            searchMask := "hff".U
            phaseBeat := VecInit(AccLoadPerfectBatchSelector.beatLut.head.map(_.U(3.W)))
            for (bank <- 0 until 8) templateDelta(bank) := templateOffset(0, bank)
        }

        val eligible = RegInit(VecInit(Seq.fill(8)(false.B)))
        val preferred = eligible.asUInt & searchMask
        val fallback = Mux(preferred.orR, PriorityEncoderOH(preferred), PriorityEncoderOH(eligible.asUInt))
        val mask = Mux(useTemplate, eligible.asUInt, fallback)
        val descriptorValid = cLoadDescriptorValid.get
        val descriptorReady = !descriptorValid || plan.io.enq.ready
        val produce = producing && eligible.asUInt.orR && descriptorReady
        val descriptorMask = RegEnable(mask, produce)
        plan.io.enq.valid := descriptorValid
        plan.io.enq.bits.valid := descriptorMask
        when(descriptorReady) { descriptorValid := produce }
        when(produce) {
            assert(mask.orR)
            assert(useTemplate || PopCount(mask) === 1.U)
            when(useTemplate) {
                val next = phase + 1.U
                phase := next
                for (bank <- 0 until 8) {
                    phaseBeat(bank) := VecInit(AccLoadPerfectBatchSelector.beatLut.map(_(bank).U(3.W)))(next)
                    templateDelta(bank) := VecInit((0 until 7).map(templateOffset(_, bank)) :+
                        templateGroupDelta(bank))(next)
                }
            }.otherwise {
                searchMask := VecInit((0 until 8).map(bank =>
                    if (bank == 0) false.B else fallback(bank - 1, 0).orR)).asUInt
            }
        }

        for (bank <- 0 until 8) {
            val beat = Mux(useTemplate, phaseBeat(bank), CurrentLoaded_BlockTensor_N_Iter(bank))
            val group = CurrentLoaded_BlockTensor_M_Iter(bank)
            val capture = produce && mask(bank)
            val fallbackLast = Reg(Bool())
            val last = Mux(useTemplate, phase.andR, fallbackLast)
            val tail = HasTail && Mux(useTemplate, phaseBeat(bank).andR, fallbackLast)
            val chunk = beat << log2Ceil(MAX_Fill_Times)
            val blockCols = (Tensor_MN / Matrix_MN).U
            val offset = Mux(IsLoadTranspose, chunk * blockCols + group, group * blockCols + chunk)
            val beatOffset = (beat << log2Ceil(outsideDataWidthByte)).pad(MMUAddrWidth)
            val address = beatAddresses(bank).address
            val capturedAddress = RegEnable(address, capture)
            val capturedId = RegEnable(encodeAccLoadSourceId(bank.U(3.W), offset.pad(AccLoadSourceIdAddrWidth), tail), capture)
            plan.io.enq.bits.address(bank) := capturedAddress
            plan.io.enq.bits.id(bank) := capturedId

            when(init) {
                val firstRowBase = MemoryAddressAdd(LoadTensorBlockBaseAddr, seedOffsets(bank))
                val firstBeat = Mux(alignedTemplate, AccLoadPerfectBatchSelector.beatLut.head(bank).U, 0.U)
                beatAddresses(bank).initialize(firstRowBase, firstBeat << log2Ceil(outsideDataWidthByte))
                eligible(bank) := bank.U < LoadMatrixRegTensor_M && N_Beat_Count =/= 0.U
                fallbackLast := N_Beat_Count === 1.U
            }
            when(capture) {
                val row = Cat(group, bank.U(3.W))
                val expectedAddress = LoadTensorBlockBaseAddr + row * ApplicationTensor_C_Stride_M + beatOffset
                assert(address === expectedAddress(MMUAddrWidth - 1, 0))
                assert(tail === (HasTail && beat === N_Beat_Count - 1.U))
                beatAddresses(bank).advance(Mux(useTemplate, templateDelta(bank),
                    Mux(last, fallbackGroupDelta, outsideDataWidthByte.U)))
                when(last) {
                    CurrentLoaded_BlockTensor_M_Iter(bank) := group + 1.U
                    CurrentLoaded_BlockTensor_N_Iter(bank) := 0.U
                    eligible(bank) := row +& 8.U < LoadMatrixRegTensor_M
                    fallbackLast := singleBeat
                }.elsewhen(!useTemplate) {
                    CurrentLoaded_BlockTensor_N_Iter(bank) := beat + 1.U
                    fallbackLast := beat === beforeLastBeat
                }
            }
            when(producing) {
                val row = Cat(group, bank.U(3.W))
                assert(eligible(bank) === (row < LoadMatrixRegTensor_M &&
                    CurrentLoaded_BlockTensor_N_Iter(bank) < N_Beat_Count))
            }
        }

        val descriptorStalled = descriptorValid && !plan.io.enq.ready
        val heldDescriptor = RegEnable(plan.io.enq.bits, descriptorStalled)
        when(RegNext(descriptorStalled, false.B)) {
            assert(descriptorValid && descriptorMask === heldDescriptor.valid)
            for (bank <- 0 until 8) {
                when(descriptorMask(bank)) {
                    assert(plan.io.enq.bits.address(bank) === heldDescriptor.address(bank))
                    assert(plan.io.enq.bits.id(bank) === heldDescriptor.id(bank))
                }
            }
        }

        val banks = plan.io.deq.bits.address.map(IdealL2Banking.bankOf(_, 8))
        val destinations = (0 until 8).map(_.U(3.W))
        val conflicts = OmegaTopology.routeConflicts(banks, destinations, 8)
        for (i <- 0 until 8; j <- 0 until i) {
            when(plan.io.deq.valid && pending(i) && pending(j)) {
                assert(!conflicts(i)(j), "CLoad planned conflicting Omega routes")
            }
        }
    }

    private def connectCLoadReadFields(bits: MMURequestIO): Unit = {
        bits.RequestConherent := IsLoadConherent
        bits.RequestType_isWrite := false.B
        bits.UseAllocatedSourceID := false.B
        bits.MatrixPrefetchTag.foreach { tag =>
          tag := MatrixPrefetchTagCodec.encode(
            true.B,
            PrefetchStream.get,
            PrefetchTaskId.get
          )
        }
        bits.RequestMask := Fill(MMUMaskWidth, 1.U(1.W))
    }

    for (plan <- cLoadPlan; bank <- 0 until AccMatrixRegNBanks) {
        val request = io.LoadLocalMMUIO.Request(bank)
        request.valid := planFires.get(bank)
        request.bits.RequestAddr := plan.io.deq.bits.address(bank)
        request.bits.RequestSourceID := plan.io.deq.bits.id(bank)
        connectCLoadReadFields(request.bits)
        CLoadFireVec(bank) := request.fire
        when(request.valid) { assert(memoryload_state === s_load_working && Is_FullLoad) }
    }

    when(memoryload_state === s_load_init){
        fillEnabled.foreach(_.foreach(_ := Is_FullLoad))
        memoryload_state := s_load_working
        TotalLoadSize := 0.U
        TotalRequestSize.foreach(_ := 0.U)
        CurrentLoaded_BlockTensor_M_Iter.foreach(_ := 0.U)
        CurrentLoaded_BlockTensor_N_Iter.foreach(_ := 0.U)
        CLoadTotalFired := 0.U
        CLoadPerfectBatches := 0.U
        CLoadPerfectRequests := 0.U
        CLoadRetainedValid.foreach(_ := false.B)
        CLoadIssued.foreach(_.foreach(_ := false.B))
        CLoadRetainedIndex.foreach(_ := 0.U)
        CLoadWindowBase.foreach(_ := 0.U)
        CLoadSeedPointer := 0.U
        MaxRequestIter := Mux(LoadMatrixRegTensor_N === 0.U, 0.U, LoadMatrixRegTensor_M * N_Beat_Count) // Total number of memory requests to issue.
        Repeat_Fill_Times := 0.U
        Repeat_Fill_Group_Times := 0.U
        Repeat_Fill_Request_Infight := 0.U
        Repeat_Fill_Is_Working := false.B
    }.elsewhen(memoryload_state === s_load_working){
        // Select the access traversal from MemoryOrder.
        // A ready request is accepted by LocalMMU, allowing the next request to proceed.
        // Address products can be computed earlier if multiplication timing becomes critical.
        // TODO: Account for address-generation cost when defining MemoryOrderType block traversal; address concatenation may avoid multipliers.
        // Track the state of data stored in the register.

        // Data layout in the accumulator register.
        // N precedes M; each item is one full-precision 4-byte element, unlike TR load slices.
        // N 0 1 2 3 4 5 6 7     AccMatrixRegData layout
        // M                               {bank  [0] [1]     [2] [3] }
        // 0   0 1 2 3 4 5 6 7   |addr    0 |    0123 89ab   ghij opgr
        // 1   8 9 a b c d e f   |        1 |    4567 cdef   klmn stuv
        // 2   g h i j k l m n   |        2 |    wxyz !...   @... #...
        // 3   o p g r s t u v   |        3 |    .... ....   .... ....
        // 4   w x y z .......   |        4 |    .... ....   .... ....
        // 5   !..............   |        5 |    .... ....   .... ....
        // 6   @..............   |        6 |    .... ....   .... ....
        // 7   #..............   |        7 |    .... ....   .... ....
        // 8   $..............   | ....................................

        // Vector access order.
        // 01,89,gh,op,23,ab,ij,gr,45,cd,kl,st,67,ef,mn,uv: distribute fills across banks.
        // N 0 1 2 3 4 5 6 7     AccMatrixRegData layout
        // M                               {bank  [0] [1]     [2] [3] }
        // 0   0 1 2 3 4 5 6 7   |addr    0 |      0   8       g   o
        // 1   8 9 a b c d e f   |        1 |      1   9       h   p
        // 2   g h i j k l m n   |        2 |      2   a       i   q
        // 3   o p g r s t u v   |        3 |    .... .... .... .... ....
        // 4   w x y z .......   |        4 |    .... ....   .... ....
        // 5   !..............   |        5 |    .... ....   .... ....
        // 6   @..............   |        6 |    .... ....   .... ....
        // 7   #..............   |        7 |    .... ....   .... ....
        // 8   $..............   | ....................................
        //

        when(Is_FullLoad)
        {
            val tailTaskMask = UIntToOH(TailByteMask, outsideDataWidthByte + 1).asUInt - 1.U(outsideDataWidthByte.W)
            val fullTaskMask = Fill(outsideDataWidthByte, true.B)
            if (!FramedMemoryIssue) {
                val candidateValid = Wire(Vec(AccMatrixRegNBanks, Bool()))
                val candidateAddress = Wire(Vec(AccMatrixRegNBanks, UInt(MMUAddrWidth.W)))
                val candidateDestination = Wire(Vec(AccMatrixRegNBanks, UInt(log2Ceil(AccMatrixRegNBanks max 2).W)))
                val candidateIndex = Wire(Vec(AccMatrixRegNBanks, UInt(CScoreboardIndexWidth.W)))
                val candidateBeat = Wire(Vec(AccMatrixRegNBanks, UInt(MatrixRegMaxTensorDimBitSize.W)))
                val candidateGroup = Wire(Vec(AccMatrixRegNBanks, UInt(MatrixRegMaxTensorDimBitSize.W)))
                val usePerfectBatchOrder = (AccMatrixRegNBanks == 8).B && N_Beat_Count === 8.U && LoadMatrixRegTensor_M % AccMatrixRegNBanks.U === 0.U
                // Eight legal Omega templates form an 8-cycle.  For the zames
                // stride, each lane visits every beat exactly once while every
                // cycle is a legal permutation.  The bitmap still guards replay
                // and makes the mechanism safe when ready is asymmetric.
                for (bank <- 0 until AccMatrixRegNBanks) {
                    val cycle = CLoadWindowBase(bank)(2, 0)
                    val beat = VecInit(AccLoadPerfectBatchSelector.beatLut.map(row => row(bank % 8).U(3.W)))(cycle)
                    val group = CLoadWindowBase(bank) >> 3
                    val generatedIndex = (group << 3) + beat
                    candidateIndex(bank) := Mux(CLoadRetainedValid(bank), CLoadRetainedIndex(bank), generatedIndex)
                    val idx = candidateIndex(bank)
                    val perfectBeat = idx(2, 0)
                    val perfectGroup = idx >> 3
                    val fallbackBeat = CurrentLoaded_BlockTensor_N_Iter(bank)
                    val fallbackGroup = CurrentLoaded_BlockTensor_M_Iter(bank)
                    candidateBeat(bank) := Mux(usePerfectBatchOrder, perfectBeat, fallbackBeat)
                    candidateGroup(bank) := Mux(usePerfectBatchOrder, perfectGroup, fallbackGroup)
                    val row = candidateGroup(bank) * AccMatrixRegNBanks.U + bank.U
                    val perfectValid = (idx < (LoadMatrixRegTensor_M * N_Beat_Count / AccMatrixRegNBanks.U)) &&
                      !CLoadIssued(bank)(idx)
                    val fallbackValid = LoadMatrixRegTensor_N =/= 0.U && row < LoadMatrixRegTensor_M && fallbackBeat < N_Beat_Count
                    candidateValid(bank) := Mux(usePerfectBatchOrder, perfectValid, fallbackValid)
                    candidateAddress(bank) := LoadTensorBlockBaseAddr +
                      row * ApplicationTensor_C_Stride_M +
                      (candidateBeat(bank) << log2Ceil(outsideDataWidthByte))
                    candidateDestination(bank) := bank.U
                    when(usePerfectBatchOrder && CLoadRetainedValid(bank)) {
                        assert(candidateValid(bank), s"accMemory retained lane $bank lost its legal candidate")
                    }
                }
                val selectedMask = AccLoadPerfectBatchSelector.select(
                  candidateValid,
                  candidateAddress,
                  candidateDestination,
                  CLoadRetainedValid,
                  CLoadSeedPointer,
                  L2NBanks)
                for (bank <- 0 until AccMatrixRegNBanks) {
                    val ReadRequest = io.LoadLocalMMUIO.Request(bank)
                    val TotalRequestSizeBank = TotalRequestSize(bank)
                    ReadRequest.bits.RequestAddr := candidateAddress(bank)

                    val csourceId = Wire(new AccLoadSourceId)
                    csourceId.MatrixRegBankId := bank.U
                    val chunk = candidateBeat(bank) << log2Ceil(MAX_Fill_Times)
                    csourceId.MatrixRegAddr := Mux(IsLoadTranspose,
                        chunk * (Tensor_MN / Matrix_MN).U + candidateGroup(bank),
                        candidateGroup(bank) * (Tensor_MN / Matrix_MN).U + chunk)
                    csourceId.MatrixRegisTail := HasTail && (candidateBeat(bank) === (N_Beat_Count - 1.U))

                    ReadRequest.valid := candidateValid(bank) && selectedMask(bank)
                    ReadRequest.bits.RequestConherent := IsLoadConherent
                    ReadRequest.bits.RequestSourceID := encodeAccLoadSourceId(csourceId.MatrixRegBankId, csourceId.MatrixRegAddr, csourceId.MatrixRegisTail)
                    ReadRequest.bits.RequestType_isWrite := false.B
                    ReadRequest.bits.UseAllocatedSourceID := false.B
                    ReadRequest.bits.MatrixPrefetchTag.foreach { tag =>
                      tag := MatrixPrefetchTagCodec.encode(
                        true.B,
                        PrefetchStream.get,
                        PrefetchTaskId.get
                      )
                    }
                    ReadRequest.bits.RequestMask := Fill(MMUMaskWidth, 1.U(1.W))
                    CLoadFireVec(bank) := ReadRequest.fire

                    when(ReadRequest.fire) {
                        CLoadRetainedValid(bank) := false.B
                        when(usePerfectBatchOrder) {
                            CLoadIssued(bank)(candidateIndex(bank)) := true.B
                            CLoadWindowBase(bank) := CLoadWindowBase(bank) + 1.U
                        }.otherwise {
                            when(CurrentLoaded_BlockTensor_N_Iter(bank) === (N_Beat_Count - 1.U)) {
                                CurrentLoaded_BlockTensor_N_Iter(bank) := 0.U
                                CurrentLoaded_BlockTensor_M_Iter(bank) := CurrentLoaded_BlockTensor_M_Iter(bank) + 1.U
                            }.otherwise {
                                CurrentLoaded_BlockTensor_N_Iter(bank) := CurrentLoaded_BlockTensor_N_Iter(bank) + 1.U
                            }
                        }
                    }.elsewhen(ReadRequest.valid && !ReadRequest.ready) {
                        CLoadRetainedValid(bank) := true.B
                        when(usePerfectBatchOrder) {
                            CLoadRetainedIndex(bank) := candidateIndex(bank)
                        }
                    }

                    when(ReadRequest.fire){
                        assert(decodeAccLoadSourceId(ReadRequest.bits.RequestSourceID).MatrixRegBankId === bank.U,
                            s"accMemory channel $bank fired a request owned by another C register bank")
                        val cycle = io.DebugInfo.DebugTimeStampe


                        // Data is 256-bit aligned; partial Tensor_M and Tensor_K boundaries require separate handling.
                        when(TotalRequestSizeBank === MaxRequestIter){
                            //assert!
                            //error!
                        }.otherwise{
                            TotalRequestSizeBank := TotalRequestSizeBank + 1.U
                        }
                    }

                    val requestStalled = ReadRequest.valid && !ReadRequest.ready
                    when(RegNext(requestStalled, false.B)) {
                        assert(ReadRequest.valid,
                            s"accMemory channel $bank dropped a stalled request")
                        assert(ReadRequest.bits === RegEnable(ReadRequest.bits, requestStalled),
                            s"accMemory channel $bank changed a stalled request payload")
                    }


                    // The response router guarantees that channel bank's response targets the same register bank,
                    // so it can be enqueued directly into fillQueues(bank).
                    val resp = io.LoadLocalMMUIO.Response(bank)
                    val respSourceID = decodeAccLoadSourceId(resp.bits.ReseponseSourceID)
                    val MatrixRegBankId = respSourceID.MatrixRegBankId
                    val MatrixRegAddr = respSourceID.MatrixRegAddr
                    val ResponseData = resp.bits.ReseponseData

                    val fillDataQ = fillDataQueues(bank)
                    val fillMetaQ = fillMetaQueues(bank)
                    resp.ready := fillDataQ.enq.ready && fillMetaQ.enq.ready
                    fillDataQ.enq.valid := resp.valid
                    fillDataQ.enq.bits := ResponseData
                    fillMetaQ.enq.valid := resp.valid
                    fillMetaQ.enq.bits := Cat(respSourceID.MatrixRegisTail, MatrixRegAddr)

                    when(resp.fire){
                        assert(MatrixRegBankId === bank.U,
                            cf"AccMemoryLegacy: response bankId mismatch on channel $bank, expected $bank but got $MatrixRegBankId. Router may be missing.")

                    }
                }

                val firedBanks = CLoadFireVec.zipWithIndex.map { case (fired, bank) =>
                    Mux(fired, IdealL2Banking.bankOf(io.LoadLocalMMUIO.Request(bank).bits.RequestAddr, L2NBanks), 0.U)
                }
                val firedValid = CLoadFireVec
                val distinctBanks = (0 until AccMatrixRegNBanks).flatMap { i =>
                    ((i + 1) until AccMatrixRegNBanks).map { j =>
                        !firedValid(i) || !firedValid(j) || firedBanks(i) =/= firedBanks(j)
                    }
                }.reduceOption(_ && _).getOrElse(true.B)
                val firedByBank = Wire(Vec(AccMatrixRegNBanks, Bool()))
                val destinationByBank = Wire(Vec(AccMatrixRegNBanks, UInt(log2Ceil(AccMatrixRegNBanks max 2).W)))
                for (sourceBank <- 0 until AccMatrixRegNBanks) {
                    val bankMatches = (0 until AccMatrixRegNBanks).map { lane =>
                        firedValid(lane) && firedBanks(lane) === sourceBank.U
                    }
                    firedByBank(sourceBank) := bankMatches.reduce(_ || _)
                    destinationByBank(sourceBank) := Mux1H(bankMatches, candidateDestination)
                }
                val survivors = OmegaTopology.survivorMask(firedByBank, destinationByBank)
                CLoadPerfectBatch := usePerfectBatchOrder && CLoadFireVec.asUInt.andR && distinctBanks &&
                    (survivors === firedByBank.asUInt)
                for (i <- 0 until AccMatrixRegNBanks; j <- (i + 1) until AccMatrixRegNBanks) {
                    assert(!(CLoadFireVec(i) && CLoadFireVec(j) &&
                        io.LoadLocalMMUIO.Request(i).bits.RequestSourceID ===
                          io.LoadLocalMMUIO.Request(j).bits.RequestSourceID),
                      s"accMemory fired duplicate source IDs on channels $i and $j")
                }
                assert(!CLoadPerfectBatch ||
                    (CLoadFireVec.asUInt.andR && distinctBanks && survivors === firedByBank.asUInt),
                  "accMemory perfect-batch classification disagrees with the exact route predicates")
                when(CLoadFireVec.asUInt.orR) {
                    CLoadSeedPointer := CLoadSeedPointer + 1.U
                    CLoadTotalFired := CLoadTotalFired + PopCount(CLoadFireVec)
                    when(CLoadPerfectBatch) {
                        CLoadPerfectBatches := CLoadPerfectBatches + 1.U
                        CLoadPerfectRequests := CLoadPerfectRequests + AccMatrixRegNBanks.U

                    }
                }

            } else {
                CLoadPerfectBatch := CLoadFireVec.asUInt.andR
            }

            // The fill queues hold responses in both layouts.
            HasScarhpadWrite := fillDataQueues.map(_.deq.valid).reduce(_ || _)

            val banks = AccMatrixRegNBanks
            val fragments = MAX_Fill_Times
            val lanes = 2 min fragments
            val phase = Seq.fill(banks)(RegInit(0.U((log2Ceil(fragments) max 1).W)))
            val valid = VecInit(fillDataQueues.map(_.deq.valid))
            val first = VecInit(fillMetaQueues.map(_.deq.bits(AccLoadSourceIdAddrWidth - 1, 0)))
            val tails = fillMetaQueues.map(_.deq.bits(fillQueueMetaWidth - 1))
            // Transpose may combine queue heads for the same vertical block pair.
            val heads = VecInit((0 until banks).map(i => first(i) + phase(i) * (Tensor_MN / Matrix_MN).U))
            val cursor = RegInit(0.U((log2Ceil(banks) max 1).W))
            val rotated = VecInit((0 until banks).map(i => valid((cursor + i.U) % banks.U)))
            val seed = (cursor + PriorityEncoder(rotated)) % banks.U
            val allow = io.ToMatrixRegIO.LoadReadWriteResponse(MatrixRegTaskType.WriteFromMemoryLoaderIndex)
            val consumed = Wire(Vec(banks, Bool()))
            val writeLane = (0 until banks).map(i => allow && valid(i) && (!IsLoadTranspose || heads(i) === heads(seed)))
            when(allow && valid.asUInt.orR && IsLoadTranspose) { cursor := seed + 1.U }

            def chunkWord(i: Int, slot: Int): UInt = {
                val chunks = fillDataQueues(i).deq.bits.asTypeOf(Vec(fragments, UInt(AccMatrixRegEntryBitSize.W)))
                if (fragments == 1) chunks(0) else chunks((phase(i) + slot.U)(log2Ceil(fragments) - 1, 0))
            }
            def chunkMask(i: Int, slot: Int): UInt = {
                val masks = tailTaskMask(outsideDataWidthByte - 1, 0).asTypeOf(Vec(fragments, UInt(AccMatrixRegEntryByteSize.W)))
                val mask = if (fragments == 1) masks(0) else masks((phase(i) + slot.U)(log2Ceil(fragments) - 1, 0))
                Mux(tails(i), mask, Fill(AccMatrixRegEntryByteSize, true.B))
            }
            for (i <- 0 until banks) {
                val last = phase(i) +& lanes.U >= fragments.U ||
                    (tails(i) && (phase(i) +& lanes.U) * AccMatrixRegEntryByteSize.U >= TailByteMask)
                consumed(i) := writeLane(i) && last
                fillDataQueues(i).deq.ready := consumed(i)
                fillMetaQueues(i).deq.ready := consumed(i)
                when(writeLane(i)) { phase(i) := Mux(last, 0.U, phase(i) + lanes.U) }
            }
            for (slot <- 0 until lanes) {
                val chunks = (0 until banks).map(i => chunkWord(i, slot))
                val masks = (0 until banks).map(i => chunkMask(i, slot))
                for (bank <- 0 until banks) {
                    val columnValid = VecInit((0 until banks).map(i => writeLane(i) && masks(i)(bank * ResultWidthByte)))
                    val columnData = VecInit(chunks.map(w => w((bank + 1) * ResultWidth - 1, bank * ResultWidth))).asUInt
                    val logical = Mux(IsLoadTranspose, heads(seed) + (slot * (Tensor_MN / Matrix_MN)).U,
                        first(bank) + phase(bank) + slot.U)
                    val write = io.ToMatrixRegIO.WriteRequestToMatrixReg.WriteRequest(bank)(slot)
                    val active = Mux(IsLoadTranspose, columnValid.asUInt.orR, writeLane(bank) && masks(bank).orR)
                    write.BankAddr.valid := active
                    write.Data.valid := active
                    write.ByteMask.valid := active
                    write.BankAddr.bits := AccBlockLayout.remap(logical, Tensor_MN / Matrix_MN)
                    write.Data.bits := Mux(IsLoadTranspose, columnData, chunks(bank))
                    write.ByteMask.bits := Mux(IsLoadTranspose, FillInterleaved(ResultWidthByte, columnValid.asUInt), masks(bank))
                }
            }
            TotalLoadSize := TotalLoadSize + PopCount(consumed)

            // Advance the state machine.
            val perfectRequestPermille = Mux(
              CLoadTotalFired === 0.U,
              0.U,
              (CLoadPerfectRequests * 1000.U) / CLoadTotalFired)
            when(TotalLoadSize === MaxRequestIter){
                cLoadPlan.foreach(plan => assert(plan.io.count === 0.U))
                cLoadDescriptorValid.foreach(valid => assert(!valid))
                delayedLoadFire.foreach(fire => assert(!fire.orR))
                fillEnabled.foreach(_.foreach(_ := false.B))
                memoryload_state := s_load_end
                printf(
                  p"[accMemory][${io.DebugInfo.DebugTimeStampe}][accMemory-LOAD-END] matrixRegId=${CurrentLoadMatrixRegId} " +
                    p"startCycle=${CLoadTaskStartCycle} totalFired=${CLoadTotalFired} " +
                    p"perfectBatches=${CLoadPerfectBatches} perfectRequests=${CLoadPerfectRequests} " +
                    p"perfectRequestPermille=${perfectRequestPermille}\n"
                )
            }
        }.elsewhen(Is_ZeroLoad) {
            // Issue zero writes to every bank.
            HasScarhpadWrite := true.B
            // Write one entry per bank each cycle for AccMatrixRegBankNEntries cycles.
            val Max_ZeroLoad_Write_Times = AccMatrixRegBankNEntries
            for (i <- 0 until AccMatrixRegNBanks)
            {
                io.ToMatrixRegIO.WriteRequestToMatrixReg.BankAddr(i).bits := TotalLoadSize
                io.ToMatrixRegIO.WriteRequestToMatrixReg.BankAddr(i).valid := true.B
                io.ToMatrixRegIO.WriteRequestToMatrixReg.Data(i).bits := 0.U
                io.ToMatrixRegIO.WriteRequestToMatrixReg.Data(i).valid := true.B
                io.ToMatrixRegIO.WriteRequestToMatrixReg.ByteMask(i).bits := Fill(AccMatrixRegEntryByteSize, true.B)
                io.ToMatrixRegIO.WriteRequestToMatrixReg.ByteMask(i).valid := true.B
            }

            when(io.ToMatrixRegIO.LoadReadWriteResponse(MatrixRegTaskType.WriteFromMemoryLoaderIndex) === true.B)
            {
                TotalLoadSize := TotalLoadSize + 1.U
                if (YJPAccMemoryDebugEnable)
                {

                }
                when(TotalLoadSize === (Max_ZeroLoad_Write_Times-1).U)
                {
                    memoryload_state := s_load_end
                    if (YJPAccMemoryDebugEnable)
                    {

                    }
                }
            }
        }
    }.elsewhen(memoryload_state === s_load_end){
        io.ConfigInfo.LoadMicroTaskEndValid := true.B
        when(io.ConfigInfo.LoadMicroTaskEndReady && io.ConfigInfo.LoadMicroTaskEndValid){
            memoryload_state := s_load_idle
            if (YJPAccMemoryDebugEnable)
            {

            }
        }
    }.otherwise{
        // Idle.
    }


    override protected def storeSourceId(memory: LocalMMUIO, lane: UInt, serial: UInt): UInt =
        Cat(false.B, lane, serial(log2Ceil(AccMatrixRegBankNEntries) - 1, 0))

    override protected def sendStoreLines(output: StoreOutput): Unit = {
        import output._
        val banks = AccMatrixRegNBanks
        class StoreBeat extends Bundle {
            val data = UInt(outsideDataWidth.W)
            val address = Option.when(FramedMemoryIssue)(UInt(MMUAddrWidth.W))
        }
        val queueDepth = 4
        val groupDelta = Option.when(FramedMemoryIssue) {
            val rowStep = (stride << log2Ceil(banks))(MMUAddrWidth - 1, 0)
            val lastBeatOffset = (beats - 1.U) << log2Ceil(outsideDataWidthByte)
            RegEnable(MemoryAddressAdd.subtract(rowStep, lastBeatOffset), init)
        }
        for (lane <- 0 until banks) {
            val name = s"storeLane${lane}Queue"
            val q = if (FramedMemoryIssue) Module(new MemoryHeadQueue(new StoreBeat, queueDepth)).suggestName(name).io
                else Module(new Queue(new StoreBeat, queueDepth)).suggestName(name).io
            q.enq.valid := enqueue(lane)
            q.enq.bits.data := payload(lane)
            assert(!q.enq.valid || q.enq.ready)
            for (delta <- groupDelta) {
                val position = new SplitBeatAddress(MMUAddrWidth)
                val beat = RegInit(0.U(MatrixRegMaxTensorDimBitSize.W))
                val last = Reg(Bool())
                val singleBeat = RegEnable(beats === 1.U, init)
                val beforeLast = RegEnable(beats - 2.U, init)
                q.enq.bits.address.get := position.address
                when(init) {
                    position.initialize(base, stride * lane.U)
                    beat := 0.U
                    last := beats === 1.U
                }.elsewhen(q.enq.fire) {
                    position.advance(Mux(last, delta, outsideDataWidthByte.U))
                    beat := Mux(last, 0.U, beat + 1.U)
                    last := Mux(last, singleBeat, beat === beforeLast)
                }
            }
            val row = RegInit(lane.U(MatrixRegMaxTensorDimBitSize.W))
            val colBeat = RegInit(0.U(MatrixRegMaxTensorDimBitSize.W))
            val issued = RegInit(0.U(countWidth.W))
            request(lane, lane.U((log2Ceil(banks) max 1).W), q.deq.bits.data, q.deq.valid,
                q.deq.bits.address.getOrElse(address(row, colBeat)), issued)
            q.deq.ready := working && memory.Request(lane).ready
            advance(q.deq.fire, row, colBeat, lane)
            when(q.deq.fire) { q.deq.bits.address.foreach(a => assert(a === address(row, colBeat))) }
            when(init) { issued := 0.U }.elsewhen(q.deq.fire) { issued := issued + 1.U }
            if (!AccStorer0DirectAckCountMode) {
                val retired = RegInit(0.U(countWidth.W))
                when(init) { retired := 0.U }.elsewhen(memory.Response(lane).fire) { retired := retired + 1.U }
                assert(retired <= issued, "Unexpected routed ACC store acknowledgement")
            }
            // Reserve space for the synchronous read returning to this queue.
            space(lane) := (if (FramedMemoryIssue) {
                val reserved = q.count +& q.enq.fire.asUInt + returningNext(lane).asUInt - q.deq.fire.asUInt
                RegNext(reserved < queueDepth.U, true.B)
            } else (q.count +& q.enq.valid) < queueDepth.U)
        }
    }

    val storeDone = driveAccStore(
        false, memorystore_state === s_store_init, memorystore_state === s_store_working,
        IsStoreTranspose, StoreMatrixRegTensor_M, StoreMatrixRegTensor_N, StoreTensorBlockBaseAddr,
        ApplicationTensor_D_Stride_M, IsStoreConherent, StoreTraceTag, io.ToMatrixRegIO, io.StoreLocalMMUIO, HasScarhpadRead
    )
    when(memorystore_state === s_store_init) { memorystore_state := s_store_working }
    when(storeDone) { memorystore_state := s_store_end }
    when(memorystore_state === s_store_end) {
        io.ConfigInfo.StoreMicroTaskEndValid := true.B
        when(io.ConfigInfo.StoreMicroTaskEndReady) { memorystore_state := s_store_idle }
    }
}
