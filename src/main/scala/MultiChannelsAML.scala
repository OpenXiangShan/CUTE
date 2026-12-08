
package cute

import chisel3._
import chisel3.util._
import difftest._
import org.chipsalliance.cde.config._

class MultiChannelsABMemLoader(
    label: String = "AML",
    contextName: String = "",
    emitDifftest: Boolean = true
)(implicit p: Parameters) extends CuteModule{
    private val nameContext = VerilogNameHelper.sanitize(if (contextName.nonEmpty) contextName else label)
    override def desiredName: String = s"MultiChannelsABMemLoader_${nameContext}"

    val io = IO(new Bundle{
        val ToMatrixRegIO = Flipped(new ABMemoryLoaderMatrixRegIO)
        val ConfigInfo = Flipped(new AMLMicroTaskConfigIO)
        val LocalMMUIO = Flipped(new LocalMMUIO)
        val DebugInfo = Input(new DebugInfoIO)
        val MatrixRegId = Output(UInt(ABMatrixRegIdWidth.W))
        val running = Output(Bool())
        val perfProbe = Output(new ABMLPerfProbe)
    })

    val timer = RegInit(0.U(log2Ceil(50000).W))
    timer := timer + 1.U
    io.perfProbe := 0.U.asTypeOf(new ABMLPerfProbe)
    private def log(s: Printable, end: String="\n"): Unit = if (YJPAMLDebugEnable) printf(cf"[$timer][$label] " + s + end)
    private val loaderSource = if (label == "BML") 1.U(1.W) else 0.U(1.W)

    val s_idle :: s_mm_task :: s_end :: Nil = Enum(3)
    val state = RegInit(s_idle)

    val s_load_idle :: s_load_init :: s_load_working :: s_load_end :: Nil = Enum(4)
    val memoryload_state = RegInit(s_load_idle)

    val CurrentMatrixRegId = RegInit(0.U(ABMatrixRegIdWidth.W))
    val ConfigInfo = io.ConfigInfo
    val BaseVAddr = RegInit(0.U(MMUAddrWidth.W))
    val MatrixRegTensor_M = RegInit(0.U(MatrixRegMaxTensorDimBitSize.W))
    val MatrixRegTensor_K = RegInit(0.U(MatrixRegMaxTensorDimBitSize.W))
    val Conherent = RegInit(true.B)
    val ReadOnce = RegInit(false.B)
    val Stride = RegInit(0.U((MMUAddrWidth).W))

    val HasTail = RegInit(false.B)
    val TailByteMask = RegInit(0.U(log2Ceil(outsideDataWidthByte + 1).W))
    val K_Beat_Count = RegInit(0.U(MatrixRegMaxTensorDimBitSize.W))

    val Is_ZeroLoad = RegInit(false.B)
    val Is_FullLoad = RegInit(false.B)

    val MAX_Fill_Times = outsideDataWidthByte / ABMatrixRegEntryByteSize
    val TotalLoadSize = RegInit(0.U((log2Ceil(Tensor_MN*ReduceGroupSize*outsideDataWidthByte)+1).W))
    val TotalRequestSize = RegInit(0.U((log2Ceil(Tensor_MN*ReduceGroupSize*ReduceWidthByte)).W))

    val BankIdWidth = log2Ceil(ABMatrixRegNBanks)
    val RegAddrWidth = log2Ceil(ABMatrixRegBankNEntries)
    val TailBitOffset = BankIdWidth + RegAddrWidth
    require(TailBitOffset <= 60,
        s"[$label] normal source id tail bit exceeds safe range: $TailBitOffset")
    println(s"[$label] BankIdWidth $BankIdWidth, RegAddrWidth $RegAddrWidth, TailBitOffset $TailBitOffset")

    private val normalScheduleFullWidth =
        (if (label == "BML") BMLResponseChannelCount else AMLResponseChannelCount) ==
            ABMatrixRegNBanks && ABMatrixRegNBanks == L2NBanks && L2NBanks == 8

    // A non-bijective permutation falls back to natural order for this task.
    val batchPermutationValid = RegInit(true.B)

    val currentM = Seq.tabulate(ABMatrixRegNBanks)(i => RegInit(i.U(MatrixRegMaxTensorDimBitSize.W)))
    val currentK = Seq.fill(ABMatrixRegNBanks)(RegInit(0.U(MatrixRegMaxTensorDimBitSize.W)))
    private val bankRespMetaWidth = RegAddrWidth + 1
    class LoaderReadReq extends Bundle {
        val addr = UInt(MMUAddrWidth.W)
        val coherent = Bool()
        val readOnce = Bool()
        val sourceId = UInt(64.W)
        val mask = UInt(MMUMaskWidth.W)
    }

    class BankRespFifo(bankIdx: Int) {
        val dataQ = Module(
            new Queue(UInt(outsideDataWidth.W), ABMultiResponseFifoDepth, pipe = true, flow = true)
        )
            .suggestName(s"${nameContext}_bank${bankIdx}_resp_data_fifo")
        val metaQ = Module(
            new Queue(UInt(bankRespMetaWidth.W), ABMultiResponseFifoDepth, pipe = true, flow = true)
        )
            .suggestName(s"${nameContext}_bank${bankIdx}_resp_meta_fifo")

        val curRemain = RegInit(MAX_Fill_Times.U((log2Ceil(MAX_Fill_Times) + 1).W))

        dataQ.io.enq.valid := false.B
        dataQ.io.enq.bits := 0.U
        dataQ.io.deq.ready := false.B
        metaQ.io.enq.valid := false.B
        metaQ.io.enq.bits := 0.U
        metaQ.io.deq.ready := false.B

        assert(
            dataQ.io.enq.ready === metaQ.io.enq.ready,
            s"[$label] bank $bankIdx response enqueue queues diverged"
        )
        assert(
            dataQ.io.deq.valid === metaQ.io.deq.valid,
            s"[$label] bank $bankIdx response dequeue queues diverged"
        )

        def readyForResp: Bool = dataQ.io.enq.ready && metaQ.io.enq.ready

        def enqFromResp(sourceId: UInt, respData: UInt, isTail: Bool): Unit = {
            dataQ.io.enq.valid := true.B
            dataQ.io.enq.bits := respData
            metaQ.io.enq.valid := true.B
            metaQ.io.enq.bits := Cat(isTail, sourceId(RegAddrWidth - 1, 0))
            log(cf"Response[$bankIdx] enqueue sourceId=$sourceId isTail=$isTail")
        }

        def stepWriteback(toMReg: ABMemoryLoaderMatrixRegIO, tailMask: Vec[UInt]): UInt = {
            val rowsWritten = WireInit(0.U(2.W))
            val sliceIdx = MAX_Fill_Times.U - curRemain
            val slices = Wire(Vec(MAX_Fill_Times, UInt((8 * ABMatrixRegEntryByteSize).W)))
            val meta = metaQ.io.deq.bits
            val baseAddr = meta(RegAddrWidth - 1, 0)
            val isTail = meta(bankRespMetaWidth - 1)
            slices := dataQ.io.deq.bits.asTypeOf(slices)

            when (dataQ.io.deq.valid) {
                val rowsThisCycle = Mux(curRemain > 1.U, 2.U, 1.U)
                for (lane <- 0 until 2) {
                    val laneValid = curRemain > lane.U
                    val laneSlice = if (MAX_Fill_Times == 1) 0.U else
                        Mux(laneValid, sliceIdx + lane.U, 0.U)(log2Ceil(MAX_Fill_Times) - 1, 0)
                    val write = toMReg.WriteRequest(bankIdx)(lane)
                    write.BankAddr.bits := baseAddr + laneSlice
                    write.BankAddr.valid := laneValid
                    write.Data.bits := slices(laneSlice)
                    write.Data.valid := laneValid
                    write.ByteMask.valid := laneValid
                    write.ByteMask.bits := Mux(isTail, tailMask(laneSlice), Fill(ABMatrixRegEntryByteSize, true.B))

                }
                rowsWritten := rowsThisCycle
                when (curRemain > 2.U) {
                    curRemain := curRemain - rowsThisCycle
                }.otherwise {
                    curRemain := MAX_Fill_Times.U
                    dataQ.io.deq.ready := true.B
                    metaQ.io.deq.ready := true.B
                }
            }

            rowsWritten
        }
    }

    val bankFifos = Seq.tabulate(ABMatrixRegNBanks)(i => new BankRespFifo(i))
    private val normalReqQueueDepth = 2
    val normalReqQueues = Seq.tabulate(ABMatrixRegNBanks) { bankIdx =>
        Module(new Queue(new LoaderReadReq, normalReqQueueDepth, pipe = false, flow = false))
            .suggestName(s"${nameContext}_bank${bankIdx}_req_queue")
    }
    val normalReqQueueOccupancy = Seq.fill(ABMatrixRegNBanks)(
        RegInit(0.U(log2Ceil(normalReqQueueDepth + 1).W))
    )
    val normalLoadTotalFired = RegInit(0.U((log2Ceil(Tensor_MN * Tensor_K * 2).max(1)).W))
    val normalFireVec = WireInit(VecInit(Seq.fill(ABMatrixRegNBanks)(false.B)))
    val normalPerfectBatch = WireInit(false.B)

    io.perfProbe.loadTotalFired := normalLoadTotalFired
    io.perfProbe.loadPerfectBatches := 0.U
    io.perfProbe.loadPerfectRequests := 0.U
    io.perfProbe.loadPerfectBatch := normalPerfectBatch
    io.perfProbe.seedStatus := ABPerfectBatchSeed.Disabled.U
    io.perfProbe.seedVector := 0.U.asTypeOf(io.perfProbe.seedVector)
    io.perfProbe.seedAttempts := 0.U
    io.perfProbe.seedSuccesses := 0.U
    io.perfProbe.seedFallbacks := 0.U
    io.perfProbe.windowRepairs := 0.U

    val MaxRequestIter = RegInit(0.U((log2Ceil(Tensor_MN*ReduceGroupSize*ReduceWidthByte)).W))

    def stepLoadInit(): Unit = {
        memoryload_state := s_load_working
        TotalLoadSize := 0.U
        TotalRequestSize := 0.U
        for (i <- 0 until ABMatrixRegNBanks) {
            currentM(i) := i.U
            currentK(i) := 0.U
            normalReqQueueOccupancy(i) := 0.U
        }
        normalLoadTotalFired := 0.U
        MaxRequestIter := MatrixRegTensor_M * K_Beat_Count
    }

    def stepLoadWorking(): Unit = {
        log(
          cf"working M=$MatrixRegTensor_M K=$MatrixRegTensor_K beat=$K_Beat_Count " +
          cf"stride=$Stride tail=$HasTail totalReq=$TotalRequestSize totalLoad=$TotalLoadSize"
        )

        val Current_Fill_MReg_Time = WireInit(VecInit(Seq.fill(ABMatrixRegNBanks)(0.U(2.W))))

        val tailTaskMask = UIntToOH(TailByteMask, outsideDataWidthByte + 1).asUInt - 1.U(outsideDataWidthByte.W)
        val tailByteMaskPerSlot = VecInit((0 until MAX_Fill_Times).map { j =>
            tailTaskMask((j + 1) * ABMatrixRegEntryByteSize - 1, j * ABMatrixRegEntryByteSize)
        })

        def stepNormalQueueRequests(): Unit = {
            for (i <- 0 until ABMatrixRegNBanks) {
                val reqQueue = normalReqQueues(i)
                val request = io.LocalMMUIO.Request(i)
                // currentM is traversal position, not the row's data identity.
                // Schedule complete groups only; a partial final group remains last.
                val traversalRow = currentM(i)
                val completeBatchCount = MatrixRegTensor_M / ABMatrixRegNBanks.U
                val traversalBatch = traversalRow / ABMatrixRegNBanks.U
                val scheduleActive = ABBatchScheduleEnable.B && normalScheduleFullWidth.B &&
                    traversalBatch < completeBatchCount && batchPermutationValid
                val physicalBatch = ABBatchSchedule.batch(traversalBatch, completeBatchCount,
                    ABBatchScheduleMode, ABBatchRotateOffset, ABBatchPermutationMul)
                val physicalRow = Mux(scheduleActive,
                    physicalBatch * ABMatrixRegNBanks.U + i.U, traversalRow)
                // Response tags name the canonical row selected for this request.
                // Keeping traversalBatch in the tag here would silently permute GEMM data.
                val logicalRow = physicalRow
                val mIter = logicalRow
                val kIter = currentK(i)
                val scheduledBeat = kIter
                val inRange = traversalRow < MatrixRegTensor_M && kIter < K_Beat_Count
                val queueHasRoom = normalReqQueueOccupancy(i) < normalReqQueueDepth.U
                val issueFire = inRange && queueHasRoom
                val requestBeatIsTail = HasTail && (scheduledBeat === (K_Beat_Count - 1.U))
                val regAddr = (mIter / ABMatrixRegNBanks.U) * ReduceGroupSize.U +
                  (scheduledBeat << log2Ceil(MAX_Fill_Times))
                val sourceId = Cat(requestBeatIsTail, i.U(BankIdWidth.W), regAddr(RegAddrWidth - 1, 0))

                reqQueue.io.enq.valid := issueFire
                reqQueue.io.enq.bits := 0.U.asTypeOf(reqQueue.io.enq.bits)
                reqQueue.io.enq.bits.addr := BaseVAddr + physicalRow * Stride +
                  (scheduledBeat << log2Ceil(outsideDataWidthByte))
                reqQueue.io.enq.bits.coherent := Conherent
                reqQueue.io.enq.bits.readOnce := ReadOnce
                reqQueue.io.enq.bits.mask := Fill(MMUMaskWidth, 1.U(1.W))
                reqQueue.io.enq.bits.sourceId := sourceId

                request.valid := reqQueue.io.deq.valid
                request.bits := 0.U.asTypeOf(request.bits)
                request.bits.RequestAddr := reqQueue.io.deq.bits.addr
                request.bits.RequestConherent := reqQueue.io.deq.bits.coherent
                request.bits.ReadOnce := reqQueue.io.deq.bits.readOnce
                request.bits.RequestMask := reqQueue.io.deq.bits.mask
                request.bits.RequestSourceID := reqQueue.io.deq.bits.sourceId
                reqQueue.io.deq.ready := request.ready

                val requestDeqFire = request.valid && request.ready
                normalFireVec(i) := requestDeqFire
                normalReqQueueOccupancy(i) :=
                    normalReqQueueOccupancy(i) + issueFire.asUInt - requestDeqFire.asUInt

                when(issueFire) {
                    when(kIter + 1.U === K_Beat_Count) {
                        currentK(i) := 0.U
                        currentM(i) := traversalRow + ABMatrixRegNBanks.U
                    }.otherwise {
                        currentK(i) := kIter + 1.U
                    }
                    if (YJPAMLDebugEnable) {
                        log(cf"NormalReq bank=$i m=$mIter k=$kIter addr=${reqQueue.io.enq.bits.addr}%x reg=$regAddr tail=$requestBeatIsTail")
                    }
                }
            }
        }

        def stepNormalResponsesAndWriteback(): Unit = {
            for (i <- 0 until ABMatrixRegNBanks) {
                io.LocalMMUIO.Response(i).ready := bankFifos(i).readyForResp

                // Keep enqueue valid independent of ready for flow-through queues.
                when(io.LocalMMUIO.Response(i).valid) {
                    val respSourceId = io.LocalMMUIO.Response(i).bits.ReseponseSourceID
                    val respIsTail = respSourceId(TailBitOffset)
                    bankFifos(i).enqFromResp(respSourceId, io.LocalMMUIO.Response(i).bits.ReseponseData,
                      respIsTail)

                    if (YJPAMLDebugEnable) {
                        log(cf"NormalResp bank=$i source=$respSourceId tail=$respIsTail")
                    }
                }

                Current_Fill_MReg_Time(i) := bankFifos(i).stepWriteback(io.ToMatrixRegIO, tailByteMaskPerSlot)
            }
        }

        when(Is_ZeroLoad) {
            val Max_ZeroLoad_Write_Times = ABMatrixRegBankNEntries
            for (i <- 0 until ABMatrixRegNBanks) {
                io.ToMatrixRegIO.BankAddr(i).bits := TotalLoadSize
                io.ToMatrixRegIO.BankAddr(i).valid := true.B
                io.ToMatrixRegIO.Data(i).bits := 0.U
                io.ToMatrixRegIO.Data(i).valid := true.B
                io.ToMatrixRegIO.ByteMask(i).bits := Fill(ABMatrixRegEntryByteSize, true.B)
                io.ToMatrixRegIO.ByteMask(i).valid := true.B
            }
            TotalLoadSize := TotalLoadSize + 1.U
            if (YJPAMLDebugEnable) log(cf"ZeroLoad TotalLoadSize=$TotalLoadSize")
            when(TotalLoadSize === (Max_ZeroLoad_Write_Times - 1).U) {
                memoryload_state := s_load_end
                if (YJPAMLDebugEnable) log(cf"ZeroLoadEnd")
            }
        }

        when(Is_FullLoad) {
            assert(PopCount(Cat(Is_ZeroLoad, Is_FullLoad)) === 1.U,
                "AB loader task must select exactly one load type")
            stepNormalQueueRequests()
            stepNormalResponsesAndWriteback()
            val rowsWritten = Current_Fill_MReg_Time.reduce(_ +& _)
            TotalLoadSize := TotalLoadSize + rowsWritten
            val expectedRows = MatrixRegTensor_M * K_Beat_Count * MAX_Fill_Times.U
            when(TotalLoadSize === expectedRows) { memoryload_state := s_load_end }
            val firedCount = PopCount(normalFireVec)
            normalLoadTotalFired := normalLoadTotalFired + firedCount
            normalPerfectBatch := normalFireVec.asUInt.andR
        }
    }

    def stepLoadEnd(): Unit = {
        ConfigInfo.MicroTaskEndValid := true.B
        when(ConfigInfo.MicroTaskEndValid && ConfigInfo.MicroTaskEndReady) {

            memoryload_state := s_load_idle
            state := s_idle
            if (YJPAMLDebugEnable) log(cf"TaskEnd")
        }
    }

    def acceptMicroTaskInIdle(): Unit = {
        ConfigInfo.MicroTaskReady := true.B
        when(ConfigInfo.MicroTaskValid && ConfigInfo.MicroTaskReady) {
            state := s_mm_task
            memoryload_state := s_load_init

            MatrixRegTensor_M := ConfigInfo.MatrixRegTensor_M
            MatrixRegTensor_K := ConfigInfo.MatrixRegTensor_K
            CurrentMatrixRegId := ConfigInfo.MatrixRegId

            BaseVAddr := ConfigInfo.ApplicationTensor_A.ApplicationTensor_A_BaseVaddr
            Stride := ConfigInfo.ApplicationTensor_A.ApplicationTensor_A_Stride_M

            HasTail := ConfigInfo.ApplicationTensor_A.HasTail
            TailByteMask := ConfigInfo.ApplicationTensor_A.TailByteMask
            K_Beat_Count := ConfigInfo.ApplicationTensor_A.K_Beat_Count
            assert(!ConfigInfo.Is_Transpose, s"[$label] transpose is disabled in this baseline")
            if (ABBatchScheduleEnable && normalScheduleFullWidth && ABBatchScheduleMode == ABBatchSchedule.Permute) {
                val completeBatches = ConfigInfo.MatrixRegTensor_M / ABMatrixRegNBanks.U
                val validCounts = (1 to (Tensor_MN / ABMatrixRegNBanks)).filter(
                    count => ABBatchSchedule.coprime(ABBatchPermutationMul, count))
                batchPermutationValid := completeBatches === 0.U || validCounts.map(
                    count => completeBatches === count.U).reduceOption(_ || _).getOrElse(false.B)
            }

            Is_ZeroLoad := ConfigInfo.LoadTaskInfo.Is_ZeroLoad
            Is_FullLoad := ConfigInfo.LoadTaskInfo.Is_FullLoad
            Conherent := ConfigInfo.Conherent
            ReadOnce := ConfigInfo.ReadOnce



            if (YJPAMLDebugEnable) {
                log(cf"Config M=${ConfigInfo.MatrixRegTensor_M} K=${ConfigInfo.MatrixRegTensor_K} transpose=${ConfigInfo.Is_Transpose} tail=${ConfigInfo.ApplicationTensor_A.HasTail}")
            }
        }
    }

    io.ToMatrixRegIO.active := false.B
    io.ToMatrixRegIO.WriteRequest := 0.U.asTypeOf(io.ToMatrixRegIO.WriteRequest)
    io.ToMatrixRegIO.WriteRequest.foreach(_.foreach { write =>
        write.ByteMask.bits := Fill(ABMatrixRegEntryByteSize, true.B)
    })

    for (i <- 0 until ABMatrixRegNBanks) {
        io.LocalMMUIO.Request(i).valid := false.B
        io.LocalMMUIO.Request(i).bits := 0.U.asTypeOf(io.LocalMMUIO.Request(i).bits)
        io.LocalMMUIO.Request(i).bits.RequestMask := Fill(MMUMaskWidth, 1.U(1.W))
        io.LocalMMUIO.Request(i).bits.IsTranspose := false.B
        io.LocalMMUIO.Response(i).ready := false.B

        normalReqQueues(i).io.enq.valid := false.B
        normalReqQueues(i).io.enq.bits := 0.U.asTypeOf(normalReqQueues(i).io.enq.bits)
        normalReqQueues(i).io.deq.ready := false.B
    }

    io.ConfigInfo.MicroTaskEndValid := false.B
    io.ConfigInfo.MicroTaskReady := false.B
    io.MatrixRegId := CurrentMatrixRegId

    dontTouch(io)

    if (EnableDifftest && emitDifftest) {
        DifftestModule.addCppMacro("CONFIG_DIFF_AMU_AB_WORDS_PER_BANK", ABMatrixRegEntryBitSize / 64)
        DifftestModule.addCppMacro("CONFIG_DIFF_AMU_AB_REG_SIZE_BYTES", ABMatrixRegSize)
        val pcReg = RegInit(0.U(64.W))
        val coreidReg = RegInit(0.U(8.W))
        when (io.ConfigInfo.MicroTaskValid && io.ConfigInfo.MicroTaskReady) {
          pcReg := io.ConfigInfo.pc.get
          coreidReg := io.ConfigInfo.coreid.get
        }
        val hashWrites = CuteDifftest.matrixHash(ABMatrixRegNBanks, ABMatrixRegEntryByteSize, ABMatrixRegSize, Tensor_K, ports = 2)
        val difftestAmuFinish = hashWrites(0)
        difftestAmuFinish.coreid := coreidReg
        val diffIndexMap = Map(
            "AML" -> 0,
            "BML" -> 1
        )
        difftestAmuFinish.index := diffIndexMap.getOrElse(label, 0xdeadabab).U
        difftestAmuFinish.valid := (io.ToMatrixRegIO.BankAddr.map(_.valid).reduce(_||_) ||
          (io.ConfigInfo.MicroTaskEndValid && io.ConfigInfo.MicroTaskEndReady))
        difftestAmuFinish.pc := pcReg
        val eventWordsPerBank = difftestAmuFinish.data.length / ABMatrixRegNBanks
        val abMRegWordsPerBank = ABMatrixRegEntryBitSize / 64
        require(difftestAmuFinish.data.length % ABMatrixRegNBanks == 0, "DiffAmuWritebackEvent.data should divide by AB bank count")
        require(ABMatrixRegEntryBitSize % 64 == 0, s"ABMatrixRegEntryBitSize must be 64-bit aligned, got $ABMatrixRegEntryBitSize")
        require(abMRegWordsPerBank <= eventWordsPerBank, s"DiffAmuWritebackEvent only supports up to $eventWordsPerBank words per AB bank, got $abMRegWordsPerBank")
        for (i <- 0 until ABMatrixRegNBanks) {
          difftestAmuFinish.bankValid(i) := io.ToMatrixRegIO.BankAddr(i).valid
          difftestAmuFinish.bankAddr(i) := io.ToMatrixRegIO.BankAddr(i).bits
          difftestAmuFinish.bankMask(i) := io.ToMatrixRegIO.ByteMask(i).bits
          for (w <- 0 until eventWordsPerBank) {
            if (w < abMRegWordsPerBank) {
              val lo = w * 64
              val hi = lo + 63
              difftestAmuFinish.data(i * eventWordsPerBank + w) := io.ToMatrixRegIO.Data(i).bits(hi, lo)
            } else {
              difftestAmuFinish.data(i * eventWordsPerBank + w) := 0.U(64.W)
            }
          }
        }
        difftestAmuFinish.finish := io.ConfigInfo.MicroTaskEndValid && io.ConfigInfo.MicroTaskEndReady

        val difftestAmuFinishLane1 = hashWrites(1)
        difftestAmuFinishLane1.coreid := difftestAmuFinish.coreid
        difftestAmuFinishLane1.index := (if (label == "BML") 1.U else 0.U)
        difftestAmuFinishLane1.valid := io.ToMatrixRegIO.WriteRequest.map(_(1).BankAddr.valid).reduce(_ || _)
        difftestAmuFinishLane1.pc := pcReg
        for (i <- 0 until ABMatrixRegNBanks) {
          val write = io.ToMatrixRegIO.WriteRequest(i)(1)
          difftestAmuFinishLane1.bankValid(i) := write.BankAddr.valid
          difftestAmuFinishLane1.bankAddr(i) := write.BankAddr.bits
          difftestAmuFinishLane1.bankMask(i) := write.ByteMask.bits
          for (w <- 0 until eventWordsPerBank) {
            if (w < abMRegWordsPerBank) {
              difftestAmuFinishLane1.data(i * eventWordsPerBank + w) := write.Data.bits(w * 64 + 63, w * 64)
            } else {
              difftestAmuFinishLane1.data(i * eventWordsPerBank + w) := 0.U(64.W)
            }
          }
        }
        difftestAmuFinishLane1.finish := false.B
    }

    io.running := false.B

    when(state === s_idle) {
        acceptMicroTaskInIdle()
    }.otherwise {
        io.running := true.B
    }

    when(memoryload_state === s_load_init) {
        stepLoadInit()
    }.elsewhen(memoryload_state === s_load_working) {
        io.ToMatrixRegIO.active := true.B
        stepLoadWorking()
    }.elsewhen(memoryload_state === s_load_end) {
        stepLoadEnd()
    }
}
