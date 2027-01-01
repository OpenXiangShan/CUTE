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

// The load/store state initialization, repeat-fill reset and zero-load
// completion logic are adapted from Jinpeng Ye's OpenCUTE CMemoryLoader.
// https://github.com/OpenCUTE/CUTE/blob/d6569cedde99f5cb4ae954504812c88cc2268673/src/main/scala/CMemoryLoader.scala

package cute

import chisel3._
import chisel3.util._
import difftest._
import org.chipsalliance.cde.config._
import freechips.rocketchip.util.SeqToAugmentedSeq
import xscache.coupledL2.prefetch.{MatrixPrefetchStream, MatrixPrefetchTagCodec}

// Legacy ACC memory path: load C data into the accumulator register.
// Load data from memory into register storage.

// Data primarily arrives through the external memory interface.
// The shared memory unit accepts loader address requests and returns their data.
// Future virtual-memory integration would need OS support for swapping, lazy allocation and copy-on-write.
// Address translation, when supported, belongs in LocalMMU; the current CUTE path uses physical addresses.

// Split each tensor into register-sized transfers and fill the register banks.

class AccLoadSourceId(implicit p: Parameters) extends CuteBundle{
    val MatrixRegBankId =UInt(log2Ceil(AccMatrixRegNBanks).W)
    val MatrixRegAddr = UInt(log2Ceil(AccMatrixRegBankNEntries).W)
    val MatrixRegisTail = Bool()
}

class AccMemoryLegacy(implicit p: Parameters) extends CuteModule with AccStorePath {
    val io = IO(new Bundle{
        val ToMatrixRegIO = Flipped(new AccMemoryMatrixRegIO)
        val ConfigInfo = Flipped(new AccMemoryTaskConfigIO)
        val LoadLocalMMUIO = Flipped(new LocalMMUIO)
        val StoreLocalMMUIO = Flipped(new LocalMMUIO)
        val DebugInfo = Input(new DebugInfoIO)
        val LoadMatrixRegId = Output(UInt(AccMatrixRegIdWidth.W))
        val StoreMatrixRegId = Output(UInt(AccMatrixRegIdWidth.W))
    })

    io.ConfigInfo.LoadMicroTaskEndValid := false.B
    io.ConfigInfo.StoreMicroTaskEndValid := false.B
    io.ConfigInfo.LoadMicroTaskReady := false.B
    io.ConfigInfo.StoreMicroTaskReady := false.B
    io.ToMatrixRegIO.WriteRequestToMatrixReg.WriteRequest :=
        0.U.asTypeOf(io.ToMatrixRegIO.WriteRequestToMatrixReg.WriteRequest)
    io.ToMatrixRegIO.WriteRequestToMatrixReg.WriteRequest.foreach(_.foreach { write =>
        write.ByteMask.bits := Fill(AccMatrixRegEntryByteSize, true.B)
    })
    io.ToMatrixRegIO.LoadReadWriteRequest := 0.U
    io.ToMatrixRegIO.StoreReadWriteRequest := 0.U
    for (i <- 0 until TrMatrixRegNBanks) {
        io.LoadLocalMMUIO.Request(i).valid := false.B
        io.LoadLocalMMUIO.Request(i).bits := DontCare
        io.LoadLocalMMUIO.Request(i).bits.RequestMask := Fill(MMUMaskWidth, 1.U(1.W))
        io.LoadLocalMMUIO.Request(i).bits.IsTranspose := false.B
        io.LoadLocalMMUIO.Request(i).bits.MatrixPrefetchTag.foreach(_ := 0.U)
        io.LoadLocalMMUIO.Request(i).bits.MatrixTraceTag.foreach(_ := 0.U)
        io.LoadLocalMMUIO.Response(i).ready := false.B
        io.StoreLocalMMUIO.Request(i).valid := false.B
        io.StoreLocalMMUIO.Request(i).bits := DontCare
        io.StoreLocalMMUIO.Request(i).bits.RequestMask := Fill(MMUMaskWidth, 1.U(1.W))
        io.StoreLocalMMUIO.Request(i).bits.IsTranspose := false.B
        io.StoreLocalMMUIO.Request(i).bits.MatrixPrefetchTag.foreach(_ := 0.U)
        io.StoreLocalMMUIO.Request(i).bits.MatrixTraceTag.foreach(_ := 0.U)
        io.StoreLocalMMUIO.Response(i).ready := false.B
    }

    // Legacy accMemory only uses channel 0 for load/store memory traffic.
    val ReadRequest = io.LoadLocalMMUIO.Request(0)
    val ReadResponse = io.LoadLocalMMUIO.Response(0)

    val CurrentLoadMatrixRegId = Reg(UInt(AccMatrixRegIdWidth.W))
    val CurrentStoreMatrixRegId = Reg(UInt(AccMatrixRegIdWidth.W))
    io.LoadMatrixRegId := CurrentLoadMatrixRegId
    io.StoreMatrixRegId := CurrentStoreMatrixRegId

    val LoadPcReg = if (EnableDifftest) Some(Reg(UInt(64.W))) else None
    val StorePcReg = if (EnableDifftest) Some(Reg(UInt(64.W))) else None

    val LoadCoreidReg = Option.when(EnableDifftest)(Reg(UInt(8.W)))
    val StoreCoreidReg = Option.when(EnableDifftest)(Reg(UInt(8.W)))

    // Difftest interface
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

        // Store path has no per-bank writeback payload, only finish handshake.
        val difftestStoreFinish = CuteDifftest(new DiffAmuFinishEvent, delay = 0, dontCare = true)
        difftestStoreFinish.coreid := StoreCoreidReg.get
        difftestStoreFinish.index := 0.U
        difftestStoreFinish.valid := storeFinishAny
        difftestStoreFinish.pc := StorePcReg.get
    }

    val LoadMatrixRegTensor_M = Reg(UInt(MatrixRegMaxTensorDimBitSize.W))
    val LoadMatrixRegTensor_N = Reg(UInt(MatrixRegMaxTensorDimBitSize.W))
    val StoreMatrixRegTensor_M = Reg(UInt(MatrixRegMaxTensorDimBitSize.W))
    val StoreMatrixRegTensor_N = Reg(UInt(MatrixRegMaxTensorDimBitSize.W))

    // Memory-read state machine, including pipeline draining.
    val s_load_idle :: s_load_init :: s_load_working :: s_load_end :: Nil = Enum(4)
    val memoryload_state = RegInit(s_load_idle)

    // Memory-write state machine, including pipeline draining.
    val s_store_idle :: s_store_init :: s_store_working :: s_store_end :: Nil = Enum(4)
    val memorystore_state = RegInit(s_store_idle)

    val LoadTensorBlockBaseAddr = Reg(UInt(MMUAddrWidth.W))
    val loadRequestAddr = Reg(UInt(MMUAddrWidth.W))
    val loadBeatBase = Reg(UInt(MMUAddrWidth.W))
    val loadGroupBase = Reg(UInt(MMUAddrWidth.W))
    val StoreTensorBlockBaseAddr = Reg(UInt(MMUAddrWidth.W))

    val IsLoadConherent = Reg(Bool())
    val IsStoreConherent = Reg(Bool())
    val IsLoadTranspose = Reg(Bool())
    val IsStoreTranspose = Reg(Bool())

    val HasScarhpadRead = WireInit(false.B)
    val HasScarhpadWrite = WireInit(false.B)
    io.ToMatrixRegIO.LoadReadWriteRequest := Cat(0.U(1.W), Cat(HasScarhpadWrite, Cat(0.U(1.W), 0.U(1.W))))
    io.ToMatrixRegIO.StoreReadWriteRequest := Cat(HasScarhpadRead, Cat(0.U(1.W), Cat(0.U(1.W), 0.U(1.W))))

    val ApplicationTensor_C_Stride_M = Reg(UInt(MMUAddrWidth.W))
    val ApplicationTensor_D_Stride_M = Reg(UInt(MMUAddrWidth.W))
    val HasTail = Reg(Bool())
    val TailByteMask = Reg(UInt(log2Ceil(outsideDataWidthByte + 1).W))
    val N_Beat_Count = Reg(UInt(MatrixRegMaxTensorDimBitSize.W))

    val Is_ZeroLoad = Reg(Bool())
    val Is_FullLoad = Reg(Bool())
    val Is_RepeatRowLoad = Reg(Bool())
    val PrefetchTaskId = Option.when(EnableMatrixPrefetch)(Reg(UInt(MatrixPrefetchTagCodec.taskIdWidth.W)))
    val PrefetchStream = Option.when(EnableMatrixPrefetch)(Reg(chiselTypeOf(MatrixPrefetchStream.none)))
    val StoreTraceTag = Option.when(EnableMatrixPrefetch)(Reg(UInt(MatrixPrefetchTagCodec.width.W)))

    val C_DataWidth = RegInit(0.U(ElementDataType.DataTypeBitWidth.W))
    val loadTaskIdle = memoryload_state === s_load_idle
    val storeTaskIdle = memorystore_state === s_store_idle
    io.ConfigInfo.LoadMicroTaskReady := loadTaskIdle
    io.ConfigInfo.StoreMicroTaskReady := storeTaskIdle

    when(io.ConfigInfo.LoadMicroTaskValid && io.ConfigInfo.LoadMicroTaskReady){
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
        IsLoadConherent := io.ConfigInfo.Conherent
        IsLoadTranspose := io.ConfigInfo.Is_Transpose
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

    when(io.ConfigInfo.StoreMicroTaskValid && io.ConfigInfo.StoreMicroTaskReady){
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
      "AccMemoryLegacy: split channels share one config payload, load/store valid cannot be high together")



    // Design note: contiguous tensor virtual ranges would be the responsibility of the OS and compiler.

    // Reorder accumulator data before writing it to memory.
    // Likewise, reorder memory data before writing it into the scratchpad.


    // Design alternative: release consumed data early to reduce storage, at the cost of more SRAM ports instead of double buffering.
    // LLC transfer bandwidth is matched to the per-bank entry size.

    // Read the accumulator data through LLC, where it is expected to be cached.
    // Initialize registers in s_load_init.
    // Issue and receive data in s_load_working.
    // Complete the transfer in s_load_end.
    // Completed memory beats for full load, completed register writes for zero load.
    val TotalLoadSize = Reg(UInt(log2Ceil(Tensor_MN * Tensor_MN).W))
    val TotalRequestSize = Reg(UInt(log2Ceil(Tensor_MN * Tensor_MN).W)) // Total number of memory requests issued.
    val CurrentLoaded_BlockTensor_M_Iter = Reg(UInt(MatrixRegMaxTensorDimBitSize.W))
    val CurrentLoaded_BlockTensor_N_Iter = Reg(UInt(MatrixRegMaxTensorDimBitSize.W))

    // Map each in-flight source ID to its register bank and address.
    // This is a register table indexed by source ID.

    // val SoureceIdSearchTable = VecInit(Seq.fill(SoureceMaxNum){RegInit(new AccLoadSourceId)})
    val SoureceIdSearchTable = Reg(Vec(SoureceMaxNum, UInt((new AccLoadSourceId).getWidth.W)))
    private val sourceIndexBits = log2Ceil(SoureceMaxNum)

    val MaxRequestIter = Reg(UInt(log2Ceil(Tensor_MN * Tensor_MN).W))

    // Memory-response fill FIFO.
    // The fill FIFO buffers up to AccLoader0ReadFromMemoryFIFODepth responses.
    // While a slot is available, fill it with the following steps.
    // 1. Insert the data and advance the tail.
    // 2. Initialize MReg_Fill_FIFO_Time to zero.
    // 3. Record the first destination scratchpad address in MReg_Fill_FIFO_MReg_Addr.
    // 4. Append the fill-entry index to the destination bank's Bank_Fill_Search_FIFO.
    // 5. Advance Bank_Fill_Search_FIFO_Head for that bank.
    // Refill the register banks with the following steps.
    // 1. Check each bank for pending fill data.
    // 2. Locate its fill entry and advance the fill count; the entry is consumed at MAX_Fill_Times.
    // 3. Update the FIFO, tail and metadata table.
    val MReg_Fill_Table = Reg(Vec(AccLoader0ReadFromMemoryFIFODepth, UInt(outsideDataWidth.W)))
    val MReg_Fill_Table_MReg_Addr = Reg(Vec(AccLoader0ReadFromMemoryFIFODepth, UInt(log2Ceil(AccMatrixRegBankNEntries).W))) // Scratchpad address associated with the LLC response.
    val MReg_Fill_Table_TransposeLane = Reg(Vec(AccLoader0ReadFromMemoryFIFODepth, UInt(log2Ceil(AccMatrixRegNBanks).W)))
    val MReg_Fill_Table_Time = Reg(Vec(AccLoader0ReadFromMemoryFIFODepth, UInt((log2Ceil(outsideDataWidthByte / AccMatrixRegEntryByteSize) + 1).W))) // Remaining fill cycles for this response; release the entry when finished.
    val MReg_Fill_Table_IsTail = Reg(Vec(AccLoader0ReadFromMemoryFIFODepth, Bool()))
    val MReg_Fill_Table_Free = MReg_Fill_Table_Time.map(_ === 0.U)// Whether this FIFO entry can accept data.
    val MReg_Fill_Table_Valid = MReg_Fill_Table_Time.map(_ =/= 0.U)// Whether this FIFO entry contains valid data.
    val MReg_Fill_Table_Insert_Index = PriorityEncoder(MReg_Fill_Table_Free)// Index of the first free entry.
    val MReg_Fill_Table_Valid_Index = PriorityEncoder(MReg_Fill_Table_Valid)// First valid entry, used by RepeatRowLoad.
    val MReg_Fill_Table_Not_Full = MReg_Fill_Table_Free.reduce(_ || _)// Whether the FIFO has space.
    val MReg_Fill_Table_Not_Empty = MReg_Fill_Table_Valid.reduce(_ || _)// Whether the FIFO has data, used by RepeatRowLoad.
    val MReg_Fill_Table_Head = RegInit(0.U(log2Ceil(AccLoader0ReadFromMemoryFIFODepth).W))// FIFO head pointer, used by RepeatRowLoad.
    val MReg_Fill_Table_Tail = RegInit(0.U(log2Ceil(AccLoader0ReadFromMemoryFIFODepth).W))// FIFO tail pointer, used by RepeatRowLoad.
    val MAX_Fill_Times = outsideDataWidthByte/AccMatrixRegEntryByteSize

    val Repeat_Fill_Is_Working = RegInit(false.B)// Whether a repeated fill is active.
    val Repeat_Fill_Times = RegInit(0.U(log2Ceil(Tensor_MN).W))// Number of times this data must be written back.
    val Repeat_Fill_Group_Times = RegInit(0.U(log2Ceil(outsideDataWidthByte/AccMatrixRegEntryByteSize).W))// Number of times this data must be written back.
    val Repeat_Fill_Table_Index = RegInit(0.U(log2Ceil(AccLoader0ReadFromMemoryFIFODepth).W))// Index of this response in the fill FIFO.
    val Repeat_Fill_Request_Infight = RegInit(0.U(log2Ceil(AccLoader0ReadFromMemoryFIFODepth).W))// Track in-flight requests so their multi-cycle fills cannot overrun the available entries.

    val Bank_Fill_Search_FIFO = Reg(Vec(AccMatrixRegNBanks, Vec(AccLoader0ReadFromMemoryFIFODepth, UInt(log2Ceil(AccLoader0ReadFromMemoryFIFODepth).W)))) // Per-bank queue of fill-entry indices.
    val Bank_Fill_Search_FIFO_Head = Reg(Vec(AccMatrixRegNBanks, UInt(log2Ceil(AccLoader0ReadFromMemoryFIFODepth).W))) // Tail of the fill-entry queue targeting scratchpad bank x.
    val Bank_Fill_Search_FIFO_Tail = Reg(Vec(AccMatrixRegNBanks, UInt(log2Ceil(AccLoader0ReadFromMemoryFIFODepth).W)))
    val Bank_Fill_Search_FIFO_Full = WireInit(VecInit(Seq.fill(AccMatrixRegNBanks)(false.B)))
    val Bank_Fill_Search_FIFO_Empty = WireInit(VecInit(Seq.fill(AccMatrixRegNBanks)(true.B)))
    val Bank_Fill_Valid = Bank_Fill_Search_FIFO_Head.zip(Bank_Fill_Search_FIFO_Tail).map{case (h,t) => h =/= t}// Whether each bank has a pending scratchpad write.
    val Have_Bank_Fill = Bank_Fill_Valid.reduce(_ || _)// Whether any bank has a pending scratchpad write.

    for(i <- 0 until AccMatrixRegNBanks){
        Bank_Fill_Search_FIFO_Full(i) := Bank_Fill_Search_FIFO_Tail(i) === WrapInc(Bank_Fill_Search_FIFO_Head(i), AccLoader0ReadFromMemoryFIFODepth)// The FIFO is full.
        Bank_Fill_Search_FIFO_Empty(i) := Bank_Fill_Search_FIFO_Head(i) === Bank_Fill_Search_FIFO_Tail(i)// This bank has no pending scratchpad write.
    }

    val Request_M_Iter_Time = Reg(UInt(log2Ceil(Matrix_MN).W))
    // val Fill_N_Iter_Time = RegInit(0.U(log2Ceil(Tensor_MN).W))
    // Memory-read requests.
    switch(memoryload_state) {
        is(s_load_init) {
            memoryload_state := s_load_working
            loadRequestAddr := LoadTensorBlockBaseAddr
            loadBeatBase := LoadTensorBlockBaseAddr
            loadGroupBase := LoadTensorBlockBaseAddr
            TotalLoadSize := 0.U
            TotalRequestSize := 0.U
            CurrentLoaded_BlockTensor_M_Iter := 0.U
            CurrentLoaded_BlockTensor_N_Iter := 0.U
            MaxRequestIter := Mux(LoadMatrixRegTensor_N === 0.U, 0.U, LoadMatrixRegTensor_M * N_Beat_Count) // Total number of memory requests to issue.
            Bank_Fill_Search_FIFO_Head := 0.U.asTypeOf(Bank_Fill_Search_FIFO_Head)
            Bank_Fill_Search_FIFO_Tail := 0.U.asTypeOf(Bank_Fill_Search_FIFO_Tail)
            MReg_Fill_Table_Time := 0.U.asTypeOf(MReg_Fill_Table_Time)
            Request_M_Iter_Time := 0.U
            MReg_Fill_Table_Head := 0.U
            MReg_Fill_Table_Tail := 0.U
            Repeat_Fill_Times := 0.U
            Repeat_Fill_Group_Times := 0.U
            Repeat_Fill_Request_Infight := 0.U
            Repeat_Fill_Is_Working := false.B
        }
        is(s_load_working) {
            // Select the access traversal from MemoryOrder.
            // A ready request is accepted by LocalMMU, allowing the next request to proceed.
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

            // At most one of these three conditions may be true.
            assert(PopCount(Cat(Is_ZeroLoad, Is_FullLoad, Is_RepeatRowLoad)) === 1.U,
                   "Error! Load Task Type: Exactly one of Is_ZeroLoad, Is_FullLoad, Is_RepeatRowLoad should be true!")

            when(Is_FullLoad)
            {
                val tailTaskMask = VecInit((0 until outsideDataWidthByte).map(i => i.U < TailByteMask)).asUInt
                val fullTaskMask = Fill(outsideDataWidthByte, true.B)
                val RequestBeatIsTail = HasTail && (CurrentLoaded_BlockTensor_N_Iter === (N_Beat_Count - 1.U))

                val RequestMatrixRegBankId = (CurrentLoaded_BlockTensor_M_Iter + Request_M_Iter_Time) % AccMatrixRegNBanks.U // Destination register bank for this request.
                val RequestMatrixRegAddr = ((CurrentLoaded_BlockTensor_M_Iter + Request_M_Iter_Time) / AccMatrixRegNBanks.U) * (Tensor_MN.U / Matrix_MN.U) + (CurrentLoaded_BlockTensor_N_Iter << log2Ceil(MAX_Fill_Times)) // Destination register address for the first item in this memory request.
                val RequestMatrixRegTransposeBaseAddr =
                    CurrentLoaded_BlockTensor_N_Iter * (MAX_Fill_Times * (Tensor_MN / Matrix_MN)).U +
                    (CurrentLoaded_BlockTensor_M_Iter + Request_M_Iter_Time) / AccMatrixRegNBanks.U

                ReadRequest.bits.RequestAddr := loadRequestAddr

                // val CurrentBankID = RequestMatrixRegBankId
                // val CurrentFIFOIndex = FromMemoryLoaderReadFIFOHead

                val sourceId = Mux(IsLoadConherent,io.LoadLocalMMUIO.ConherentRequsetSourceID,io.LoadLocalMMUIO.nonConherentRequsetSourceID)


                ReadRequest.bits.RequestConherent := IsLoadConherent
                ReadRequest.bits.RequestSourceID := sourceId.bits
                ReadRequest.bits.RequestType_isWrite := false.B
                ReadRequest.bits.UseAllocatedSourceID := true.B
                ReadRequest.bits.MatrixPrefetchTag.foreach { tag =>
                  tag := MatrixPrefetchTagCodec.encode(
                    true.B,
                    PrefetchStream.get,
                    PrefetchTaskId.get
                  )
                }
                ReadRequest.bits.RequestMask := Fill(MMUMaskWidth, 1.U(1.W))
                ReadRequest.bits.IsTranspose := false.B
                ReadRequest.valid := (TotalRequestSize < MaxRequestIter)

                // The memory request has been accepted.
                when(ReadRequest.fire){
                    val TableItem = Wire(new AccLoadSourceId)
                    TableItem.MatrixRegBankId := RequestMatrixRegBankId
                    TableItem.MatrixRegAddr := Mux(IsLoadTranspose, RequestMatrixRegTransposeBaseAddr, RequestMatrixRegAddr)
                    TableItem.MatrixRegisTail := RequestBeatIsTail
                    SoureceIdSearchTable(sourceId.bits(sourceIndexBits - 1, 0)) := TableItem.asUInt

                    val nextBeatBase = loadBeatBase + outsideDataWidthByte.U
                    val nextGroupBase = loadGroupBase + (ApplicationTensor_C_Stride_M << log2Ceil(Matrix_MN))
                    Request_M_Iter_Time := Request_M_Iter_Time + 1.U// Advance across consecutive banks.
                    loadRequestAddr := loadRequestAddr + ApplicationTensor_C_Stride_M
                    when(Request_M_Iter_Time === (Matrix_MN - 1).U || (CurrentLoaded_BlockTensor_M_Iter + Request_M_Iter_Time) === LoadMatrixRegTensor_M - 1.U){
                        Request_M_Iter_Time := 0.U
                        CurrentLoaded_BlockTensor_N_Iter := CurrentLoaded_BlockTensor_N_Iter + 1.U
                        loadRequestAddr := nextBeatBase
                        loadBeatBase := nextBeatBase
                        when(CurrentLoaded_BlockTensor_N_Iter + 1.U === N_Beat_Count){
                            CurrentLoaded_BlockTensor_N_Iter := 0.U
                            CurrentLoaded_BlockTensor_M_Iter := CurrentLoaded_BlockTensor_M_Iter + Matrix_MN.U
                            loadGroupBase := nextGroupBase
                            loadBeatBase := nextGroupBase
                            loadRequestAddr := nextGroupBase
                        }
                    }
                    // Log the number of requests issued.
                    if (YJPAccMemoryDebugEnable)
                    {
                        printf("[AccMemory_Load<%d>]RequestMatrixRegAddr: %x,RequestMatrixRegBankId: %x,CurrentLoaded_BlockTensor_N_Iter: %x,CurrentLoaded_BlockTensor_M_Iter: %x,Request_M_Iter_Time: %x,RequestAddr: %x, RequestSourceID: %x, RequestConherent: %x, RequestType_isWrite: %x, RequestTimes: %d\n", io.DebugInfo.DebugTimeStampe, RequestMatrixRegAddr,RequestMatrixRegBankId,CurrentLoaded_BlockTensor_N_Iter,CurrentLoaded_BlockTensor_M_Iter,Request_M_Iter_Time,ReadRequest.bits.RequestAddr, ReadRequest.bits.RequestSourceID, ReadRequest.bits.RequestConherent, ReadRequest.bits.RequestType_isWrite, TotalRequestSize)
                    }
                    when(TotalRequestSize === MaxRequestIter){
                        //assert!
                        //error!
                    }.otherwise{
                        TotalRequestSize := TotalRequestSize + 1.U
                    }
                }

                // Resolve bank capacity in parallel with response arbitration.
                // The late source ID selects one bit on the path back to the MMU.
                val blocked = SoureceIdSearchTable.map { entry =>
                    Bank_Fill_Search_FIFO_Full(entry.asTypeOf(new AccLoadSourceId).MatrixRegBankId)
                }
                val responseId = ReadResponse.bits.ReseponseSourceID(sourceIndexBits - 1, 0)
                val bankFull = Mux1H(UIntToOH(responseId), blocked)
                ReadResponse.ready := MReg_Fill_Table_Not_Full && (!ReadResponse.valid || IsLoadTranspose || !bankFull)
                // Receive a memory response.
                // Map each in-flight source ID to its register bank and address.
                // Use the response source ID to find the destination register bank and address.
                when(ReadResponse.fire){
                    val searchEntry = SoureceIdSearchTable(responseId).asTypeOf(new AccLoadSourceId)
                    val MatrixRegBankId = searchEntry.MatrixRegBankId
                    val MatrixRegAddr = searchEntry.MatrixRegAddr
                    val ResponseData = ReadResponse.bits.ReseponseData
                    val FIFOIndex = Bank_Fill_Search_FIFO_Head(MatrixRegBankId)// Head fill-entry index for this bank; each bank has its own queue.

                    MReg_Fill_Table(MReg_Fill_Table_Insert_Index) := ResponseData
                    MReg_Fill_Table_MReg_Addr(MReg_Fill_Table_Insert_Index) := MatrixRegAddr
                    MReg_Fill_Table_TransposeLane(MReg_Fill_Table_Insert_Index) := MatrixRegBankId
                    MReg_Fill_Table_Time(MReg_Fill_Table_Insert_Index) := MAX_Fill_Times.U
                    MReg_Fill_Table_IsTail(MReg_Fill_Table_Insert_Index) := searchEntry.MatrixRegisTail

                    when(!IsLoadTranspose) {
                        Bank_Fill_Search_FIFO(MatrixRegBankId)(FIFOIndex) := MReg_Fill_Table_Insert_Index
                        Bank_Fill_Search_FIFO_Head(MatrixRegBankId) := WrapInc(Bank_Fill_Search_FIFO_Head(MatrixRegBankId), AccLoader0ReadFromMemoryFIFODepth)
                    }

                    // Log the data written back.
                    if (YJPAccMemoryDebugEnable)
                    {
                        printf("[AccMemory_Load<%d>]ResponseData: %x, MatrixRegBankId: %x, MatrixRegAddr: %x, FIFOIndex: %x\n",io.DebugInfo.DebugTimeStampe, ResponseData, MatrixRegBankId, MatrixRegAddr, FIFOIndex)
                    }
                }

                // Count a response once its last fragment has been written.
                val completedFills = WireInit(VecInit(Seq.fill(AccMatrixRegNBanks)(false.B)))
                when(IsLoadTranspose) {
                    HasScarhpadWrite := MReg_Fill_Table_Not_Empty
                    when(MReg_Fill_Table_Not_Empty && io.ToMatrixRegIO.LoadReadWriteResponse(MatrixRegTaskType.WriteFromMemoryLoaderIndex)) {
                        val CurrentFIFOIndex = MReg_Fill_Table_Valid_Index
                        val remaining = MReg_Fill_Table_Time(CurrentFIFOIndex)
                        val fillSlot = if (MAX_Fill_Times <= 2) 0.U else MAX_Fill_Times.U - remaining
                        val col = MReg_Fill_Table_TransposeLane(CurrentFIFOIndex)
                        val words = MReg_Fill_Table(CurrentFIFOIndex).asTypeOf(
                            Vec(outsideDataWidthByte / ResultWidthByte, UInt(ResultWidth.W)))
                        val tail = MReg_Fill_Table_IsTail(CurrentFIFOIndex)
                        val last = if (MAX_Fill_Times <= 2) true.B else
                            remaining <= 2.U || (tail && TailByteMask <= (fillSlot +& 2.U) * AccMatrixRegEntryByteSize.U)
                        completedFills(0) := last
                        for (slot <- 0 until (2 min MAX_Fill_Times); bank <- 0 until AccMatrixRegNBanks) {
                            val chunk = fillSlot + slot.U
                            val elem = (chunk * AccMatrixRegNBanks.U + bank.U)(log2Ceil(words.length) - 1, 0)
                            val valid = !tail || elem * ResultWidthByte.U < TailByteMask
                            val write = io.ToMatrixRegIO.WriteRequestToMatrixReg.WriteRequest(bank)(slot)
                            // The base carries the column and an aligned block row.
                            val logical = MReg_Fill_Table_MReg_Addr(CurrentFIFOIndex) | (chunk << log2Ceil(Tensor_MN / Matrix_MN))
                            write.BankAddr.bits := AccBlockLayout.remap(logical, Tensor_MN / Matrix_MN)
                            write.Data.bits := Fill(AccMatrixRegNBanks, words(elem))
                            write.ByteMask.bits := FillInterleaved(ResultWidthByte, UIntToOH(col, AccMatrixRegNBanks))
                            write.BankAddr.valid := valid
                            write.Data.valid := valid
                            write.ByteMask.valid := valid
                        }
                        MReg_Fill_Table_Time(CurrentFIFOIndex) := Mux(last, 0.U, remaining - 2.U)
                    }
                }.otherwise {
                    HasScarhpadWrite := Have_Bank_Fill
                    for (i <- 0 until AccMatrixRegNBanks){
                        when(Bank_Fill_Search_FIFO_Empty(i) === false.B){
                            val CurrentFIFOIndex = Bank_Fill_Search_FIFO(i)(Bank_Fill_Search_FIFO_Tail(i))
                            when(io.ToMatrixRegIO.LoadReadWriteResponse(MatrixRegTaskType.WriteFromMemoryLoaderIndex) === true.B)
                            {
                                // A beat of at most two words drains in one grant. The bank
                                // FIFO already identifies a complete, live entry in this case.
                                val remaining = MReg_Fill_Table_Time(CurrentFIFOIndex)
                                val lastPair = if (MAX_Fill_Times <= 2) true.B else remaining <= 2.U
                                completedFills(i) := lastPair
                                val MatrixRegWriteRequest = io.ToMatrixRegIO.WriteRequestToMatrixReg
                                val FIFOData = WireInit((VecInit(Seq.fill(MAX_Fill_Times)(0.U((8*AccMatrixRegEntryByteSize).W)))))
                                val fillSlot = MAX_Fill_Times.U - remaining
                                val currentIsTail = MReg_Fill_Table_IsTail(CurrentFIFOIndex)
                                val fullByteMask = Fill(AccMatrixRegEntryByteSize, true.B)
                                val tailByteMaskVec = Wire(Vec(MAX_Fill_Times, UInt(AccMatrixRegEntryByteSize.W)))
                                for (j <- 0 until MAX_Fill_Times) {
                                    val high = (j + 1) * AccMatrixRegEntryByteSize - 1
                                    val low = j * AccMatrixRegEntryByteSize
                                    tailByteMaskVec(j) := tailTaskMask(high, low)
                                }
                                FIFOData := MReg_Fill_Table(CurrentFIFOIndex).asTypeOf(FIFOData)
                                for (lane <- 0 until 2) {
                                    val laneValid = if (MAX_Fill_Times <= 2) (lane < MAX_Fill_Times).B else remaining > lane.U
                                    val laneSlot = if (MAX_Fill_Times <= 2) (lane % MAX_Fill_Times).U else
                                        (fillSlot + lane.U)(log2Ceil(MAX_Fill_Times) - 1, 0)
                                    val write = MatrixRegWriteRequest.WriteRequest(i)(lane)
                                    val base = MReg_Fill_Table_MReg_Addr(CurrentFIFOIndex)
                                    val logical = if (Tensor_MN / Matrix_MN >= MAX_Fill_Times) base | laneSlot else base + laneSlot
                                    write.BankAddr.bits := AccBlockLayout.remap(logical, Tensor_MN / Matrix_MN)
                                    write.BankAddr.valid := laneValid
                                    write.Data.bits := FIFOData(laneSlot)
                                    write.Data.valid := laneValid
                                    write.ByteMask.bits := Mux(currentIsTail, tailByteMaskVec(laneSlot), fullByteMask)
                                    write.ByteMask.valid := laneValid
                                }

                                MReg_Fill_Table_Time(CurrentFIFOIndex) := Mux(lastPair, 0.U, remaining - 2.U)
                                when(lastPair){
                                    Bank_Fill_Search_FIFO_Tail(i) := WrapInc(Bank_Fill_Search_FIFO_Tail(i), AccLoader0ReadFromMemoryFIFODepth)
                                }

                                if (YJPAccMemoryDebugEnable)
                                {
                                    // Log the fill count and FIFO index.
                                    printf("[AccMemory_Load<%d>]bankid: %d,CurrentFIFOIndex %d,ScartchPadAddr: %x, MReg_Fill_Table_Time(CurrentFIFOIndex): %d\n", io.DebugInfo.DebugTimeStampe,i.U, CurrentFIFOIndex, MReg_Fill_Table_MReg_Addr(CurrentFIFOIndex), MReg_Fill_Table_Time(CurrentFIFOIndex))
                                    printf("[AccMemory_Load<%d>]bankid: %d,ScartchPadAddr: %x, BankAddr: %x, Data: %x, ByteMask: %x\n", io.DebugInfo.DebugTimeStampe,i.U, MReg_Fill_Table_MReg_Addr(CurrentFIFOIndex), MatrixRegWriteRequest.BankAddr(i).bits, MatrixRegWriteRequest.Data(i).bits, MatrixRegWriteRequest.ByteMask(i).bits)
                                }
                            }.otherwise
                            {
                                if (YJPAccMemoryDebugEnable)
                                {
                                    printf("[AccMemory_Load<%d>]bankid: %d no authority\n", io.DebugInfo.DebugTimeStampe,i.U)
                                }
                            }
                        }
                    }
                }

                // Every bank retires at most one response. Keep the shared grant
                // out of the population count when a response fits one grant.
                val Current_Load_Fill_Size = if (MAX_Fill_Times <= 2) {
                    val grant = io.ToMatrixRegIO.LoadReadWriteResponse(MatrixRegTaskType.WriteFromMemoryLoaderIndex)
                    Mux(IsLoadTranspose, completedFills.head.asUInt, Mux(grant, PopCount(Bank_Fill_Valid), 0.U))
                } else PopCount(completedFills)

                TotalLoadSize := TotalLoadSize + Current_Load_Fill_Size

                if (YJPAccMemoryDebugEnable)
                {
                    when(Current_Load_Fill_Size =/= 0.U)
                    {
                        printf("[AccMemory_Load<%d>]Current_Load_Fill_Size: %d, TotalLoadSize: %d, MaxLoadSize: %d\n", io.DebugInfo.DebugTimeStampe, Current_Load_Fill_Size, TotalLoadSize, MaxRequestIter)
                    }
                }
                // Advance the state machine.
                when(TotalLoadSize === MaxRequestIter){
                    memoryload_state := s_load_end
                    if (YJPAccMemoryDebugEnable)
                    {
                        printf("[AccMemory_Load<%d>]LoadEnd\n",io.DebugInfo.DebugTimeStampe)
                    }
                }
            }

            when(Is_ZeroLoad)
            {
                // Each bank has separate even and odd SRAMs. Both lanes share the grant.
                require(AccMatrixRegBankNEntries % 2 == 0, "ZeroAcc requires paired bank entries")
                HasScarhpadWrite := true.B
                val zeroBeats = AccMatrixRegBankNEntries / 2
                for (bank <- 0 until AccMatrixRegNBanks; lane <- 0 until 2) {
                    val write = io.ToMatrixRegIO.WriteRequestToMatrixReg.WriteRequest(bank)(lane)
                    write.BankAddr.bits := Cat(TotalLoadSize, lane.U(1.W))
                    write.BankAddr.valid := true.B
                    write.Data.bits := 0.U
                    write.Data.valid := true.B
                    write.ByteMask.bits := Fill(AccMatrixRegEntryByteSize, true.B)
                    write.ByteMask.valid := true.B
                }

                when(io.ToMatrixRegIO.LoadReadWriteResponse(MatrixRegTaskType.WriteFromMemoryLoaderIndex) === true.B)
                {
                    TotalLoadSize := TotalLoadSize + 1.U
                    if (YJPAccMemoryDebugEnable)
                    {
                        printf("[AccMemory_Load<%d>]ZeroLoad, TotalLoadSize: %d\n",io.DebugInfo.DebugTimeStampe, TotalLoadSize)
                    }
                    when(TotalLoadSize === (zeroBeats - 1).U)
                    {
                        memoryload_state := s_load_end
                        if (YJPAccMemoryDebugEnable)
                        {
                            printf("[AccMemory_Load<%d>]ZeroLoadEnd\n",io.DebugInfo.DebugTimeStampe)
                        }
                    }
                }
            }

            // when(Is_RepeatRowLoad)
            // {
            //     // RepeatRowLoad writes each memory response many times; a full FIFO can stall TileLink for an extended interval.
            //     // Reserve a fill entry for each request to keep TileLink responses flowing; this may add latency without reducing memory throughput.
            //     // Load a complete row and repeat it; the row contains Tensor_N * C_DataWidth bytes.
            //     val sourceId = Mux(IsConherent,io.LocalMMUIO.ConherentRequsetSourceID,io.LocalMMUIO.nonConherentRequsetSourceID)
            //     val Max_RepeatRowLoad_Memory_Load_Times = Tensor_MN.U * C_DataWidth / outsideDataWidthByte.U // Total number of memory requests to issue.
            //     val Max_MReg_Write_Times = Tensor_MN*Tensor_MN*ResultWidthByte/AccMatrixReg_Total_Bandwidth // Total number of register writes.
            //     ReadRequest.bits.RequestAddr := Tensor_Block_BaseAddr +  CurrentLoaded_BlockTensor_N_Iter * C_DataWidth
            //     ReadRequest.bits.RequestConherent := IsConherent
            //     ReadRequest.bits.RequestSourceID := sourceId.bits
            //     ReadRequest.bits.RequestType_isWrite := false.B
            //     ReadRequest.valid := (TotalRequestSize < Max_RepeatRowLoad_Memory_Load_Times) && (Repeat_Fill_Request_Infight < (AccLoader0ReadFromMemoryFIFODepth-1).U)


            //     val Per_Load_Fill_MReg_Times = (Tensor_MN/Matrix_MN) * (outsideDataWidthByte/AccMatrixRegEntryByteSize)
            //     val Per_Data_Repeat_Times = (Tensor_MN/Matrix_MN) // Number of repeated register writes for each data group.
            //     val Per_Memory_Load_Have_Data_Write_Group = (outsideDataWidthByte/AccMatrixRegEntryByteSize)// Number of writeback groups in each memory response.
            //     val Per_Write_MReg_Addr_Add = (Tensor_MN / Matrix_MN).U // Scratchpad address increment between repetitions of a data group.

            //     // val Load_Time = CurrentLoaded_BlockTensor_N_Iter / (outsideDataWidthByte.U/C_DataWidth)

            //     // Vector access order.
            //     //01,23,45,67.....
            //     // N 0 1 2 3 4 5 6 7     AccMatrixRegData layout
            //     // M                               {bank  [0] [1]     [2] [3] }
            //     // 0   0 1 2 3 4 5 6 7   |addr    0 |      0   0       0   0
            //     //                       |        1 |      1   1       1   1
            //     //                       |        2 |      2   2       2   2
            //     //                       |        . |    .... ....   .... ....
            //     //                       |        . |    .... ....   .... ....
            //     //                       |       15 |     15   15     15   15
            //     //                       |       16 |      0   0       0   0
            //     //                       |       17 |    .... ....   .... ....
            //     //                       | ....................................
            //     //
            //     // Register writeback order.
            //     // 0,16,32,48,...: advance by Per_Write_MReg_Addr_Add for Per_Data_Repeat_Times writes.
            //     // 1,17,33,49,...: advance by Per_Write_MReg_Addr_Add for Per_Data_Repeat_Times writes.
            //     // Each memory response has Per_Memory_Load_Have_Data_Write_Group groups, each repeated Per_Data_Repeat_Times.

            //     // The memory request has been accepted.
            //     when(ReadRequest.fire){

            //         val TableItem = Wire(new AccLoadSourceId)
            //         TableItem.MatrixRegBankId := 0.U
            //         TableItem.MatrixRegAddr := TotalRequestSize * Per_Memory_Load_Have_Data_Write_Group.U// Register address of the first item in this response.
            //         SoureceIdSearchTable(sourceId.bits) := TableItem.asUInt

            //         CurrentLoaded_BlockTensor_N_Iter := CurrentLoaded_BlockTensor_N_Iter + outsideDataWidthByte.U / C_DataWidth
            //         Repeat_Fill_Request_Infight := Repeat_Fill_Request_Infight + 1.U
            //         if (YJPAccMemoryDebugEnable)
            //         {
            //             printf("[AccMemory_Load<%d>]RepeatRowLoad,CurrentLoaded_BlockTensor_N_Iter: %x, RequestAddr: %x, RequestSourceID: %x, RequestConherent: %x, RequestType_isWrite: %x\n", io.DebugInfo.DebugTimeStampe, CurrentLoaded_BlockTensor_N_Iter, ReadRequest.bits.RequestAddr, ReadRequest.bits.RequestSourceID, ReadRequest.bits.RequestConherent, ReadRequest.bits.RequestType_isWrite)
            //         }
            //         when(TotalRequestSize === Max_RepeatRowLoad_Memory_Load_Times){
            //             //assert!
            //             //error!
            //         }.otherwise{
            //             TotalRequestSize := TotalRequestSize + 1.U
            //         }
            //     }

            //     io.LocalMMUIO.Response.ready := true.B
            //     when(io.LocalMMUIO.Response.fire){
            //         val sourceId = io.LocalMMUIO.Response.bits.ReseponseSourceID
            //         val ResponseData = io.LocalMMUIO.Response.bits.ReseponseData
            //         val FIFOIndex = MReg_Fill_Table_Insert_Index
            //         MReg_Fill_Table(FIFOIndex) := ResponseData
            //         MReg_Fill_Table_MReg_Addr(FIFOIndex) := SoureceIdSearchTable(sourceId).asTypeOf(new AccLoadSourceId).MatrixRegAddr
            //         MReg_Fill_Table_Time(FIFOIndex) := 1.U// Use this count as a valid marker.

            //         if (YJPAccMemoryDebugEnable)
            //         {
            //             printf("[AccMemory_Load<%d>]RepeatRowLoad, ResponseData: %x, FIFOIndex: %x\n", io.DebugInfo.DebugTimeStampe, ResponseData, FIFOIndex)
            //         }
            //     }


            //     when(MReg_Fill_Table_Not_Empty && Repeat_Fill_Is_Working === false.B)
            //     {
            //         Repeat_Fill_Is_Working := true.B
            //         Repeat_Fill_Table_Index := MReg_Fill_Table_Valid_Index
            //         Repeat_Fill_Times := 0.U
            //         Repeat_Fill_Group_Times := 0.U
            //     }

            //     when(Repeat_Fill_Is_Working)
            //     {
            //         val CurrentFIFOData = MReg_Fill_Table(Repeat_Fill_Table_Index)
            //         val All_Group_Data = WireInit((VecInit(Seq.fill(Per_Memory_Load_Have_Data_Write_Group)(0.U(AccMatrixRegEntryBitSize.W)))))
            //         All_Group_Data := CurrentFIFOData.asTypeOf(All_Group_Data)
            //         val MReg_Write_Addr = MReg_Fill_Table_MReg_Addr(Repeat_Fill_Table_Index) + Repeat_Fill_Times * Per_Write_MReg_Addr_Add + Repeat_Fill_Group_Times

            //         val MatrixRegWriteRequest = io.ToMatrixRegIO.WriteRequestToMatrixReg

            //         for (i <- 0 until AccMatrixRegNBanks)
            //         {
            //             MatrixRegWriteRequest.BankAddr(i).bits := MReg_Write_Addr
            //             MatrixRegWriteRequest.BankAddr(i).valid := true.B
            //             MatrixRegWriteRequest.Data(i).bits := All_Group_Data(Repeat_Fill_Group_Times)
            //             MatrixRegWriteRequest.Data(i).valid := true.B
            //         }

            //         HasScarhpadWrite := true.B

            //         {
            //             Repeat_Fill_Times := Repeat_Fill_Times + 1.U
            //             TotalLoadSize := TotalLoadSize + 1.U
            //             when(Repeat_Fill_Times === (Per_Data_Repeat_Times - 1).U)
            //             {
            //                 Repeat_Fill_Times := 0.U
            //                 Repeat_Fill_Group_Times := Repeat_Fill_Group_Times + 1.U
            //                 when(Repeat_Fill_Group_Times === (Per_Memory_Load_Have_Data_Write_Group - 1).U)
            //                 {
            //                     Repeat_Fill_Group_Times := 0.U
            //                     Repeat_Fill_Is_Working := false.B
            //                     Repeat_Fill_Request_Infight := Repeat_Fill_Request_Infight - 1.U
            //                     when(ReadRequest.fire)
            //                     {
            //                         Repeat_Fill_Request_Infight := Repeat_Fill_Request_Infight
            //                     }
            //                     MReg_Fill_Table_Time(Repeat_Fill_Table_Index) := 0.U
            //                 }
            //             }
            //             if (YJPAccMemoryDebugEnable)
            //             {
            //                 printf("[AccMemory_Load<%d>]RepeatRowLoad,Repeat_Fill_Times:  %d,TotalLoadSize:  %d,Repeat_Fill_Group_Times:  %d, MReg_Write_Addr: %x, Data: %x\n", io.DebugInfo.DebugTimeStampe,Repeat_Fill_Times,TotalLoadSize,Repeat_Fill_Group_Times, MReg_Write_Addr, All_Group_Data(Repeat_Fill_Group_Times))
            //             }
            //         }
            //     }

            //     when(TotalLoadSize === (Max_MReg_Write_Times).U)
            //     {
            //         memoryload_state := s_load_end
            //         if (YJPAccMemoryDebugEnable)
            //         {
            //             printf("[AccMemory_Load<%d>]RepeatRowLoadEnd\n", io.DebugInfo.DebugTimeStampe)
            //         }
            //     }
            // }
        }
        is(s_load_end) {
            io.ConfigInfo.LoadMicroTaskEndValid := true.B
            when(io.ConfigInfo.LoadMicroTaskEndReady && io.ConfigInfo.LoadMicroTaskEndValid){
                memoryload_state := s_load_idle
                if (YJPAccMemoryDebugEnable)
                {
                    printf("[AccMemory_Load<%d>]Load Finish\n",io.DebugInfo.DebugTimeStampe)
                }
            }
        }
    }


    override protected def storeSourceId(memory: LocalMMUIO, lane: UInt, serial: UInt): UInt =
        memory.ConherentRequsetSourceID.bits

    override protected def sendStoreLines(output: StoreOutput): Unit = {
        import output._
        val banks = AccMatrixRegNBanks
        val groups = Module(new Queue(Vec(banks, UInt(outsideDataWidth.W)), 2))
        groups.io.enq.valid := enqueue.head
        groups.io.enq.bits := payload
        assert(!groups.io.enq.valid || groups.io.enq.ready)
        space.foreach(_ := (groups.io.count +& groups.io.enq.valid < 2.U))
        val lane = Reg(UInt((log2Ceil(banks) max 1).W))
        val sendRow = Reg(UInt(MatrixRegMaxTensorDimBitSize.W))
        val sendBeat = Reg(UInt(MatrixRegMaxTensorDimBitSize.W))
        val last = lane === (banks - 1).U || sendRow + lane === rows - 1.U
        request(0, lane, groups.io.deq.bits(lane), groups.io.deq.valid, sendRow + lane, sendBeat, sentCount)
        groups.io.deq.ready := memory.Request(0).fire && last
        when(init) { lane := 0.U }.elsewhen(memory.Request(0).fire) { lane := Mux(last, 0.U, lane + 1.U) }
        advance(groups.io.deq.fire, sendRow, sendBeat, 0)
    }

    val storeDone = driveAccStore(
        true, memorystore_state === s_store_init, memorystore_state === s_store_working,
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

// ACC store path shared by the legacy and configurable backends.
// Numeric ordinary stores read each bank independently. Transpose stores read
// all banks together so their responses can form the columns of a block pair.
trait AccStorePath { this: CuteModule =>
    protected final class StoreOutput(
        val memory: LocalMMUIO, val working: Bool, val init: Bool, val rows: UInt, val countWidth: Int,
        val payload: Vec[UInt], val enqueue: Vec[Bool], val space: Vec[Bool], val sentCount: UInt,
        val request: (Int, UInt, UInt, Bool, UInt, UInt, UInt) => Unit,
        val advance: (Bool, UInt, UInt, Int) => Unit
    )
    protected def sendStoreLines(output: StoreOutput): Unit
    protected def storeSourceId(memory: LocalMMUIO, lane: UInt, serial: UInt): UInt
    protected def driveAccStore(
        legacy: Boolean,
        init: Bool,
        working: Bool,
        transpose: Bool,
        m: UInt,
        n: UInt,
        base: UInt,
        stride: UInt,
        coherent: Bool,
        trace: Option[UInt],
        reg: AccMemoryMatrixRegIO,
        memory: LocalMMUIO,
        wantRead: Bool
    ): Bool = {
        val banks = AccMatrixRegNBanks
        val elements = outsideDataWidthByte / ResultWidthByte
        val chunks = elements / banks
        require(chunks >= 1 && isPow2(chunks))
        val slots = chunks min 2
        val phases = chunks / slots
        val blockCols = Tensor_MN / banks
        val rows = Mux(transpose, n, m)
        val cols = Mux(transpose, m, n)
        val fullBeats = cols >> log2Ceil(elements)
        val tail = cols % elements.U
        val beats = fullBeats +& tail.orR
        val tailMask = VecInit((0 until elements).map(i => i.U < tail)).asUInt
        val nonEmpty = rows.orR && cols.orR
        val countWidth = log2Ceil(Tensor_MN * Tensor_MN + 1)

        // Each lane walks every bank-sized group of rows in memory order.
        def advance(fire: Bool, row: UInt, colBeat: UInt, first: Int): Unit = {
            when(init) {
                row := first.U
                colBeat := 0.U
            }.elsewhen(fire) {
                when(colBeat === beats - 1.U) {
                    row := row + banks.U
                    colBeat := 0.U
                }.otherwise { colBeat := colBeat + 1.U }
            }
        }
        // Legacy sends each group through one memory lane.
        val joint = if (legacy) true.B else transpose
        val grant = reg.StoreReadWriteResponse(MatrixRegTaskType.ReadFromMemoryLoaderIndex)
        val space = Wire(Vec(banks, Bool()))
        val readBank = Wire(Vec(banks, Bool()))
        // Cursor zero also walks the joint path. Sending a queued beat has its own cursor below.
        val cursors = (0 until (if (legacy) 1 else banks)).map { bank =>
            val row = Reg(UInt(MatrixRegMaxTensorDimBitSize.W))
            val beat = Reg(UInt(MatrixRegMaxTensorDimBitSize.W))
            val phase = Reg(UInt((log2Ceil(phases) max 1).W))
            val last = phase === (phases - 1).U
            val step = readBank(bank) && ((bank == 0).B || !joint)
            when(init) {
                phase := 0.U
            }.elsewhen(step) {
                if (phases > 1) phase := Mux(last, 0.U, phase + 1.U)
            }
            advance(step && last, row, beat, bank)
            (row, beat, phase)
        }
        val groupRow = cursors.head._1
        val lanes = VecInit((0 until banks).map(i => groupRow + i.U < rows))
        val jointCredit = if (legacy) space.head else (0 until banks).map(i => !lanes(i) || space(i)).reduce(_ && _)
        val jointReady = groupRow < rows && jointCredit
        val demand = Wire(Vec(banks, Bool()))
        wantRead := working && demand.asUInt.orR
        val enqueue = Wire(Vec(banks, Bool()))
        val readPort = reg.ReadRequestToMatrixReg
        val payload = Wire(Vec(banks, UInt(outsideDataWidth.W)))
        for (bank <- 0 until banks) {
            val (row, beat, phase) = cursors(if (legacy) 0 else bank)
            demand(bank) := nonEmpty && Mux(joint, jointReady, row < rows && space(bank))
            readBank(bank) := working && demand(bank) && grant
            val returning = RegNext(readBank(bank), false.B)
            val activePhase = Mux(joint, cursors.head._3, phase)
            val returnedPhase = RegEnable(activePhase, readBank(bank))
            val emit = RegNext(readBank(bank) && (!joint || lanes(bank)), false.B)
            enqueue(bank) := emit && returnedPhase === (phases - 1).U
            def blockOffset(b: UInt, p: UInt, slot: Int): UInt =
                (b << log2Ceil(chunks)) + (p << log2Ceil(slots)) + slot.U
            for (slot <- 0 until 2) {
                val horizontal = (row >> log2Ceil(banks)) * blockCols.U + blockOffset(beat, phase, slot)
                val vertical = blockOffset(cursors.head._2, cursors.head._3, slot) * blockCols.U +
                    (groupRow >> log2Ceil(banks))
                val addr = readPort.BankAddr(bank)(slot)
                addr.valid := readBank(bank) && (slot < slots).B
                addr.bits := AccBlockLayout.remap(Mux(transpose, vertical, horizontal), blockCols)
                when(returning && (slot < slots).B) {
                    assert(readPort.ReadResponseData(bank)(slot).valid, "Missing synchronous ACC store response")
                }
            }
            // A transpose response combines the same element position across the banks.
            val slices = (0 until slots).map { slot =>
                val column = VecInit((0 until banks).map { source =>
                    val word = readPort.ReadResponseData(source)(slot).bits
                    word((bank + 1) * ResultWidth - 1, bank * ResultWidth)
                }).asUInt
                Mux(transpose, column, readPort.ReadResponseData(bank)(slot).bits)
            }
            val piece = VecInit(slices).asUInt
            // The default geometry produces a complete beat from one block pair.
            if (phases == 1) payload(bank) := piece
            else {
                val earlier = (0 until phases - 1).map(i => RegEnable(piece, returning && returnedPhase === i.U))
                payload(bank) := VecInit(earlier :+ piece).asUInt
            }
        }
        when(init && nonEmpty) {
            assert(base % outsideDataWidthByte.U === 0.U, "Unaligned ACC store base")
            when(rows > 1.U) {
                val bytes = cols * ResultWidthByte.U
                // TODO: Support overlapping output rows when ordered writes are available.
                assert(stride % outsideDataWidthByte.U === 0.U &&
                    stride >= bytes && (0.U(MMUAddrWidth.W) - stride) >= bytes, "Unaligned or overlapping ACC store rows")
            }
        }

        val sentCount = Reg(UInt(countWidth.W))
        val ackCount = Reg(UInt(countWidth.W))
        val total = rows * beats
        def request(port: Int, lane: UInt, data: UInt, valid: Bool, row: UInt, colBeat: UInt, serial: UInt): Unit = {
            val req = memory.Request(port)
            req.valid := valid && working
            req.bits.RequestAddr := base + row * stride + (colBeat << log2Ceil(outsideDataWidthByte))
            req.bits.RequestConherent := coherent
            req.bits.RequestType_isWrite := true.B
            req.bits.UseAllocatedSourceID := legacy.B
            req.bits.RequestSourceID := storeSourceId(memory, lane, serial)
            // HBL2 only supports full-line writes. Zero the unused elements of a partial beat.
            val keep = Mux(colBeat === fullBeats, tailMask, Fill(elements, true.B))
            req.bits.RequestData := data & FillInterleaved(ResultWidth, keep)
            req.bits.RequestMask := Fill(MMUMaskWidth, true.B)
            req.bits.IsTranspose := false.B
            req.bits.MatrixPrefetchTag.foreach(_ := 0.U)
            req.bits.MatrixTraceTag.zip(trace).foreach { case (to, from) => to := from }
        }
        sendStoreLines(new StoreOutput(memory, working, init, rows, countWidth, payload, enqueue, space,
            sentCount, request, advance))
        val responses = if (legacy) memory.Response.take(1) else memory.Response.toSeq
        responses.foreach(_.ready := working)
        when(init) {
            sentCount := 0.U
            ackCount := 0.U
        }.elsewhen(working) {
            sentCount := sentCount + PopCount(memory.Request.map(_.fire))
            ackCount := ackCount + PopCount(responses.map(_.fire))
            assert(ackCount <= sentCount && sentCount <= total, "ACC store transaction count mismatch")
        }
        working && ackCount === total && sentCount === total
    }
}
