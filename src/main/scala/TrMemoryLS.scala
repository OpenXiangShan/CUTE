package cute

import chisel3._
import chisel3.util._
import difftest._
import org.chipsalliance.cde.config._
import xscache.coupledL2.prefetch.MatrixPrefetchTagCodec

/** TR element geometry. Shifts and slices for each legal EEW are fixed at elaboration. */
object TrElementWidth {
    def formats = Seq(Bundles.MSew.e4 -> 4, Bundles.MSew.e8 -> 8,
        Bundles.MSew.e16 -> 16, Bundles.MSew.e32 -> 32)

    def select(widths: UInt)(value: Int => UInt): UInt =
        Mux1H(formats.map { case (sew, bits) => (widths === sew) -> value(bits) })

    def rowBytes(elements: UInt, widths: UInt): UInt =
        select(widths)(bits => if (bits < 8) (elements +& 1.U) >> 1 else elements << log2Ceil(bits / 8))
}

/** Issue in memory coordinates. The low source-id routing field still selects
  * a response queue; the remaining bits locate the line without an order assumption.
  */
private[cute] class TrLineLoader(unit: Int, legacy: Boolean)(implicit p: Parameters) extends CuteModule {
    private val lanes = if (legacy) 1 else TrMatrixRegNBanks
    private val bankBits = log2Ceil(TrMatrixRegNBanks)
    private val addrBits = log2Ceil(TrMatrixRegBankNEntries)
    private val rowBits = log2Ceil((Tensor_MN max (2 * Tensor_K)) + 1)
    private val beatBits = log2Ceil(((Tensor_MN * 4 max Tensor_K) / 64) + 1)
    private val countBits = log2Ceil(Tensor_MN * Tensor_K / 64 + (2 * Tensor_K max Tensor_MN) + 1)
    val io = IO(new Bundle {
        val ConfigInfo = Flipped(new TrLoadTaskConfigIO)
        val LocalMMUIO = Flipped(new LocalMMUIO)
        val MatrixRegId = Output(UInt(TrMatrixRegIdWidth.W))
        val lines = Vec(lanes, Decoupled(new TrLineWrite(Tensor_MN, Tensor_K)))
        val perfProbe = Output(new TrLoadPerfProbe)
    })
    private val cfg = io.ConfigInfo
    private val idle :: run :: finish :: Nil = Enum(3)
    private val state = RegInit(idle)
    cfg.MicroTaskReady := state === idle
    cfg.MicroTaskEndValid := state === finish
    private val accept = cfg.MicroTaskValid && cfg.MicroTaskReady
    private val zero = RegEnable(cfg.LoadTaskInfo.Is_ZeroLoad, accept)
    private val transpose = RegEnable(cfg.Is_Transpose && !cfg.LoadTaskInfo.Is_ZeroLoad, accept)
    private val sew = RegEnable(cfg.Tensor.widths, accept)
    private val base = RegEnable(cfg.Tensor.baseVaddr, accept)
    private val stride = RegEnable(cfg.Tensor.stride, accept)
    private val coherent = RegEnable(cfg.Conherent, accept)
    private val taskRows = Mux(cfg.LoadTaskInfo.Is_ZeroLoad, Tensor_MN.U, cfg.MatrixRegTensor_M)
    private val taskBeats = Mux(cfg.LoadTaskInfo.Is_ZeroLoad, (Tensor_K / 64).U, cfg.Tensor.K_Beat_Count)
    private val rows = RegEnable(taskRows, accept)
    private val beats = RegEnable(taskBeats, accept)
    private val tailLength = (cfg.Tensor.TailByteMask << 1) - cfg.Tensor.oddE4Tail
    private val tailMask = RegEnable(Mux(cfg.Tensor.HasTail && !cfg.LoadTaskInfo.Is_ZeroLoad,
        VecInit((0 until 128).map(i => i.U < tailLength)).asUInt, Fill(128, true.B)), accept)
    io.MatrixRegId := RegEnable(cfg.MatrixRegId, accept)
    private val remaining = RegInit(0.U(countBits.W))
    private val acceptedLines = PopCount(io.lines.map(_.fire))
    when (accept) {
        if (unit == 1) { assert(!cfg.Is_Transpose && !cfg.LoadTaskInfo.Is_ZeroLoad) }
        remaining := taskRows * taskBeats
        state := Mux(taskRows === 0.U || taskBeats === 0.U, finish, run)
    }
    when (state === run) {
        assert(acceptedLines <= remaining)
        remaining := remaining - acceptedLines
        when (acceptedLines === remaining) { state := finish }
    }
    when (cfg.MicroTaskEndValid && cfg.MicroTaskEndReady) { state := idle }

    io.perfProbe := 0.U.asTypeOf(io.perfProbe)
    if (!legacy) {
        val requested = RegInit(0.U(countBits.W))
        val fires = VecInit(io.LocalMMUIO.Request.map(_.fire))
        when (accept && !cfg.Is_Transpose) { requested := 0.U }
            .elsewhen (!transpose) { requested := requested + PopCount(fires) }
        io.perfProbe.loadTotalFired := requested
        io.perfProbe.loadPerfectBatch := !transpose && fires.asUInt.andR
    }
    private val fullWidth = !legacy && lanes == 8 && L2NBanks == 8 &&
        (if (unit == 0) TrLoader0ResponseChannelCount else TrLoader1ResponseChannelCount) == 8
    private val permutationValid = if (ABBatchScheduleMode == ABBatchSchedule.Permute && fullWidth) {
        val counts = (1 to Tensor_MN / lanes).filter(ABBatchSchedule.coprime(ABBatchPermutationMul, _))
        RegEnable(counts.map(c => (taskRows / lanes.U) === c.U).reduce(_ || _), accept)
    } else true.B
    private val prefetch = if (legacy && EnableMatrixPrefetch) Some(RegEnable(
        MatrixPrefetchTagCodec.encode(true.B, cfg.PrefetchStream.get, cfg.PrefetchTaskId.get), accept)) else None
    for ((req, i) <- io.LocalMMUIO.Request.zipWithIndex) {
        val rsp = io.LocalMMUIO.Response(i)
        if (i >= lanes) {
            req.valid := false.B
            req.bits := 0.U.asTypeOf(req.bits)
            rsp.ready := false.B
        } else {
            val row = RegInit(i.U(rowBits.W))
            val beat = RegInit(0.U(beatBits.W))
            val batch = row >> bankBits
            val complete = rows >> bankBits
            val memoryRow = if (fullWidth && ABBatchScheduleEnable) {
                val order = ABBatchSchedule.batch(batch, complete, ABBatchScheduleMode,
                    ABBatchRotateOffset, ABBatchPermutationMul)
                Mux(!transpose && !zero && permutationValid && batch < complete,
                    (order << bankBits) | i.U, row)
            } else row
            val active = state === run && row < rows
            // Keep the bridge's existing bank field at addrBits. Only the
            // executing loader interprets the high coordinate bits on return.
            val tag = Cat(beat, memoryRow(rowBits - 1, 0), 0.U(addrBits.W))
            require(tag.getWidth <= 60)
            val offer = Wire(Decoupled(new MMURequestIO))
            offer.bits := 0.U.asTypeOf(offer.bits)
            offer.valid := active && !zero
            offer.bits.IsTranspose := transpose
            offer.bits.RequestMask := Fill(MMUMaskWidth, true.B)
            offer.bits.RequestConherent := coherent
            offer.bits.RequestSourceID := tag
            prefetch.foreach(t => offer.bits.MatrixPrefetchTag.get := Mux(transpose, 0.U, t))
            if (legacy) { req <> offer } else { req <> Queue(offer, 2) }

            val line = io.lines(i)
            val buffered = Queue(rsp, TrLoadResponseFifoDepth, pipe = true, flow = true)
            val id = buffered.bits.ReseponseSourceID >> addrBits
            val outer = Mux(zero, row, id(rowBits - 1, 0))
            val k = Mux(zero, beat, id(rowBits + beatBits - 1, rowBits))
            line.valid := state === run && Mux(zero, active, buffered.valid)
            buffered.ready := state === run && !zero && line.ready
            line.bits.position.fromMemory(outer, k, transpose, sew)
            line.bits.data := Mux(zero, 0.U, buffered.bits.ReseponseData)
            line.bits.mask := Mux(k === beats - 1.U, tailMask, Fill(128, true.B))
            val advance = offer.fire || (zero && line.fire)
            val lastBeat = beat +& 1.U === beats
            when (accept) { row := i.U; beat := 0.U }
            if (legacy) {
                // Match the legacy address walk: rows within a beat, then beats within a group.
                val address = Reg(UInt(MMUAddrWidth.W))
                val groupBase = Reg(UInt(MMUAddrWidth.W))
                val beatBase = Reg(UInt(MMUAddrWidth.W))
                offer.bits.RequestAddr := address
                when (accept) {
                    address := cfg.Tensor.baseVaddr
                    groupBase := cfg.Tensor.baseVaddr
                    beatBase := cfg.Tensor.baseVaddr
                }
                when (advance) {
                    val endGroup = row(bankBits - 1, 0).andR || row +& 1.U === rows
                    when (!endGroup) {
                        row := row + 1.U
                        address := address + stride
                    }.elsewhen (!lastBeat) {
                        val nextBeat = beatBase + outsideDataWidthByte.U
                        row := batch << bankBits
                        beat := beat + 1.U
                        beatBase := nextBeat
                        address := nextBeat
                    }.otherwise {
                        val nextGroup = groupBase + (stride << bankBits)
                        row := (batch +& 1.U) << bankBits
                        beat := 0.U
                        groupBase := nextGroup
                        beatBase := nextGroup
                        address := nextGroup
                    }
                }
            } else {
                offer.bits.RequestAddr := base + memoryRow * stride + (beat << 6)
                when (advance) {
                    when (lastBeat) { row := row + lanes.U; beat := 0.U }
                      .otherwise { beat := beat + 1.U }
                }
            }
        }
    }
    if (EnableDifftest) {
        DifftestModule.addCppMacro("CONFIG_DIFF_AMU_AB_WORDS_PER_BANK", TrMatrixRegEntryBitSize / 64)
        DifftestModule.addCppMacro("CONFIG_DIFF_AMU_AB_REG_SIZE_BYTES", TrMatrixRegSize)
        val probe = Module(new TrLineHash(Tensor_MN, Tensor_K, lanes))
        for ((w, line) <- probe.io.writes.zip(io.lines)) {
            w.valid := line.fire
            w.bits := line.bits
        }
        probe.io.memoryRows := rows
        probe.io.finish := cfg.MicroTaskEndValid && cfg.MicroTaskEndReady
        val event = CuteDifftest(new DiffAmuHashEvent, delay = 0, dontCare = true)
        val pc = RegEnable(cfg.pc.get, accept)
        val coreid = RegEnable(cfg.coreid.get, accept)
        event.pc := ShiftRegister(pc, 2)
        event.coreid := ShiftRegister(coreid, 2)
        event.index := unit.U
        event.valid := probe.io.valid
        event.hashLo := probe.io.checksum
        event.byteCount := probe.io.count
    }

}

/** Stream full memory lines from an aligned group of register reads. The
  * metadata queue advances with the SRAM request and retires only when all
  * active memory lanes accepted their line. No partial line is retained.
  */
private[cute] class TrLineStorer(lanes: Int, legacy: Boolean)(implicit p: Parameters) extends CuteModule {
    require(Set(1, 2, 4, 8)(lanes) && lanes <= TrMatrixRegNBanks)
    require(!legacy || lanes == 1)
    require(outsideDataWidthByte == 64)
    val io = IO(new TrStoreIO(lanes))
    private val idle :: issue :: drain :: finish :: Nil = Enum(4)
    private val state = RegInit(idle)
    private val command = Reg(new TrStoreCommand)
    private val countBits = log2Ceil(Tensor_MN * Tensor_K / 64 + 1)
    private val rowBits = log2Ceil((Tensor_MN max (Tensor_K * 2)) + 1)
    private val byteBits = log2Ceil(((Tensor_MN * 4) max Tensor_K) + 1)
    private val row = RegInit(0.U(rowBits.W))
    private val offset = RegInit(0.U(byteBits.W))
    private val groupBase = Reg(UInt((MMUAddrWidth - 6).W))
    private val stride = command.stride >> 6
    private val serial = RegInit(0.U(countBits.W))
    private val outstanding = RegInit(0.U(countBits.W))
    private val sent = RegInit(0.U(lanes.W))
    private val memoryRows = Mux(command.transpose, command.columns, command.rows)
    private val rowBytes = TrElementWidth.rowBytes(Mux(command.transpose, command.rows, command.columns), command.widths)

    class Group extends Bundle {
        val base = UInt((MMUAddrWidth - 6).W)
        val serial = UInt(countBits.W)
    }
    private val metadata = Module(new Queue(new Group, 2, pipe = true))
    io.read.valid := state === issue && metadata.io.enq.ready
    metadata.io.enq.valid := state === issue && io.read.ready
    metadata.io.enq.bits.base := groupBase + (offset >> 6)
    metadata.io.enq.bits.serial := serial
    for ((port, i) <- io.read.bits.zipWithIndex) {
        val outer = row +& i.U
        port.valid := outer < memoryRows
        port.bits.fromMemory(outer, offset >> 6, command.transpose, command.widths)
    }
    when (io.read.fire) {
        serial := serial + PopCount(io.read.bits.map(_.valid))
        when (offset +& 64.U === rowBytes) {
            offset := 0.U
            row := row + lanes.U
            groupBase := groupBase + (stride << log2Ceil(lanes))
            when (row +& lanes.U >= memoryRows) { state := drain }
        }.otherwise {
            offset := offset + 64.U
        }
    }
    io.regId := command.regId
    io.command.ready := state === idle
    io.done.valid := state === finish
    io.done.bits := true.B
    when (io.done.fire) { state := idle }
    when (io.command.fire) {
        val newCommand = io.command.bits
        val nonempty = newCommand.rows =/= 0.U && newCommand.columns =/= 0.U
        val bytes = TrElementWidth.rowBytes(Mux(newCommand.transpose, newCommand.rows, newCommand.columns), newCommand.widths)
        val rows = Mux(newCommand.transpose, newCommand.columns, newCommand.rows)
        assert(newCommand.widths <= Bundles.MSew.e32 || newCommand.widths === Bundles.MSew.e4,
            "TR store supports raw e4/e8/e16/e32")
        assert(newCommand.rows <= Tensor_MN.U && TrElementWidth.rowBytes(newCommand.columns, newCommand.widths) <= Tensor_K.U,
            "TR store exceeds the architectural register geometry")
        when (nonempty) {
            assert(newCommand.base(5, 0) === 0.U, "TR store requires a 64-byte aligned base")
            // TODO(tr-store-tail): add masked L2 writes or a reviewed RMW path.
            // The current CUTE/L2 Put path only accepts complete 64-byte lines;
            // never round up and overwrite bytes outside the requested tile.
            assert(bytes(5, 0) === 0.U && bytes =/= 0.U,
                "TR store requires each effective row to contain a multiple of 64 bytes; partial stores are not implemented")
            when (newCommand.widths === Bundles.MSew.e4) {
                assert(!Mux(newCommand.transpose, newCommand.rows(0), newCommand.columns(0)), "TR store does not support a partial e4 byte")
            }
            when (rows > 1.U) {
                assert(newCommand.stride(5, 0) === 0.U,
                    "TR store requires a 64-byte aligned stride")
                // TODO(tr-store-overlap): support overlapping rows only with reviewed write ordering.
                assert(newCommand.stride >= bytes,
                    "TR store does not support overlapping destination rows")
            }
        }
        command := newCommand
        row := 0.U
        offset := 0.U
        groupBase := newCommand.base >> 6
        serial := 0.U
        state := Mux(nonempty, issue, finish)
    }

    val active = VecInit(io.result.bits.map(_.valid)).asUInt
    val fires = Wire(Vec(lanes, Bool()))
    for ((req, i) <- io.memory.Request.zipWithIndex) {
        req.bits := 0.U.asTypeOf(req.bits)
        req.valid := false.B
        if (i < lanes) {
            req.valid := metadata.io.deq.valid && io.result.valid && active(i) && !sent(i)
            val address = metadata.io.deq.bits.base + i.U * stride
            req.bits.RequestAddr := address << 6
            req.bits.RequestData := io.result.bits(i).bits
            req.bits.RequestSourceID := metadata.io.deq.bits.serial + i.U
            req.bits.RequestType_isWrite := true.B
            req.bits.RequestConherent := true.B
            req.bits.RequestMask := Fill(MMUMaskWidth, true.B)
            fires(i) := req.fire
        }
    }
    val groupDone = (active & ~(sent | fires.asUInt)) === 0.U
    metadata.io.deq.ready := io.result.valid && groupDone
    io.result.ready := metadata.io.deq.valid && groupDone
    when (io.result.fire) { sent := 0.U }.otherwise { sent := sent | fires.asUInt }

    for ((ack, i) <- io.memory.Response.zipWithIndex) {
        ack.ready := (state === issue || state === drain) && (!legacy || i == 0).B
    }
    val issued = PopCount(fires)
    val acked = PopCount(io.memory.Response.map(_.fire))
    assert(acked <= outstanding +& issued, "TR store ACK without a corresponding memory request")
    outstanding := outstanding + issued - acked
    when (state === drain && !metadata.io.deq.valid && outstanding === 0.U) { state := finish }
    if (EnableDifftest) {
        val event = CuteDifftest(new DiffAmuFinishEvent, delay = 0, dontCare = true)
        event.index := 2.U
        event.valid := io.done.fire
        event.pc := command.pc.get
        event.coreid := command.coreid.get
    }
}

/** The legacy backend issues one complete line and accepts one merged ACK. */
class TrStorerLegacy(implicit p: Parameters) extends TrLineStorer(1, legacy = true)
