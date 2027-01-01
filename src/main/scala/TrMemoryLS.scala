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
private[cute] abstract class TrLineLoader(val unit: Int, val lanes: Int)(implicit p: Parameters) extends CuteModule {
    override def desiredName: String = "TrLineLoader"
    protected val bankBits = log2Ceil(TrMatrixRegNBanks)
    private val addrBits = log2Ceil(TrMatrixRegBankNEntries)
    private val rowBits = log2Ceil((Tensor_MN max (2 * Tensor_K)) + 1)
    private val beatBits = log2Ceil(((Tensor_MN * 4 max Tensor_K) / outsideDataWidthByte) + 1)
    protected val countBits = log2Ceil(Tensor_MN * Tensor_K / outsideDataWidthByte + (2 * Tensor_K max Tensor_MN) + 1)
    val io = IO(new Bundle {
        val ConfigInfo = Flipped(new TrLoadTaskConfigIO)
        val LocalMMUIO = Flipped(new LocalMMUIO)
        val MatrixRegId = Output(UInt(TrMatrixRegIdWidth.W))
        val writing = Output(Bool())
        val exchange = Option.when(lanes == 1)(Output(UInt(log2Ceil(outsideDataWidthByte / 4).W)))
        val lines = Vec(lanes, Decoupled(new TrLineWrite(Tensor_MN, Tensor_K, outsideDataWidthByte)))
        val perfProbe = Output(new TrLoadPerfProbe)
    })
    protected val cfg = io.ConfigInfo
    private val idle :: run :: finish :: Nil = Enum(3)
    private val state = RegInit(idle)
    cfg.MicroTaskReady := state === idle
    cfg.MicroTaskEndValid := state === finish
    protected val accept = cfg.MicroTaskValid && cfg.MicroTaskReady
    protected val zero = RegEnable(cfg.LoadTaskInfo.Is_ZeroLoad, accept)
    protected val transpose = RegEnable(cfg.Is_Transpose && !cfg.LoadTaskInfo.Is_ZeroLoad, accept)
    private val sew = RegEnable(cfg.Tensor.widths, accept)
    protected val stride = RegEnable(cfg.Tensor.stride, accept)
    private val coherent = RegEnable(cfg.Conherent, accept)
    protected val taskRows = Mux(cfg.LoadTaskInfo.Is_ZeroLoad, Tensor_MN.U, cfg.MatrixRegTensor_M)
    private val taskBeats = Mux(cfg.LoadTaskInfo.Is_ZeroLoad, (Tensor_K / outsideDataWidthByte).U, cfg.Tensor.K_Beat_Count)
    protected val rows = RegEnable(taskRows, accept)
    protected val beats = RegEnable(taskBeats, accept)
    private val tailBytes = RegEnable(cfg.Tensor.TailByteMask, accept)
    private val oddTail = RegEnable(cfg.Tensor.oddE4Tail, accept)
    private val hasTail = RegEnable(cfg.Tensor.HasTail && !cfg.LoadTaskInfo.Is_ZeroLoad, accept)
    private val tailMask = VecInit((0 until outsideDataWidthByte * 2).map { nibble =>
        val byte = nibble / 2
        val present = if (nibble % 2 == 0) byte.U < tailBytes
            else byte.U < tailBytes && (!oddTail || (byte + 1).U =/= tailBytes)
        !hasTail || present
    }).asUInt
    io.MatrixRegId := RegEnable(cfg.MatrixRegId, accept)
    io.writing := state === run
    // The first response (including zero fill) may commit in the first run cycle.
    // Form the product from registered dimensions in parallel with that response.
    private val first = RegNext(accept, false.B)
    private val remaining = Reg(UInt(countBits.W))
    private val left = Wire(UInt(countBits.W))
    left := Mux(first, rows * beats, remaining)
    private val acceptedLines = PopCount(io.lines.map(_.fire))
    when (accept) {
        state := Mux(taskRows === 0.U || taskBeats === 0.U, finish, run)
    }.elsewhen (state === run) {
        assert(acceptedLines <= left)
        remaining := left - acceptedLines
        when (acceptedLines === left) { state := finish }
    }
    when (cfg.MicroTaskEndValid && cfg.MicroTaskEndReady) { state := idle }

    io.perfProbe := 0.U.asTypeOf(io.perfProbe)
    // Each backend supplies its memory traversal and shares the line write path.
    protected class Lane(val i: Int) {
        val row = Reg(UInt(rowBits.W))
        val beat = Reg(UInt(beatBits.W))
        when (accept) { row := i.U; beat := 0.U }

        def issue(memoryRow: UInt): (DecoupledIO[MMURequestIO], Bool) = {
            val active = state === run && row < rows
            val offer = Wire(Decoupled(new MMURequestIO))
            offer.bits := 0.U.asTypeOf(offer.bits)
            offer.valid := active && !zero
            offer.bits.IsTranspose := transpose
            offer.bits.RequestMask := Fill(MMUMaskWidth, true.B)
            offer.bits.RequestConherent := coherent

            val line = io.lines(i)
            // A single lane owns the entire write port. Only parallel lanes
            // need queues to hold returns while another line wins a bank.
            val response = io.LocalMMUIO.Response(i)
            val buffered = if (lanes == 1) response else
                Queue(response, TrLoadResponseFifoDepth, pipe = true, flow = true)
            line.valid := state === run && Mux(zero, active, buffered.valid)
            buffered.ready := state === run && !zero && line.ready

            // The bridge routes by the low memory coordinates. A single lane
            // carries predecoded TR coordinates above them to shorten the return path.
            val location = Cat(beat, memoryRow(rowBits - 1, 0), 0.U(addrBits.W))
            val pos = line.bits.position
            val tail = Wire(Bool())
            if (lanes == 1) {
                val issued = Wire(chiselTypeOf(pos))
                issued.fromMemory(memoryRow, beat, transpose, sew, outsideDataWidthByte)
                val layout = new TrXorLayout(Tensor_MN, Tensor_K, Matrix_MN, ReduceWidthByte, outsideDataWidthByte)
                val issuedCode = new TrLineRoute(layout, issued).code
                val tag = Wire(new Bundle {
                    val exchange = chiselTypeOf(issuedCode)
                    val last = Bool()
                    val row = chiselTypeOf(pos.row)
                    val column = chiselTypeOf(pos.column)
                    val route = chiselTypeOf(location)
                })
                require(tag.getWidth <= 60)
                tag.exchange := issuedCode
                tag.last := beat === beats - 1.U
                tag.row := issued.row
                tag.column := issued.column
                tag.route := location
                offer.bits.RequestSourceID := tag.asUInt
                val ret = buffered.bits.ReseponseSourceID.asTypeOf(tag)
                pos.transpose := transpose
                pos.sew := sew
                pos.row := Mux(zero, issued.row, ret.row)
                pos.column := Mux(zero, issued.column, ret.column)
                // The low route field stays unchanged. Return the alignment
                // control with its line, including out-of-order responses.
                io.exchange.get := Mux(zero, issuedCode, ret.exchange)
                tail := ret.last
            } else {
                require(location.getWidth <= 60)
                offer.bits.RequestSourceID := location
                val id = buffered.bits.ReseponseSourceID >> addrBits
                val outer = Mux(zero, row, id(rowBits - 1, 0))
                val k = Mux(zero, beat, id(rowBits + beatBits - 1, rowBits))
                pos.fromMemory(outer, k, transpose, sew, outsideDataWidthByte)
                tail := k === beats - 1.U
            }
            line.bits.mask := Mux(tail, tailMask, Fill(outsideDataWidthByte * 2, true.B))
            line.bits.data := Mux(zero, 0.U, buffered.bits.ReseponseData)
            val advance = offer.fire || (zero && line.fire)
            (offer, advance)
        }
    }
    if (EnableDifftest) {
        DifftestModule.addCppMacro("CONFIG_DIFF_AMU_AB_WORDS_PER_BANK", TrMatrixRegEntryBitSize / 64)
        DifftestModule.addCppMacro("CONFIG_DIFF_AMU_AB_REG_SIZE_BYTES", TrMatrixRegSize)
        val probe = Module(new TrLineHash(Tensor_MN, Tensor_K, lanes, outsideDataWidthByte))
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

/** Single request port with an incrementing address and legacy prefetch tags. */
private[cute] class TrLoaderLegacy(unit: Int)(implicit p: Parameters) extends TrLineLoader(unit, 1) {
    private val prefetch = if (EnableMatrixPrefetch) Some(RegEnable(
        MatrixPrefetchTagCodec.encode(true.B, cfg.PrefetchStream.get, cfg.PrefetchTaskId.get), accept)) else None
    for (i <- 1 until io.LocalMMUIO.Request.length) {
        io.LocalMMUIO.Request(i).valid := false.B
        io.LocalMMUIO.Request(i).bits := 0.U.asTypeOf(new MMURequestIO)
        io.LocalMMUIO.Response(i).ready := false.B
    }
    private val lane = new Lane(0)
    import lane.{row, beat}
    private val (offer, advance) = lane.issue(row)
    io.LocalMMUIO.Request(0) <> offer
    prefetch.foreach(t => offer.bits.MatrixPrefetchTag.get := Mux(transpose, 0.U, t))
    private val batch = row >> bankBits
    private val lastBeat = beat +& 1.U === beats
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
}

/** Stream full memory lines from an aligned group of register reads. The
  * metadata queue advances with the SRAM request and retires only when all
  * active memory lanes accepted their line. No partial line is retained.
  */
private[cute] abstract class TrLineStorer(lanes: Int)(implicit p: Parameters) extends CuteModule {
    require(Set(1, 2, 4, 8)(lanes) && lanes <= TrMatrixRegNBanks)
    private val beatShift = log2Ceil(outsideDataWidthByte)
    val io = IO(new TrStoreIO(lanes))
    private val idle :: issue :: drain :: finish :: Nil = Enum(4)
    private val state = RegInit(idle)
    private val command = Reg(new TrStoreCommand)
    private val countBits = log2Ceil(Tensor_MN * Tensor_K / outsideDataWidthByte + 1)
    private val rowBits = log2Ceil((Tensor_MN max (Tensor_K * 2)) + 1)
    private val byteBits = log2Ceil(((Tensor_MN * 4) max Tensor_K) + 1)
    private val row = Reg(UInt(rowBits.W))
    private val offset = Reg(UInt(byteBits.W))
    private val groupBase = Reg(UInt((MMUAddrWidth - beatShift).W))
    private val stride = command.stride >> beatShift
    private val serial = Reg(UInt(countBits.W))
    private val outstanding = RegInit(0.U(countBits.W))
    private val memoryRows = Mux(command.transpose, command.columns, command.rows)
    private val rowBytes = TrElementWidth.rowBytes(Mux(command.transpose, command.rows, command.columns), command.widths)

    private val lastBeat = offset +& outsideDataWidthByte.U >= rowBytes
    private val tail = rowBytes(beatShift - 1, 0)

    class Group extends Bundle {
        val last = Bool()
        val base = UInt((MMUAddrWidth - beatShift).W)
        val serial = UInt(countBits.W)
    }
    // Two slots cover one queued beat and one synchronous return. When full,
    // consume the first beat before reissuing, keeping LLC ready off the SRAM.
    private val metadata = Module(new Queue(new Group, 2, pipe = false))
    io.read.valid := state === issue && metadata.io.enq.ready
    metadata.io.enq.valid := state === issue && io.read.ready
    metadata.io.enq.bits.last := lastBeat
    metadata.io.enq.bits.base := groupBase + (offset >> beatShift)
    metadata.io.enq.bits.serial := serial
    for ((port, i) <- io.read.bits.zipWithIndex) {
        val outer = row +& i.U
        port.valid := outer < memoryRows
        port.bits.fromMemory(outer, offset >> beatShift, command.transpose, command.widths, outsideDataWidthByte)
    }
    when (io.read.fire) {
        serial := serial + PopCount(io.read.bits.map(_.valid))
        when (lastBeat) {
            offset := 0.U
            row := row + lanes.U
            groupBase := groupBase + (stride << log2Ceil(lanes))
            when (row +& lanes.U >= memoryRows) { state := drain }
        }.otherwise {
            offset := offset + outsideDataWidthByte.U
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
            assert(newCommand.base(beatShift - 1, 0) === 0.U, "TR store requires a beat-aligned base")
            when (newCommand.widths === Bundles.MSew.e4) {
                assert(!Mux(newCommand.transpose, newCommand.rows(0), newCommand.columns(0)), "TR store does not support a partial e4 byte")
            }
            when (rows > 1.U) {
                assert(newCommand.stride(beatShift - 1, 0) === 0.U,
                    "TR store requires a beat-aligned stride")
                // TODO(tr-store-overlap): support overlapping rows only with reviewed write ordering.
                assert(newCommand.stride >= bytes,
                    "TR store does not support overlapping destination rows")
            }
        }
        command := newCommand
        row := 0.U
        offset := 0.U
        groupBase := newCommand.base >> beatShift
        serial := 0.U
        state := Mux(nonempty, issue, finish)
    }

    protected val active = VecInit(io.result.bits.map(_.valid)).asUInt
    for (req <- io.memory.Request) {
        req.valid := false.B
        req.bits := 0.U.asTypeOf(req.bits)
    }

    // All lanes in a group share the same column. Only pad the final beat.
    private val partial = metadata.io.deq.bits.last && tail.orR
    private val keep = VecInit((0 until outsideDataWidthByte).map(i => !partial || i.U < tail)).asUInt
    private val dataMask = FillInterleaved(8, keep)

    protected def sendLine(i: Int, pending: Bool): Bool = {
        val req = io.memory.Request(i)
        req.valid := metadata.io.deq.valid && io.result.valid && pending
        req.bits.RequestAddr := (metadata.io.deq.bits.base + i.U * stride) << beatShift
        req.bits.RequestData := io.result.bits(i).bits & dataMask
        req.bits.RequestSourceID := metadata.io.deq.bits.serial + i.U
        req.bits.RequestType_isWrite := true.B
        req.bits.RequestConherent := true.B
        req.bits.RequestMask := Fill(MMUMaskWidth, true.B)
        req.fire
    }

    protected def retireGroup(done: Bool): Unit = {
        metadata.io.deq.ready := io.result.valid && done
        io.result.ready := metadata.io.deq.valid && done
    }

    protected val acceptAck = state === issue || state === drain
    val issued = PopCount(io.memory.Request.take(lanes).map(_.fire))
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
class TrStorerLegacy(implicit p: Parameters) extends TrLineStorer(1) {
    private val sent = RegInit(false.B)
    private val fire = sendLine(0, active(0) && !sent)
    retireGroup(!active(0) || sent || fire)
    when (io.result.fire) { sent := false.B }.otherwise { sent := sent || fire }
    for ((ack, i) <- io.memory.Response.zipWithIndex) {
        ack.ready := (i == 0).B && acceptAck
    }
}
