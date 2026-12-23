package cute

import chisel3._
import chisel3.util._
import difftest._
import org.chipsalliance.cde.config.Parameters

private[cute] class ScaleCommand(implicit p: Parameters) extends CuteBundle {
    val regId = UInt(TrMatrixRegIdWidth.W)
    val base = UInt(MMUAddrWidth.W)
    val stride = UInt(MMUAddrWidth.W)
    val rows = Bundles.Mtilex()
    val groups = Bundles.Mtilex()
    val transpose = Bool()
    val zero = Bool()
    val pc = Option.when(EnableDifftest)(UInt(64.W))
    val coreid = Option.when(EnableDifftest)(UInt(8.W))
}

private[cute] class ScaleTransferPort(implicit p: Parameters) extends CuteBundle {
    val command = Decoupled(new ScaleCommand)
    val done = Flipped(Decoupled(Bool()))
}

/** RequestSourceID preserves the fragment coordinates across out-of-order responses. */
private[cute] class ScaleLoadTag(coordinateBits: Int, offsetBits: Int) extends Bundle {
    val limit = UInt((offsetBits + 1).W)
    val lineBase = UInt(offsetBits.W)
    val outer = UInt(coordinateBits.W)
    val inner = UInt(coordinateBits.W)
    val offset = UInt(offsetBits.W)
    val count = UInt((offsetBits + 1).W)
}

private[cute] class ScaleFragment(rows: Int, groups: Int, beat: Int) extends Bundle {
    val row = UInt(log2Ceil(rows).W)
    val group = UInt(log2Ceil(groups).max(1).W)
    val vertical = Bool()
    val packed = Bool()
    val limit = UInt(log2Ceil(beat + 1).W)
    val count = UInt(log2Ceil(beat + 1).W)
    val data = UInt((8 * beat).W)
}

private[cute] class ScaleStorePosition(implicit p: Parameters) extends CuteBundle {
    val row = UInt(log2Ceil(Tensor_MN).W)
    val group = UInt(log2Ceil(cuteMatrixExtension.scaleRowBytes(Tensor_K)).max(1).W)
    val vertical = Bool()
}

/** Walk the intersection of memory beats and register fragments. Aligned,
  * contiguous full-width rows share one SRAM access and one memory request.
  * Shorter rows share a memory request while retaining their row coordinates.
  */
private[cute] class ScaleWalk(start: Bool, input: ScaleCommand)(implicit val p: Parameters) extends CUTEImplParameters {
    val beat = outsideDataWidthByte
    val groups = cuteMatrixExtension.scaleRowBytes(Tensor_K)
    val coordinateBits = log2Ceil((groups max Tensor_MN) + 1)
    val offsetBits = log2Ceil(beat)
    val command = RegEnable(input, start)
    val outer = Reg(UInt(coordinateBits.W))
    val inner = Reg(UInt(coordinateBits.W))
    val lineBase = Reg(UInt(MMUAddrWidth.W))
    val outerCount = Mux(command.transpose, command.groups, command.rows)
    val innerCount = Mux(command.transpose, command.rows, command.groups)
    val compact = !command.zero && !command.transpose && command.stride === command.groups &&
        command.base(offsetBits - 1, 0) === 0.U
    val packed = compact && command.groups === groups.U && (groups < beat).B
    val address = lineBase + inner
    val offset = Mux(command.zero, 0.U, address(offsetBits - 1, 0))
    def min(a: UInt, b: UInt): UInt = Mux(a < b, a, b)
    // Resolve the three boundaries in parallel. A memory beat and an SRAM
    // fragment can end at different positions for an unaligned row.
    def fragment(col: UInt, off: UInt): (UInt, Bool) = {
        val rowLeft = innerCount - col
        val lineLeft = beat.U - off
        val bankLeft = beat.U - col.pad(offsetBits)(offsetBits - 1, 0)
        val endsRow = rowLeft <= lineLeft && rowLeft <= bankLeft
        val size = Mux1H(Seq(
            endsRow -> rowLeft,
            (lineLeft < rowLeft && lineLeft <= bankLeft) -> lineLeft,
            (bankLeft < rowLeft && bankLeft < lineLeft) -> bankLeft))
        (size, endsRow)
    }
    val step = Mux(packed, (beat / groups max 1).U, 1.U)
    private val (size, endsRow) = fragment(inner, offset)
    private val packedSize = min(beat.U, (outerCount - outer) << log2Ceil(groups))
    val count = Mux(packed, packedSize, size)(offsetBits, 0)
    val endRow = packed || endsRow
    val last = endRow && outer +& step >= outerCount
    val advance = Wire(Bool())
    when (start) {
        outer := 0.U
        inner := 0.U
        lineBase := input.base
    }.elsewhen (advance) {
        when (endRow) {
            inner := 0.U
            outer := outer + step
            lineBase := lineBase + Mux(packed, beat.U, command.stride)
        }.otherwise { inner := inner + count }
    }
}

private[cute] class ScaleLoaderLegacy(unit: Int)(implicit p: Parameters) extends CuteModule {
    private val layout = new ScaleXorLayout
    val io = IO(new Bundle {
        val control = Flipped(new ScaleTransferPort)
        val memory = Flipped(new LocalMMUIO)
        val regId = Output(UInt(TrMatrixRegIdWidth.W))
        val writing = Output(Bool())
        val write = Valid(Vec(layout.banks, new ScaleBankWrite(layout.depth, layout.wordBytes)))
    })
    private val walk = new ScaleWalk(io.control.command.fire, io.control.command.bits)
    import walk.{address, advance, beat, command, compact, coordinateBits, count, groups,
        inner, innerCount, last, offset, offsetBits, outer, outerCount, packed}
    val idle :: run :: drain :: finish :: Nil = Enum(4)
    val state = RegInit(idle)
    private val first = RegNext(io.control.command.fire, false.B)
    private val remaining = Reg(UInt(log2Ceil(Tensor_MN * groups + 1).W))
    private val left = Wire(chiselTypeOf(remaining))
    left := Mux(first, command.rows * command.groups, remaining)
    io.control.command.ready := state === idle
    io.control.done.valid := state === finish
    io.control.done.bits := true.B
    io.regId := command.regId
    io.writing := state === run || state === drain
    private val tag = Wire(new ScaleLoadTag(coordinateBits, offsetBits))
    tag.lineBase := walk.lineBase(offsetBits - 1, 0)
    tag.outer := outer
    tag.inner := inner
    tag.offset := offset
    tag.count := count
    // Carry the exclusive end of the fragment with the request. The row
    // boundary and the line boundary are independent of the response grant.
    private def limit(col: UInt, size: UInt): UInt = layout.low(col, beat) +& size
    tag.limit := limit(inner, count)
    require(tag.getWidth <= 60)
    for (port <- io.memory.Request) {
        port.valid := false.B
        port.bits := 0.U.asTypeOf(port.bits)
    }
    io.memory.Response.tail.foreach(_.ready := false.B)
    val req = io.memory.Request.head
    val continuation = compact && offset =/= 0.U
    req.valid := state === run && !command.zero && !continuation
    req.bits.RequestAddr := (address >> offsetBits) << offsetBits
    req.bits.RequestSourceID := tag.asUInt
    req.bits.RequestConherent := true.B
    req.bits.RequestMask := Fill(beat, true.B)
    advance := state === run && (command.zero || continuation || req.fire)

    // A returned line may cover several short rows. Save its remaining bytes
    // locally, so re-arbitration between L2 banks cannot change the fragment.
    val resp = io.memory.Response.head
    val held = RegInit(false.B)
    val saved = Reg(UInt((8 * beat).W))
    resp.ready := (state === run || state === drain) && !held && !command.zero
    private val nextTag = Reg(chiselTypeOf(tag))
    private val ret = Mux(held, nextTag, resp.bits.ReseponseSourceID.asTypeOf(tag))
    val fragment = Wire(new ScaleFragment(Tensor_MN, groups, beat))
    io.write.valid := Mux(command.zero, state === run, held || resp.fire)
    fragment.row := Mux(command.zero, outer, Mux(command.transpose, ret.inner, ret.outer))
    fragment.group := Mux(command.zero, inner, Mux(command.transpose, ret.outer, ret.inner))
    fragment.vertical := command.transpose
    fragment.packed := packed
    // Zero fill starts at a beat boundary and has no memory-line split.
    // Resolve its end directly, without the address/fragment-length chain.
    private val zeroEnd = Mux((inner >> offsetBits) === (innerCount >> offsetBits),
        layout.low(innerCount, beat), beat.U)
    fragment.count := Mux(command.zero, zeroEnd, ret.count)
    fragment.limit := Mux(command.zero, zeroEnd, ret.limit)
    fragment.data := Mux(command.zero, 0.U, Mux(held, saved, resp.bits.ReseponseData))
    io.write.bits := layout.scatter(fragment, ret.lineBase)
    when (advance && last) { state := drain }
    when (io.control.command.fire) {
        val c = io.control.command.bits
        state := Mux(c.rows === 0.U || c.groups === 0.U, finish, run)
    }
    when (held || resp.fire) {
        val nextOffset = ret.offset +& ret.count
        // A compact row no wider than one beat can only leave bytes in
        // this line when it has finished. Wider rows can also hit a bank edge.
        val rowDone = if (groups <= beat) true.B else ret.inner +& ret.count === innerCount
        val nextRow = ret.outer + rowDone
        val nextCol = Mux(rowDone, 0.U, ret.inner + ret.count)(coordinateBits - 1, 0)
        val nextCount = if (groups <= beat) walk.min(innerCount, beat.U - nextOffset)
            else walk.fragment(nextCol, nextOffset)._1
        val more = compact && !packed && nextOffset < beat.U && nextRow < outerCount
        held := more
        when (more) {
            when (!held) { saved := resp.bits.ReseponseData }
            nextTag.lineBase := Mux(rowDone, nextOffset(offsetBits - 1, 0), ret.lineBase)
            nextTag.outer := nextRow
            nextTag.inner := nextCol
            nextTag.offset := nextOffset(offsetBits - 1, 0)
            nextTag.count := nextCount(offsetBits, 0)
            nextTag.limit := limit(nextCol, nextCount)
        }
    }
    when (first || io.write.valid) {
        val committed = Mux(io.write.valid, fragment.count, 0.U)
        assert(!io.write.valid || (committed =/= 0.U && left >= committed))
        remaining := left - committed
        when (io.write.valid && left === committed) { state := finish }
    }
    when (io.control.done.fire) { state := idle }
    if (EnableDifftest) {
        val hash = Module(new TrLineHash(Tensor_MN, groups, 1, beat))
        val line = hash.io.writes.head
        line.valid := io.write.valid
        line.bits.position.row := fragment.row
        line.bits.position.column := fragment.group << 1
        line.bits.position.transpose := command.transpose
        line.bits.position.sew := Bundles.MSew.e8
        line.bits.data := fragment.data >> (ret.offset << 3)
        line.bits.mask := VecInit((0 until 2 * beat).map(i => (i / 2).U < fragment.count)).asUInt
        hash.io.memoryRows := outerCount
        hash.io.finish := io.control.done.fire
        val event = CuteDifftest(new DiffAmuHashEvent, delay = 0, dontCare = true)
        event.pc := ShiftRegister(command.pc.get, 2)
        event.coreid := ShiftRegister(command.coreid.get, 2)
        event.index := (unit + 3).U
        event.valid := hash.io.valid && !ShiftRegister(command.zero, 2)
        event.hashLo := hash.io.checksum
        event.byteCount := hash.io.count
    }
}

/** SS0L uses complete puts. The caller owns the padding of each strided row
  * or of the final beat of a compact image. Transposed rows use whole beats.
  */
private[cute] class ScaleStorerLegacy(implicit p: Parameters) extends CuteModule {
    private val layout = new ScaleXorLayout
    val io = IO(new Bundle {
        val control = Flipped(new ScaleTransferPort)
        val memory = Flipped(new LocalMMUIO)
        val regId = Output(UInt(TrMatrixRegIdWidth.W))
        val read = Valid(new ScaleStorePosition)
        val data = Input(UInt((layout.bandwidth * 8).W))
    })
    private val input = io.control.command
    private val walk = new ScaleWalk(input.fire, input.bits)
    import walk.{address, advance, beat, command, compact, count, groups, inner, last, offset, offsetBits, outer, packed}
    private val idle :: run :: drain :: finish :: Nil = Enum(4)
    private val state = RegInit(idle)
    private val serialBits = log2Ceil(Tensor_MN * groups + 1)
    private val serial = Reg(UInt(serialBits.W))
    private val outstanding = RegInit(0.U(serialBits.W))
    input.ready := state === idle
    io.control.done.valid := state === finish
    io.control.done.bits := true.B
    io.regId := command.regId
    when (input.fire) {
        val c = input.bits
        val nonempty = c.rows =/= 0.U && c.groups =/= 0.U
        assert(c.rows <= Tensor_MN.U && c.groups <= groups.U && !c.zero)
        when (nonempty) {
            assert(c.base(offsetBits - 1, 0) === 0.U, "SS0 requires an aligned base")
            val bytes = Mux(c.transpose, c.rows, c.groups)
            val rows = Mux(c.transpose, c.groups, c.rows)
            when (c.transpose) {
                assert(bytes % beat.U === 0.U && c.stride % beat.U === 0.U, "Transposed SS0 requires complete beats and aligned stride")
            }
            when (rows > 1.U) {
                val aligned = c.stride % beat.U === 0.U && c.stride >= bytes
                assert(aligned || (!c.transpose && c.stride === bytes), "Unsupported SS0 stride")
            }
        }
        state := Mux(nonempty, run, finish)
        serial := 0.U
    }

    for (port <- io.memory.Request) {
        port.valid := false.B
        port.bits := 0.U.asTypeOf(port.bits)
    }
    io.memory.Response.tail.foreach(_.ready := false.B)
    private val req = io.memory.Request.head
    private val ack = io.memory.Response.head
    private val pending = RegInit(false.B)
    private val line = Reg(UInt(outsideDataWidth.W))
    private val lineAddress = Reg(UInt(MMUAddrWidth.W))
    req.valid := pending
    req.bits.RequestAddr := lineAddress
    req.bits.RequestData := line
    req.bits.RequestSourceID := serial
    req.bits.RequestType_isWrite := true.B
    req.bits.RequestConherent := true.B
    req.bits.RequestMask := Fill(beat, true.B)
    ack.ready := state === run || state === drain
    when (req.fire) {
        pending := false.B
        serial := serial + 1.U
    }
    assert(!ack.fire || outstanding.orR || req.fire)
    outstanding := outstanding + req.fire - ack.fire

    // Reserve a slot for the synchronous read. If the outgoing line stalls,
    // capture the one in-flight response and hold its fragment coordinates.
    private val ready = !pending || req.ready
    private val buffered = RegInit(false.B)
    advance := state === run && ready
    io.read.valid := advance
    io.read.bits.row := Mux(command.transpose, inner, outer)
    io.read.bits.group := Mux(command.transpose, outer, (inner >> offsetBits) << offsetBits)
    io.read.bits.vertical := command.transpose
    private val returning = RegNext(advance, false.B)
    private val aligned = layout.gather(io.read, io.data, packed, inner - offset)
    private val saved = RegEnable(aligned, returning && !ready)
    private val dest = RegEnable(address, advance)
    private val start = RegEnable(offset, advance)
    private val end = RegEnable(offset +& count, advance)
    private val flush = RegEnable(!compact || last || offset +& count === beat.U, advance)
    when (advance && last) { state := drain }
    when (returning && !ready) { buffered := true.B }
    when ((returning || buffered) && ready) {
        buffered := false.B
        // Retain earlier fragments and clear unused bytes on a new line.
        val previous = line.asTypeOf(Vec(beat, UInt(8.W)))
        val fresh = aligned.asTypeOf(Vec(beat, UInt(8.W)))
        val replay = saved.asTypeOf(Vec(beat, UInt(8.W)))
        line := VecInit((0 until beat).map { i =>
            val take = i.U >= start && i.U < end
            Mux1H(Seq((i.U < start) -> previous(i), (take && buffered) -> replay(i),
                (take && !buffered) -> fresh(i)))
        }).asUInt
        lineAddress := (dest >> offsetBits) << offsetBits
        pending := flush
    }
    when (state === drain && !returning && !buffered && !pending && !outstanding.orR) { state := finish }
    when (io.control.done.fire) { state := idle }
    if (EnableDifftest) {
        val event = CuteDifftest(new DiffAmuFinishEvent, delay = 0, dontCare = true)
        event.index := 3.U
        event.valid := io.control.done.fire
        event.pc := command.pc.get
        event.coreid := command.coreid.get
    }
}
