package cute

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import utility.sram.SRAMTemplate

/** A physical word stores eight rows of eight nibbles each. Reversing the
  * low word-row bits places row and column variation at opposite ends of
  * the bank index for every supported aligned access rectangle.
  */
private[cute] final class TrXorLayout(rows: Int, rowBytes: Int, mteRows: Int, reduceBytes: Int, val beatBytes: Int = 64) {
    require(rows > 0 && rows % 128 == 0 && rowBytes > 0 && rowBytes % 64 == 0)
    require(mteRows >= 4 && isPow2(mteRows) && rows % mteRows == 0)
    require(reduceBytes == 32 || reduceBytes == 64)

    require(Set(32, 64)(beatBytes) && reduceBytes <= beatBytes)
    val chunksPerBeat = beatBytes / 4
    private val columnBits = log2Ceil(beatBytes * 2)
    val banks: Int = chunksPerBeat max (mteRows * reduceBytes / 32)
    val depth: Int = rows * rowBytes / (32 * banks)
    private val bankBits = log2Ceil(banks)

    def bank(row: UInt, nibbleColumn: UInt): UInt =
        Reverse((row >> 3).pad(bankBits)(bankBits - 1, 0)) ^ nibbleColumn.pad(columnBits)(columnBits - 1, 3)

    def address(row: UInt, nibbleColumn: UInt): UInt =
        (row >> (3 + log2Ceil(banks / chunksPerBeat))) * (rowBytes / beatBytes).U +& (nibbleColumn >> columnBits)

    def offset(row: UInt, nibbleColumn: UInt): UInt =
        Cat(row.pad(3)(2, 0), nibbleColumn.pad(3)(2, 0))
}

/** The MLS supplies at most one addressed word per physical bank per cycle.
  * A store reserves output capacity before issuing a synchronous read.
  */
private[cute] class TrPhysicalWord(depth: Int) extends Bundle {
    val address = UInt(log2Ceil(depth).W)
    val data = UInt(256.W)
    val mask = UInt(64.W)
}

/** Coordinates of the first register element of an aligned memory line.
  * The loader clips the nibble mask for a partial last line.
  */
private[cute] class TrLinePosition(rows: Int, rowBytes: Int) extends Bundle {
    val row = UInt(log2Ceil(rows).W)
    val column = UInt(log2Ceil(2 * rowBytes).W)
    val transpose = Bool()
    val sew = Bundles.MtypeMSew()

    // Convert a memory beat to its first logical TR nibble.
    def fromMemory(memoryRow: UInt, beat: UInt, transposed: Bool, width: UInt, beatBytes: Int): Unit = {
        transpose := transposed
        sew := width
        row := Mux(transposed, TrElementWidth.select(width)(e => beat << log2Ceil(beatBytes * 8 / e)), memoryRow)
        column := Mux(transposed, TrElementWidth.select(width)(e => memoryRow << log2Ceil(e / 4)), beat << log2Ceil(beatBytes * 2))
    }
}

/** Each line uses at most 16 physical words. Horizontal lines vary the
  * low bank bits in natural order, vertical lines the high bits in reverse
  * order. The same permutation is used for both scatter and gather.
  */
private[cute] object TrXorExchange {
    // Each stage exchanges pairs. All outputs share the same select bit.
    def apply(in: Seq[UInt], code: UInt): Seq[UInt] =
        (0 until log2Ceil(in.length)).foldLeft(in) { (stage, bit) =>
            stage.indices.map(i => Mux(code(bit), stage(i ^ (1 << bit)), stage(i)))
        }
}

private[cute] class TrLineRoute(layout: TrXorLayout, position: TrLinePosition) {
    private val bits = log2Ceil(layout.banks)
    private val origin = layout.bank(position.row, position.column)
    private val transpose = position.transpose
    private def oriented(h: UInt)(v: => UInt): UInt = Mux(transpose, v, h)
    private def reversed(i: Int): Int = Integer.reverse(i) >>> (32 - bits)

    // Exchange four-byte chunks. A vertical e-bit fragment occupies e/4
    // consecutive chunks, so the exchange changes only the chunk-group index.
    private val chunksPerBeat = layout.chunksPerBeat
    private val chunkBits = log2Ceil(chunksPerBeat)
    private val code = oriented(origin(chunkBits - 1, 0)) {
        TrElementWidth.select(position.sew)(e => (Reverse(origin) << log2Ceil(e / 4))(chunkBits - 1, 0))
    }

    def address(bank: Int): ValidIO[UInt] = {
        val index = origin ^ bank.U(bits.W)
        val vertical = Reverse(index)
        val request = Wire(Valid(UInt(log2Ceil(layout.depth).W)))
        request.valid := Mux(transpose,
            TrElementWidth.select(position.sew)(e => vertical < (layout.beatBytes / e).U),
            index < chunksPerBeat.U)
        val row = Mux(transpose, position.row +& (vertical << 3), position.row)
        request.bits := layout.address(row, position.column)
        request
    }

    // Expand only at the destination. A single writer may leave unmasked
    // data unspecified; parallel writers must zero unowned positions before OR.
    def scatter(line: UInt, unitBits: Int, gate: Boolean = true, responseLane: Option[Int] = None): Vec[UInt] = {
        val chunks = TrXorExchange(line.asTypeOf(Vec(chunksPerBeat, UInt((8 * unitBits).W))).toSeq, code)
        def place(hit: Bool, value: UInt): UInt = if (gate) Mux(hit, value, 0.U) else value
        VecInit((0 until layout.banks).map { bank =>
            val horizontal = Cat((0 until 8).reverse.map(r =>
                place(responseLane.fold(position.row(2, 0) === r.U)(i => (i == r).B), chunks(bank % chunksPerBeat))))
            oriented(horizontal) {
                TrElementWidth.select(position.sew) { e =>
                    val n = e / 4
                    val first = (reversed(bank) % (chunksPerBeat / n)) * n
                    val elems = Cat(chunks.slice(first, first + n).reverse).asTypeOf(Vec(8, UInt((n * unitBits).W)))
                    Cat((0 until 8).reverse.flatMap(r => (0 until 8 by n).reverse.map(off =>
                        place(responseLane.fold((position.column(2, 0) & (8 - n).U) === off.U)(
                            i => ((i * n) % 8 == off).B), elems(r)))))
                }
            }
        })
    }

    def gather(bankWords: Vec[UInt]): UInt = {
        // Extract the active subword locally, before exchanging any data.
        def compact(n: Int, vertical: Boolean): Seq[UInt] = {
            val groups = chunksPerBeat / n
            val mask = if (vertical) reversed(groups - 1) else chunksPerBeat - 1
            // reversed(groups-1) maps a run of low bits to a run of high bits.
            val fragments = (0 until groups).map { i =>
                val slot = if (vertical) reversed(i) else i
                val choices = (0 until layout.banks).filter(b => (b & mask) == slot).map { bank =>
                    val word = bankWords(bank).asTypeOf(Vec(8, UInt(32.W)))
                    val piece = if (!vertical) word(position.row(2, 0))
                    else Cat((0 until 8).reverse.map { row =>
                        if (n == 8) word(row)
                        else word(row).asTypeOf(Vec(8 / n, UInt((4 * n).W)))(position.column(2, log2Ceil(n)))
                    })
                    ((origin & ((layout.banks - 1) ^ mask).U) === (bank & ~mask).U) -> piece
                }
                if (choices.length == 1) choices.head._2 else Mux1H(choices)
            }
            fragments.flatMap(v => v.asTypeOf(Vec(n, UInt(32.W))).toSeq)
        }
        val horizontal = compact(1, false)
        val vertical = TrElementWidth.formats.map { case (fmt, e) => (position.sew === fmt, compact(e / 4, true)) }
        val chunks = horizontal.indices.map(i => oriented(horizontal(i))(Mux1H(vertical.map {
            case (hit, pieces) => hit -> pieces(i)
        })))
        Cat(TrXorExchange(chunks, code).reverse)
    }
}

private[cute] class TrLineWrite(rows: Int, rowBytes: Int, beatBytes: Int = 64) extends Bundle {
    val position = new TrLinePosition(rows, rowBytes)
    val data = UInt((beatBytes * 8).W)
    val mask = UInt((beatBytes * 2).W)
}

/** Commit compatible FIFO heads together. The round-robin head always gets
  * its requested words; additional heads can share those words at disjoint
  * logical positions or access other banks.
  */
private[cute] class TrLineWriteRouter(rows: Int, rowBytes: Int, m: Int, d: Int, lanes: Int,
    bankedInputs: Boolean = false, beatBytes: Int = 64, registerWrites: Boolean = false,
    singleTask: Boolean = false) extends Module {
    require(Set(1, 2, 4, 8)(lanes))
    private val layout = new TrXorLayout(rows, rowBytes, m, d, beatBytes)
    val io = IO(new Bundle {
        val heads = Flipped(Vec(lanes, Decoupled(new TrLineWrite(rows, rowBytes, beatBytes))))
        val enable = Input(Bool())
        val writes = Output(Vec(layout.banks, Valid(new TrPhysicalWord(layout.depth))))
    })

    private val routes = io.heads.map(h => new TrLineRoute(layout, h.bits.position))
    private val addresses = routes.map(route => (0 until layout.banks).map(route.address))
    // A numeric eight-queue bridge returns each memory row on row modulo eight.
    require(!bankedInputs || lanes == 8)
    if (bankedInputs) {
        for ((head, i) <- io.heads.zipWithIndex) {
            val pos = head.bits.position
            val columnLane = TrElementWidth.select(pos.sew)(e => (pos.column >> log2Ceil(e / 4))(2, 0))
            when (head.valid) {
                assert(Mux(pos.transpose, columnLane, pos.row(2, 0)) === i.U,
                    "TR load response must arrive on its memory row's queue")
            }
        }
    }
    private def scatterHeads(unitBits: Int, gate: Boolean)(line: TrLineWrite => UInt): Seq[Vec[UInt]] =
        routes.zipWithIndex.map { case (route, i) =>
            route.scatter(line(io.heads(i).bits), unitBits, gate, Option.when(bankedInputs)(i))
        }
    private val data = scatterHeads(4, gate = lanes > 1)(_.data)
    private val masks = scatterHeads(1, gate = true)(_.mask)

    // With one beat per TR row, horizontal lines touch every bank at row[6:3].
    // A vertical line of n nibbles/element touches exactly the banks whose low
    // log2(n) bits match the XOR origin. Within that set its word address is
    // Reverse(bank ^ column[6:3]), since the first row is beat-aligned.
    private def alignedGrants(first: UInt): Seq[Bool] = {
        val positions = io.heads.map(_.bits.position)
        val valid = VecInit(io.heads.map(_.valid)).asUInt
        val groups = positions.zipWithIndex.map { case (pos, i) =>
            val mask = TrElementWidth.select(pos.sew)(e => (e / 4 - 1).U(3.W))
            when (io.heads(i).valid) {
                assert(Mux(pos.transpose, (Reverse(pos.row(6, 3)) & ~mask.pad(4)) === 0.U,
                    pos.column === 0.U))
                assert(TrElementWidth.formats.map { case (fmt, _) => pos.sew === fmt }.reduce(_ || _))
            }
            Mux(pos.transpose, layout.bank(pos.row, pos.column)(2, 0) & mask, 0.U)
        }
        val words = positions.map(pos => Mux(pos.transpose, pos.column(6, 3), pos.row(6, 3)))
        val peers = groups.map(group => VecInit(groups.map(_ === group)).asUInt)

        // The RR winner leads its set. Each disjoint set independently takes
        // its lowest valid lane, matching the original greedy traversal.
        val leaders = VecInit(io.heads.indices.map { i =>
            val earlier = valid & ((1 << i) - 1).U(lanes.W)
            valid(i) && (first(i) || !(peers(i) & (first | earlier)).orR)
        }).asUInt
        io.heads.indices.map { i =>
            val sameWord = VecInit(words.map(_ === words(i))).asUInt
            valid(i) && (peers(i) & leaders & sameWord).orR
        }
    }

    private def greedyGrants(first: UInt): Seq[Bool] = {
        val conflicts = (for {
            i <- 0 until lanes
            j <- 0 until i
        } yield {
            val a = io.heads(i).bits.position
            val b = io.heads(j).bits.position
            // Distinct aligned lines of the same orientation and format have
            // disjoint logical nibbles, even when they use the same SRAM word.
            val differentFormat = a.transpose =/= b.transpose || (a.transpose && a.sew =/= b.sew)
            val sameLine = a.row === b.row && a.column === b.column
            val differentWords = addresses(i).zip(addresses(j)).map { case (u, v) =>
                u.valid && v.valid && u.bits =/= v.bits
            }.reduce(_ || _)
            (i, j) -> (differentFormat || sameLine || differentWords)
        }).toMap

        (0 until lanes).foldLeft(Vector.empty[Bool]) { (chosen, i) =>
            val clash = VecInit((0 until lanes).map { j =>
                if (i == j) false.B else conflicts((i max j, i min j))
            }).asUInt
            val earlier = chosen.zipWithIndex.map { case (grant, j) => grant && clash(j) }
            chosen :+ (io.heads(i).valid && !(clash & first).orR && !earlier.foldLeft(false.B)(_ || _))
        }
    }

    private val selected = if (lanes == 1) Seq(io.heads.head.valid) else {
        val rr = Module(new RRArbiter(Bool(), lanes))
        for ((in, head) <- rr.io.in.zip(io.heads)) {
            in.valid := head.valid
            in.bits := false.B
        }
        rr.io.out.ready := io.enable
        val first = UIntToOH(rr.io.chosen, lanes)
        if (singleTask && bankedInputs && rows == 128 && rowBytes == 64 && beatBytes == 64 && layout.banks == 16) {
            val grants = alignedGrants(first)
            assert(VecInit(grants).asUInt === VecInit(greedyGrants(first)).asUInt,
                "TR grouped grants must match per-bank conflict arbitration")
            grants
        } else greedyGrants(first)
    }

    for ((head, grant) <- io.heads.zip(selected)) head.ready := io.enable && grant
    for ((port, bank) <- io.writes.zipWithIndex) {
        val hits = io.heads.indices.map(i => io.heads(i).fire && addresses(i)(bank).valid)
        val write = Wire(chiselTypeOf(port))
        write.valid := hits.reduce(_ || _)
        def merge(values: Seq[UInt]): UInt =
            if (lanes == 1) values.head
            else hits.zip(values).map { case (hit, value) => Mux(hit, value, 0.U) }.reduce(_ | _)
        write.bits.address := merge(addresses.map(_(bank).bits))
        // Routes scatter zero outside their line. The merged nibble mask
        // preserves untouched SRAM contents, including an odd e4 tail.
        write.bits.data := merge(data.map(_(bank)))
        write.bits.mask := merge(masks.map(_(bank)))
        port.valid := (if (registerWrites) RegNext(write.valid, false.B) else write.valid)
        port.bits := (if (registerWrites) RegEnable(write.bits, write.valid) else write.bits)
    }
}

/** The storer issues one aligned group in memory order. Lanes can read the
  * same physical word; each SRAM receives only one address per cycle.
  * Two complete-line slots cover synchronous SRAM latency and backpressure.
  */
private[cute] class TrLineReadRouter(rows: Int, rowBytes: Int, m: Int, d: Int, lanes: Int, beatBytes: Int = 64) extends Module {
    require(Set(1, 2, 4, 8)(lanes))
    private val layout = new TrXorLayout(rows, rowBytes, m, d, beatBytes)
    val io = IO(new Bundle {
        val request = Flipped(Decoupled(Vec(lanes, Valid(new TrLinePosition(rows, rowBytes)))))
        val response = Decoupled(Vec(lanes, Valid(UInt((beatBytes * 8).W))))
        val reads = Output(Vec(layout.banks, Valid(UInt(log2Ceil(layout.depth).W))))
        val words = Input(Vec(layout.banks, UInt(256.W)))
        val enable = Input(Bool())
    })
    val returning = RegNext(io.request.fire, false.B)
    val positions = RegEnable(io.request.bits, io.request.fire)
    val results = Module(new Queue(chiselTypeOf(io.response.bits), 2, pipe = true, flow = true))
    io.response <> results.io.deq
    results.io.enq.valid := returning
    val reserved = results.io.count +& returning
    io.request.ready := io.enable && (reserved < 2.U || io.response.fire)
    assert(!returning || results.io.enq.ready, "TR store result must have a reserved complete-line slot")

    val addresses = io.request.bits.map { lane =>
        val route = new TrLineRoute(layout, lane.bits)
        (0 until layout.banks).map(route.address)
    }
    for ((port, b) <- io.reads.zipWithIndex) {
        val hits = io.request.bits.indices.map(i => io.request.bits(i).valid && addresses(i)(b).valid)
        val address = Mux1H(hits, addresses.map(_(b).bits))
        port.valid := io.request.fire && hits.reduce(_ || _)
        port.bits := address
        for (i <- hits.indices) {
            when (io.request.fire && hits(i)) {
                assert(addresses(i)(b).bits === address, "aligned TR store group needs one address per bank")
            }
        }
    }
    if (lanes == 8 && layout.banks == layout.chunksPerBeat) {
        // A TS group has one beat and eight consecutive, aligned memory rows.
        // Undo the group origin XOR once. Every format below is then fixed wiring.
        val first = positions.head.bits
        val words = TrXorExchange(io.words.toSeq, layout.bank(first.row, first.column))
        val slices = words.map(_.asTypeOf(Vec(64, UInt(4.W))))
        for ((lane, i) <- results.io.enq.bits.zipWithIndex) {
            lane.valid := positions(i).valid
            val horizontal = Cat((0 until layout.chunksPerBeat).reverse.map(b => words(b)(32 * i + 31, 32 * i)))
            val vertical = TrElementWidth.select(first.sew) { e =>
                val n = e / 4
                Cat((0 until beatBytes * 2).reverse.map { k =>
                    val row = k / n
                    val col = i * n + k % n
                    val bank = (Integer.reverse(row / 8) >>> (32 - log2Ceil(layout.banks))) ^ (col / 8)
                    slices(bank)((row % 8) * 8 + col % 8)
                })
            }
            lane.bits := Mux(first.transpose, vertical, horizontal)
        }
    } else {
        for ((lane, pos) <- results.io.enq.bits.zip(positions)) {
            lane.valid := pos.valid
            lane.bits := new TrLineRoute(layout, pos.bits).gather(io.words)
        }
    }
}

private[cute] class TrXorArray(implicit p: Parameters) extends CuteModule {
    private val layout = new TrXorLayout(Tensor_MN, Tensor_K, Matrix_MN, ReduceWidthByte, outsideDataWidthByte)
    private val bankBits = log2Ceil(layout.banks)
    val io = IO(new Bundle {
        val compute = new TrDataControlMatrixRegIO
        val write = Flipped(Vec(layout.banks, Valid(new TrPhysicalWord(layout.depth))))
        val read = Flipped(Vec(layout.banks, Valid(UInt(log2Ceil(layout.depth).W))))
        val result = Output(Vec(layout.banks, UInt(256.W)))
    })

    val entry = io.compute.BankAddr.bits.head
    val firstRow = (entry / ReduceGroupSize.U) << log2Ceil(Matrix_MN)
    val firstNibble = (entry % ReduceGroupSize.U) << log2Ceil(2 * ReduceWidthByte)
    val firstBank = layout.bank(firstRow, firstNibble)
    val computeGo = io.compute.BankAddr.fire
    io.compute.BankAddr.ready := !io.read.map(_.valid).reduce(_ || _) &&
        !io.write.map(_.valid).reduce(_ || _)
    when (computeGo) {
        assert(io.compute.BankAddr.bits.map(_ === entry).reduce(_ && _),
            "MTE lanes must address the same TR entry")
    }
    io.compute.Data.valid := RegNext(computeGo, false.B)

    // The varying row bits occupy the high bank bits, and the varying
    // column bits occupy the low bits. The remaining bits select the group.
    private val blocks = for {
        r <- 0 until ((Matrix_MN + 7) / 8)
        c <- 0 until ReduceWidthByte / 4
    } yield (r, c, (Integer.reverse(r) >>> (32 - bankBits)) ^ c)
    require(blocks.map(_._3).distinct.size == blocks.size)
    private val words = Wire(Vec(layout.banks, UInt(256.W)))
    private val readBank = RegEnable(firstBank, computeGo)
    private val half = RegEnable(firstRow.pad(3)(2), computeGo)
    for (bank <- 0 until layout.banks) {
        val sram = Module(new SRAMTemplate(gen = UInt(4.W), set = layout.depth,
            way = 64, singlePort = true, latency = 1, hasMbist = false, hasSramCtl = false,
            suffix = Some("cute_tr"))).suggestName(s"tr_bank_${bank}")
        val read = io.read(bank)
        val write = io.write(bank)
        assert(!(read.valid && write.valid), "a TR SRAM cannot read and write on the same edge")
        val selects = blocks.map { case (_, _, delta) => firstBank === (bank ^ delta).U }
        val addresses = blocks.map { case (r, c, _) =>
            layout.address(firstRow +& (8 * r).U, firstNibble +& (8 * c).U)
        }
        sram.io.r.req.valid := read.valid || (computeGo && selects.reduce(_ || _))
        sram.io.r.req.bits.setIdx := Mux(read.valid, read.bits, Mux1H(selects, addresses))
        sram.io.w.req.valid := write.valid
        sram.io.w.req.bits.setIdx := write.bits.address
        sram.io.w.req.bits.waymask.get := write.bits.mask
        sram.io.w.req.bits.data := write.bits.data.asTypeOf(Vec(64, UInt(4.W)))
        words(bank) := sram.io.r.resp.data.asUInt
    }
    io.result := words
    val computeWords = words.map { word =>
        if (Matrix_MN == 4) Mux(half, word(255, 128), word(127, 0)) else word
    }
    val orderedWords = TrXorExchange(computeWords.toSeq, readBank)
    for (r <- 0 until Matrix_MN) {
        val chunks = blocks.collect { case (wordRow, _, delta) if wordRow == r / 8 =>
            val slices = orderedWords(delta).asTypeOf(Vec(Matrix_MN min 8, UInt(32.W)))
            slices(r % 8)
        }
        io.compute.Data.bits(r) := Cat(chunks.reverse)
    }
}
