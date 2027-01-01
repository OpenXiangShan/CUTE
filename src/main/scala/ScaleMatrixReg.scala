package cute

import chisel3._
import chisel3.util._
import utility.sram.SRAMTemplate
import org.chipsalliance.cde.config.Parameters

private[cute] class ScaleReadPosition(implicit p: Parameters) extends CuteBundle {
    val row = UInt(log2Ceil(Tensor_MN).W)
    val k = UInt(cuteParams.mmaKGroupCountWidth.W)
}

private[cute] class ScaleBankWrite(depth: Int, wordBytes: Int) extends Bundle {
    val address = UInt(log2Ceil(depth).max(1).W)
    val enabled = Bool()
    val mask = UInt(wordBytes.W)
    val data = UInt((wordBytes * 8).W)
}

/** Each period of the scale plane is a banks-by-banks grid of physical words.
  * Within an aligned access rectangle the varying word-row bits select high
  * bank bits, and the varying word-column bits select low bank bits.
  */
private[cute] final class ScaleXorLayout(implicit val p: Parameters) extends CUTEImplParameters {
    val groups = cuteMatrixExtension.scaleRowBytes(Tensor_K)
    val perRow = groups / ReduceGroupSize
    val beat = outsideDataWidthByte
    val bandwidth = beat max (Matrix_MN * perRow)
    val height = (beat min Tensor_MN) max Matrix_MN
    val width = (beat min groups) max perRow
    val wordRows = bandwidth / width
    val wordCols = bandwidth / height
    val wordBytes = wordRows * wordCols
    val rowsPerBeat = (beat / groups) max 1
    val banks = bandwidth / wordBytes
    val depth = Tensor_MN * groups / bandwidth
    require(Seq(groups, perRow, wordRows, wordCols, banks, depth).forall(n => isPow2(n)))
    require(wordRows * banks == height && wordCols * banks == width)
    require(Tensor_MN % height == 0 && groups % width == 0)

    def low(x: UInt, size: Int): UInt =
        if (size == 1) 0.U else x.pad(log2Ceil(size))(log2Ceil(size) - 1, 0)
    def reverse(x: UInt): UInt = if (banks == 1) 0.U else Reverse(low(x, banks))
    def wordRow(r: UInt): UInt = low(r >> log2Ceil(wordRows), banks)
    def wordCol(g: UInt): UInt = low(g >> log2Ceil(wordCols), banks)
    def bank(row: UInt, group: UInt): UInt = reverse(wordRow(row)) ^ wordCol(group)
    def lane(row: UInt, group: UInt): UInt =
        (low(row, wordRows) << log2Ceil(wordCols)) | low(group, wordCols)
    def period(r: UInt, g: UInt): UInt =
        (r >> log2Ceil(height)) * (groups / width).U +& (g >> log2Ceil(width))
    def address(tile: UInt, localRow: UInt): UInt = (tile << log2Ceil(banks)) | localRow

    def delta(r: Int, c: Int): Int =
        (if (banks == 1) 0 else Integer.reverse(r) >>> (32 - log2Ceil(banks))) ^ c

    private def rotate(data: Seq[UInt], amount: UInt): Seq[UInt] =
        (0 until log2Ceil(beat) by 2).foldLeft[Seq[UInt]](data) { (stage, lo) =>
            val hi = (lo + 1) min (log2Ceil(beat) - 1)
            val sel = UIntToOH(amount(hi, lo))
            stage.indices.map { i =>
                Mux1H(sel, sel.asBools.indices.map(j => stage((i + (j << lo)) % beat)))
            }
        }

    // Align once per loader. A byte at logical coordinate i comes from
    // (lineBase + i) mod beat, even for a split or out-of-order response.
    def scatter(pos: ScaleFragment, lineBase: UInt): Vec[ScaleBankWrite] = {
        val data = pos.data.asTypeOf(Vec(beat, UInt(8.W)))
        val bytes = rotate(data, lineBase)
        val start = Mux(pos.vertical, low(pos.row, height), low(pos.group, width))
        val end = pos.limit
        val wordIndex = wordRow(pos.row)
        val columnIndex = wordCol(pos.group)
        val code = Mux(pos.vertical, columnIndex, reverse(wordIndex))
        // Order both axes by their bank contribution. Vertical fragments
        // vary in reversed word-row order. Shuffle masks with their bytes.
        val payload = (0 until banks).map { k =>
            val lanes = for (r <- 0 until wordRows; c <- 0 until wordCols) yield {
                val y = delta(k, 0) * wordRows + r
                val x = k * wordCols + c
                val packed = (r % rowsPerBeat) * groups + x
                val h = low(pos.row, wordRows) === r.U && x.U >= start && x.U < end
                val v = low(pos.group, wordCols) === c.U && y.U >= start && y.U < end
                val rectangle = (low(pos.row, wordRows) >> log2Ceil(rowsPerBeat)) === (r / rowsPerBeat).U &&
                    packed.U < pos.count
                val enable = Mux(pos.packed, rectangle, Mux(pos.vertical, v, h))
                val value = Mux(pos.packed, bytes(packed % beat), Mux(pos.vertical, bytes(y % beat), bytes(x % beat)))
                enable -> value
            }
            val mask = VecInit(lanes.map(_._1)).asUInt
            Cat(mask, VecInit(lanes.map(_._2)).asUInt)
        }
        // A bank is active iff any byte of the original word is active.
        // Evaluate this before the XOR and the register-owner selection.
        val masks = payload.map(_ >> (8 * wordBytes))
        val enabled = TrXorExchange.direct(masks.map(_.orR.asUInt), code)
        val routedMasks = TrXorExchange.direct(masks, code)
        val routedData = TrXorExchange.line(payload.map(_(8 * wordBytes - 1, 0)), code)
        val writes = Wire(Vec(banks, new ScaleBankWrite(depth, wordBytes)))
        for ((write, b) <- writes.zipWithIndex) {
            val row = Mux(pos.vertical, reverse(b.U ^ columnIndex), wordIndex)
            write.address := address(period(pos.row, pos.group), row)
            write.enabled := enabled(b).asBool
            write.mask := routedMasks(b)
            write.data := routedData(b)
        }
        writes
    }

    // Decode bank selects alongside the SRAM read. A one-column word
    // folds the rotation of a compact row into the bank select.
    def gather(read: ValidIO[ScaleStorePosition], data: UInt, packed: Bool, displacement: UInt): UInt = {
        val pos = read.bits
        val advance = read.valid
        val lineWidth = groups min beat
        val origin = bank(pos.row, pos.group)
        val short = !pos.vertical && !packed
        val shift = low(displacement, lineWidth)
        val words = data.asTypeOf(Vec(banks, UInt((8 * wordBytes).W)))
        val ordered = (0 until banks).map { k =>
            val index = if (wordCols == 1) Mux(short, low(shift + k.U, lineWidth), k.U) else k.U
            val select = RegEnable(UIntToOH(origin ^ index, banks), advance)
            Mux1H(select, words.toSeq).asTypeOf(Vec(wordBytes, UInt(8.W)))
        }
        val laneBase = RegEnable(lane(pos.row, pos.group), advance)

        def horizontal(i: Int): UInt = {
            val col = i % lineWidth
            val index = laneBase | ((i / lineWidth) * wordCols + col % wordCols).U
            ordered(col / wordCols)(low(index, wordBytes))
        }
        val row = (0 until lineWidth).map(horizontal)
        val rotated = if (wordCols == 1) row else {
            val amount = RegEnable(shift, advance)
            val bytes = VecInit(row)
            row.indices.map(i => bytes(low(amount + i.U, lineWidth)))
        }

        val column = (0 until beat).map { i =>
            val index = laneBase | ((i % wordRows) * wordCols).U
            val word = ordered(delta(i / wordRows, 0))
            if (wordCols == 1 && wordRows <= beat) word(i % wordRows)
            else word(low(index, wordBytes))
        }
        val vertical = rotate(column, RegEnable(low(displacement, beat), advance))
        VecInit((0 until beat).map { i =>
            val rectangle = if (wordCols == 1 && wordRows == rowsPerBeat) ordered(i % lineWidth)(i / lineWidth)
                else horizontal(i)
            val normal = Mux(packed, rectangle, rotated(i % lineWidth))
            Mux(pos.vertical, vertical(i), normal)
        }).asUInt
    }
}

private[cute] class ScaleMatrixReg(implicit p: Parameters) extends CuteModule {
    private val layout = new ScaleXorLayout
    import layout.{banks, depth, wordBytes, wordRows, wordCols, bandwidth, groups, perRow}
    val io = IO(new Bundle {
        val write = Flipped(Valid(Vec(banks, new ScaleBankWrite(depth, wordBytes))))
        val read = Flipped(Valid(new Bundle {
            val row = UInt(log2Ceil(Tensor_MN).W)
            val group = UInt(log2Ceil(groups).max(1).W)
        }))
        val store = Flipped(Valid(new ScaleStorePosition))
        val storeData = Output(UInt((8 * bandwidth).W))
        val data = Output(Vec(Matrix_MN, UInt((perRow * 8).W)))
    })
    assert(PopCount(Seq(io.write.valid, io.read.valid, io.store.valid)) <= 1.U)
    // The MTE reads a full aligned block. The consumer selects the active
    // scale groups for the current format from the returned row vectors.
    private val store = io.store.bits
    private val row = Mux(io.store.valid, store.row, io.read.bits.row)
    private val group = Mux(io.store.valid, store.group, (io.read.bits.group >> log2Ceil(perRow)) << log2Ceil(perRow))
    private val readPeriod = layout.period(row, group)
    private val firstWord = layout.wordRow(row)
    private val firstBank = layout.bank(row, group)
    private val blockRows = (Matrix_MN + wordRows - 1) / wordRows
    private val blockCols = (perRow + wordCols - 1) / wordCols
    private val blocks = for (r <- 0 until blockRows; c <- 0 until blockCols) yield (r, layout.delta(r, c))
    require(blocks.map(_._2).distinct.size == blocks.size)

    private val words = (0 until banks).map { b =>
        val write = io.write.bits(b)
        val selects = blocks.map { case (_, d) => firstBank === (b ^ d).U }
        val readRow = Mux1H(selects, blocks.map { case (r, _) => firstWord | r.U })
        val sram = Module(new SRAMTemplate(gen = UInt(8.W), set = depth, way = wordBytes,
            singlePort = true, latency = 1, hasMbist = false, hasSramCtl = false,
            suffix = Some("cute_scale"))).suggestName(s"scale_bank_${b}")
        when (io.write.valid) { assert(write.enabled === write.mask.orR) }
        sram.io.w.req.valid := io.write.valid && write.enabled
        sram.io.w.req.bits.setIdx := write.address
        sram.io.w.req.bits.waymask.foreach(_ := write.mask)
        sram.io.w.req.bits.data := write.data.asTypeOf(Vec(wordBytes, UInt(8.W)))
        val storeRow = Mux(store.vertical, layout.reverse(b.U ^ layout.wordCol(group)), firstWord)
        sram.io.r.req.valid := io.store.valid || (io.read.valid && selects.reduce(_ || _))
        sram.io.r.req.bits.setIdx := layout.address(readPeriod, Mux(io.store.valid, storeRow, readRow))
        sram.io.r.resp.data.asUInt
    }
    private val ordered = TrXorExchange(words, RegEnable(firstBank, io.read.valid))
    private val laneBase = RegEnable(layout.lane(row, group), io.read.valid)
    for (r <- 0 until Matrix_MN) {
        val scales = (0 until perRow).map { c =>
            val word = ordered(layout.delta(r / wordRows, c / wordCols)).asTypeOf(Vec(wordBytes, UInt(8.W)))
            word(layout.low(laneBase | ((r % wordRows) * wordCols + c % wordCols).U, wordBytes))
        }
        io.data(r) := Cat(scales.reverse)
    }

    // Only the selected register drives the shared SS permutation network.
    io.storeData := Cat(words.reverse)
}
