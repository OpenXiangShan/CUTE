package cute

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._

/** Numeric loaders traverse the tile on independent lanes. Ordinary full-width
  * loads can reorder complete row groups before entering the request queues.
  */
private[cute] class MultiChannelTrLoader(unit: Int)(implicit p: Parameters)
    extends TrLineLoader(unit, p(CuteParamsKey).TrMatrixRegNBanks) {
    private val base = RegEnable(cfg.Tensor.baseVaddr, accept)
    private val requested = RegInit(0.U(countBits.W))
    private val fires = VecInit(io.LocalMMUIO.Request.map(_.fire))
    private val countFires = if (FramedMemoryIssue) {
        val registered = RegInit(0.U(lanes.W))
        registered := fires.asUInt
        registered
    } else fires.asUInt
    when (accept && !cfg.Is_Transpose) { requested := 0.U }
        .elsewhen (!transpose && countFires.orR) { requested := requested + PopCount(countFires) }
    io.perfProbe.loadTotalFired := requested
    io.perfProbe.loadPerfectBatch := !transpose && fires.asUInt.andR
    private val fullWidth = lanes == 8 && L2NBanks == 8 &&
        (if (unit == 0) TrLoader0ResponseChannelCount else TrLoader1ResponseChannelCount) == 8
    private def permutationLegal(groupCount: UInt): Bool = abBatchSchedule match {
        case ABBatchSchedule.Permute(_, multiplier) if fullWidth =>
            val counts = (1 to Tensor_MN / lanes).filter(ABBatchSchedule.coprime(multiplier, _))
            VecInit(counts.map(c => groupCount === c.U)).asUInt.orR
        case _ => true.B
    }
    private val permutationValid = RegEnable(permutationLegal(taskRows >> bankBits), accept)

    private class ScheduledAddresses {
        val groupWidth = log2Ceil((Tensor_MN max (2 * Tensor_K)) / lanes + 1)
        val count = Reg(UInt(groupWidth.W))
        val first = Reg(UInt(groupWidth.W))
        val step = Reg(UInt(groupWidth.W))
        val wrapAt = Reg(UInt(groupWidth.W))
        val physicalGroup = Reg(Vec(lanes, UInt(groupWidth.W)))
        val tailBase = Reg(Vec(lanes, UInt(MMUAddrWidth.W)))
        val beatAddress = Seq.fill(lanes)(new SplitBeatAddress(MMUAddrWidth))
        val wrapNow = Reg(Vec(lanes, Bool()))
        val enterTailNow = Reg(Vec(lanes, Bool()))
        val atTail = Reg(Vec(lanes, Bool()))
        val lastBeat = Reg(Vec(lanes, Bool()))
        val singleBeat = Reg(Bool())
        val beforeLastBeat = Reg(chiselTypeOf(beats))
        val beforeTail = Reg(UInt(groupWidth.W))
        val seedReady = RegInit(false.B)

        private val laneOffset = Reg(Vec(lanes, UInt(MMUAddrWidth.W)))
        private val groupStride = Reg(UInt(MMUAddrWidth.W))
        private val firstOffset = Reg(UInt(MMUAddrWidth.W))
        private val tailOffset = Reg(UInt(MMUAddrWidth.W))
        private val laneBase = Reg(Vec(lanes, UInt(MMUAddrWidth.W)))
        private val forward = Reg(UInt(MMUAddrWidth.W))
        val forwardDelta = Reg(UInt(MMUAddrWidth.W))
        val backwardDelta = Reg(UInt(MMUAddrWidth.W))
        private val lastBeatOffset = Reg(UInt(MMUAddrWidth.W))
        private val startAddress = accept && !cfg.LoadTaskInfo.Is_ZeroLoad && taskRows =/= 0.U && taskBeats =/= 0.U
        private val multiplyOffsets = RegNext(startAddress, false.B)
        private val combineOffsets = RegNext(multiplyOffsets, false.B)
        private val finishOffsets = RegNext(combineOffsets, false.B)
        private val finalizeOffsets = RegNext(finishOffsets, false.B)
        private val seed = RegNext(finalizeOffsets, false.B)
        private val finishSeed = RegNext(seed, false.B)

        // Group multipliers run once per task. Recurrent dQ address updates use split carry.
        private def groupOffset(groups: UInt, offset: UInt): Unit = {
            val lowWidth = MMUAddrWidth / 2
            val highWidth = MMUAddrWidth - lowWidth
            val lowProductWidth = lowWidth + groups.getWidth
            val lowPartWidth = 8
            val lowProducts = (0 until lowWidth by lowPartWidth).map { low =>
                val bits = (lowWidth - low) min lowPartWidth
                RegEnable(groupStride(low + bits - 1, low) * groups, multiplyOffsets)
            }
            val highProduct = RegEnable((groupStride(MMUAddrWidth - 1, lowWidth) * groups)(highWidth - 1, 0),
                multiplyOffsets)
            val lowCarrySave = Reg(Vec(2, UInt(lowProductWidth.W)))
            val lowResult = Reg(UInt(lowWidth.W))
            val highCarry = Reg(UInt((lowProductWidth - lowWidth).W))
            when(combineOffsets) {
                val shiftedProducts = lowProducts.zipWithIndex.map { case (product, index) =>
                    (product.pad(lowProductWidth) << (index * lowPartWidth))(lowProductWidth - 1, 0)
                }
                val (sum, carry) = MemoryAddressAdd.compressPartialProducts(shiftedProducts.padTo(2, 0.U), lowProductWidth)
                lowCarrySave(0) := sum
                lowCarrySave(1) := carry
            }
            when(finishOffsets) {
                val lowProduct = MemoryAddressAdd(lowCarrySave(0), lowCarrySave(1))
                lowResult := lowProduct(lowWidth - 1, 0)
                highCarry := lowProduct(lowProductWidth - 1, lowWidth)
            }
            when(finalizeOffsets) {
                val combinedHigh = MemoryAddressAdd(highProduct, highCarry)
                offset := Cat(combinedHigh, lowResult)
            }
        }

        when(accept) {
            val groups = taskRows >> bankBits
            val commandStride = cfg.Tensor.stride
            val (offset, multiplier) = abBatchSchedule match {
                case ABBatchSchedule.Natural => (0, 1)
                case ABBatchSchedule.Rotate(offset) => (offset, 1)
                case ABBatchSchedule.Permute(offset, multiplier) => (offset, multiplier)
            }
            val scheduled = fullWidth.B && !cfg.Is_Transpose && permutationLegal(groups)
            seedReady := false.B
            count := groups
            first := Mux(scheduled, ABBatchSchedule.reduceConstant(offset, groups), 0.U)
            step := Mux(scheduled, ABBatchSchedule.reduceConstant(multiplier, groups), (groups > 1.U).asUInt)
            groupStride := commandStride << bankBits
            for (i <- laneOffset.indices) {
                laneOffset(i) := (i match {
                    case 0 => 0.U
                    case 1 => commandStride
                    case 2 => commandStride << 1
                    case 3 => MemoryAddressAdd(commandStride, commandStride << 1)
                    case 4 => commandStride << 2
                    case 5 => MemoryAddressAdd(commandStride, commandStride << 2)
                    case 6 => MemoryAddressAdd(commandStride << 1, commandStride << 2)
                    case 7 => MemoryAddressAdd.subtract((commandStride << 3)(MMUAddrWidth - 1, 0), commandStride)
                })
            }
            singleBeat := taskBeats === 1.U
            beforeLastBeat := taskBeats - 2.U
            lastBeatOffset := (taskBeats - 1.U) << log2Ceil(outsideDataWidthByte)
            beforeTail := groups - 2.U
        }
        groupOffset(first, firstOffset)
        groupOffset(count, tailOffset)
        groupOffset(step, forward)
        when(multiplyOffsets) {
            wrapAt := count - step
            for (i <- laneBase.indices) laneBase(i) := MemoryAddressAdd(base, laneOffset(i))
        }
        when(seed) {
            forwardDelta := MemoryAddressAdd.subtract(forward, lastBeatOffset)
            for (i <- beatAddress.indices) {
                beatAddress(i).initialize(laneBase(i), firstOffset)
                tailBase(i) := MemoryAddressAdd(laneBase(i), tailOffset)
                physicalGroup(i) := first
                wrapNow(i) := first >= wrapAt
                enterTailNow(i) := count === 1.U
                atTail(i) := count === 0.U
                lastBeat(i) := singleBeat
            }
        }
        when(finishSeed && !accept) {
            backwardDelta := MemoryAddressAdd.subtract(forwardDelta, tailOffset)
            seedReady := true.B
        }
    }

    private val scheduledAddresses = Option.when(FramedMemoryIssue)(new ScheduledAddresses)

    for ((req, i) <- io.LocalMMUIO.Request.zipWithIndex) {
        val lane = new Lane(i)
        import lane.{row, beat}
        val batch = row >> bankBits
        val complete = rows >> bankBits
        def referenceMemoryRow: UInt = if (fullWidth && abBatchSchedule != ABBatchSchedule.Natural) {
            val order = ABBatchSchedule.batch(batch, complete, abBatchSchedule)
            Mux(!transpose && !zero && permutationValid && batch < complete,
                (order << bankBits) | i.U, row)
        } else row
        val memoryRow = scheduledAddresses.map(s => Mux(zero, row, Cat(s.physicalGroup(i), i.U(bankBits.W))))
            .getOrElse(referenceMemoryRow)
        val (offer, advance) = lane.issue(memoryRow, scheduledAddresses.map(_.seedReady).getOrElse(true.B))
        val lastBeat = scheduledAddresses.map(s => Mux(zero, beat +& 1.U === beats, s.lastBeat(i)))
            .getOrElse(beat +& 1.U === beats)
        val beatBytes = outsideDataWidthByte.U
        def referenceAddress: UInt = base + memoryRow * stride + (beat << log2Ceil(outsideDataWidthByte))
        if (FramedMemoryIssue) {
            val schedule = scheduledAddresses.get
            val queue = Module(new MemoryHeadQueue(new MMURequestIO, entries = 3))
            queue.io.enq <> offer
            req <> queue.io.deq
            offer.bits.RequestAddr := schedule.beatAddress(i).address
            when(offer.fire) {
                assert(memoryRow === referenceMemoryRow)
                assert(offer.bits.RequestAddr === referenceAddress)
                assert(lastBeat === (beat +& 1.U === beats))
                schedule.lastBeat(i) := Mux(lastBeat, schedule.singleBeat, beat === schedule.beforeLastBeat)
                val group = schedule.physicalGroup(i)
                val wrap = schedule.wrapNow(i)
                val next = Mux(wrap, group - schedule.wrapAt, group + schedule.step)
                when(!lastBeat) {
                    schedule.beatAddress(i).advance(beatBytes)
                }.elsewhen(!schedule.atTail(i)) {
                    val enterTail = schedule.enterTailNow(i)
                    schedule.physicalGroup(i) := Mux(enterTail, schedule.count, next)
                    schedule.wrapNow(i) := next >= schedule.wrapAt
                    schedule.enterTailNow(i) := !enterTail && batch === schedule.beforeTail
                    schedule.atTail(i) := enterTail
                    when(enterTail) {
                        schedule.beatAddress(i).initialize(schedule.tailBase(i))
                    }.otherwise {
                        schedule.beatAddress(i).advance(Mux(wrap, schedule.backwardDelta, schedule.forwardDelta))
                    }
                }
            }
        } else {
            req <> Queue(offer, 2)
            offer.bits.RequestAddr := referenceAddress
        }
        when(advance) {
            when(lastBeat) { row := row + lanes.U; beat := 0.U }
              .otherwise { beat := beat + 1.U }
        }
    }
}

/** The request width is local to this storer. Every physical ACK lane remains connected. */
class MultiChannelTrStorer(requestChannelCount: Int, contextName: String)(implicit p: Parameters)
    extends TrLineStorer(requestChannelCount) {
    override def desiredName: String = s"MultiChannelTrStorer_${VerilogNameHelper.sanitize(contextName)}"
    private val sent = RegInit(0.U(requestChannelCount.W))
    private val fires = VecInit((0 until requestChannelCount).map(i => sendLine(i, active(i) && !sent(i))))
    retireGroup((active & ~(sent | fires.asUInt)) === 0.U)
    when (io.result.fire) { sent := 0.U }.otherwise { sent := sent | fires.asUInt }

    io.memory.Response.foreach(_.ready := acceptAck)
}
