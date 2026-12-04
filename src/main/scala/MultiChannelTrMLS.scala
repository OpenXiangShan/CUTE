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
    when (accept && !cfg.Is_Transpose) { requested := 0.U }
        .elsewhen (!transpose) { requested := requested + PopCount(fires) }
    io.perfProbe.loadTotalFired := requested
    io.perfProbe.loadPerfectBatch := !transpose && fires.asUInt.andR
    private val fullWidth = lanes == 8 && L2NBanks == 8 &&
        (if (unit == 0) TrLoader0ResponseChannelCount else TrLoader1ResponseChannelCount) == 8
    private val permutationValid = if (ABBatchScheduleMode == ABBatchSchedule.Permute && fullWidth) {
        val counts = (1 to Tensor_MN / lanes).filter(ABBatchSchedule.coprime(ABBatchPermutationMul, _))
        RegEnable(counts.map(c => (taskRows / lanes.U) === c.U).reduce(_ || _), accept)
    } else true.B
    for ((req, i) <- io.LocalMMUIO.Request.zipWithIndex) {
        val lane = new Lane(i)
        import lane.{row, beat}
        val batch = row >> bankBits
        val complete = rows >> bankBits
        val memoryRow = if (fullWidth && ABBatchScheduleEnable) {
            val order = ABBatchSchedule.batch(batch, complete, ABBatchScheduleMode,
                ABBatchRotateOffset, ABBatchPermutationMul)
            Mux(!transpose && !zero && permutationValid && batch < complete,
                (order << bankBits) | i.U, row)
        } else row
        val (offer, advance) = lane.issue(memoryRow)
        req <> Queue(offer, 2)
        val lastBeat = beat +& 1.U === beats
        offer.bits.RequestAddr := base + memoryRow * stride + (beat << 6)
        when (advance) {
            when (lastBeat) { row := row + lanes.U; beat := 0.U }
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
