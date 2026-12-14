package cute

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.{ParallelMux, XSPerfAccumulate}

object LocalMMUSourceClass {
  val AccLoader0 = 0
  val AccStorer0 = 1
  val TrLoader0 = 2
  val AScale = 3
  val TrLoader1 = 4
  val BScale = 5
  val TrStorer0 = 6
  val Count = 7
  val None = Count

  val names = Seq("CLoad", "CStore", "A", "AScale", "B", "BScale", "trStorer0")
}

class LocalMMUSchedulerCandidate(val bankCount: Int)(implicit p: Parameters) extends CuteBundle {
  val request = new MMURequestIO
  // Request-lane ownership is separate from the physical L2 response input.
  // `returnBank` remains the MatrixReg/Omega destination bank.
  val physicalInput = UInt(log2Ceil(bankCount).W)
  val returnBank = UInt(log2Ceil(bankCount).W)
}

/**
 * Arbitrate ACC loads, TR loads and scales, then ACC and TR stores.
 * Framed admission selects one source and allocates a frame on fire. The
 * legacy path admits compatible lanes from multiple sources in one cycle.
 */
class CollisionAwareLocalMMUScheduler(
  laneCount: Int,
  bankCount: Int,
  aResponseChannels: Int,
  bResponseChannels: Int,
  cLoadResponseChannels: Int,
  cStoreResponseChannels: Int,
  aLegacy: Boolean,
  bLegacy: Boolean,
  cLoadLegacy: Boolean,
  cStoreLegacy: Boolean,
  cLoadPrechecked: Boolean = false,
  framedAdmission: Boolean = false
)(implicit p: Parameters) extends CuteModule {
  require(isPow2(laneCount) && laneCount == bankCount)
  require(!cLoadPrechecked || (!cLoadLegacy && cLoadResponseChannels == laneCount))

  private val ownerWidth = log2Ceil(LocalMMUSourceClass.Count + 1)

  val io = IO(new Bundle {
    val candidates = Flipped(Vec(LocalMMUSourceClass.Count,
      Vec(laneCount, Decoupled(new LocalMMUSchedulerCandidate(bankCount)))))
    val llc = Vec(laneCount, Decoupled(new MMURequestIO))
    val sourceGrant = Output(Vec(LocalMMUSourceClass.Count, UInt(laneCount.W)))
    val frameWinner = Option.when(framedAdmission)(Output(UInt(LocalMMUSourceClass.Count.W)))
    val frameSpace = Option.when(framedAdmission)(Input(Bool()))
    val allocPermit = Option.when(framedAdmission)(Input(UInt(laneCount.W)))
    val selectedOwner = Output(Vec(laneCount, UInt(ownerWidth.W)))
    val selectedBank = Option.when(framedAdmission)(Output(Vec(laneCount, UInt(log2Ceil(bankCount).W))))
    val survivor = Output(Vec(4, UInt(laneCount.W)))
    val collisionMasked = Output(Vec(4, UInt(laneCount.W)))
    val evaluated = Output(Vec(LocalMMUSourceClass.Count, UInt(laneCount.W)))
    val priorityBlocked = Output(Vec(LocalMMUSourceClass.Count, UInt(laneCount.W)))
    val selectedFire = Output(Vec(LocalMMUSourceClass.Count, UInt(laneCount.W)))
    val held = Output(UInt(laneCount.W))
    val cLoadRefill = Output(UInt(laneCount.W))
  })

  for (source <- 0 until LocalMMUSourceClass.Count; lane <- 0 until laneCount) {
    io.candidates(source)(lane).ready := false.B
  }

  private def domainMask(
    source: Int,
    responseChannels: Int,
    legacy: Boolean,
    candidateEligible: Seq[Bool]
  ): UInt = {
    val valids = (0 until laneCount).map { lane =>
      io.candidates(source)(lane).valid && candidateEligible(lane)
    }
    // Omega input position is the addressed L2 bank, not the request lane.
    // Select one deterministic owner for duplicate physical inputs before
    // evaluating the network, then scatter the physical survivor mask back to
    // the original request lanes.
    val physicalOwners = (0 until bankCount).map { physical =>
      val owner = Wire(Vec(laneCount, Bool()))
      var seen: Bool = false.B
      for (lane <- 0 until laneCount) {
        val matches = valids(lane) && io.candidates(source)(lane).bits.physicalInput === physical.U
        owner(lane) := matches && !seen
        seen = seen || matches
      }
      owner
    }
    val physicalValids = physicalOwners.map(_.asUInt.orR)
    val physicalDestinations = (0 until bankCount).map { physical =>
      val destinations = (0 until laneCount).map { lane =>
        val destinationBank = io.candidates(source)(lane).bits.returnBank
        OmegaTopology.destinationLane(destinationBank,
          laneCount, responseChannels, bankCount)
      }
      Mux1H(physicalOwners(physical).toSeq, destinations)
    }
    val survivorPhysical = if (legacy) {
      VecInit(physicalValids).asUInt
    } else {
      OmegaTopology.incrementalCompatibleMask(
        physicalValids,
        physicalDestinations,
        Seq.fill(bankCount)(false.B)
      )
    }
    VecInit((0 until laneCount).map { lane =>
      (0 until bankCount).map { physical =>
        physicalOwners(physical)(lane) && survivorPhysical(physical)
      }.reduce(_ || _)
    }).asUInt
  }

  /** Full-width eight-bank AB admission. Identity layouts use the optimized
    * fabric; other layouts rely on its ordinary response backpressure.
    */
  private def identityMask(source: Int, candidateEligible: Seq[Bool]): UInt = {
    val accepted = (0 until laneCount).map { lane =>
      val candidate = io.candidates(source)(lane)
      val duplicate = (0 until lane).map { earlier =>
        io.candidates(source)(earlier).valid && candidateEligible(earlier) &&
          io.candidates(source)(earlier).bits.physicalInput === candidate.bits.physicalInput
      }
      candidate.valid && candidateEligible(lane) && !(if (duplicate.isEmpty) false.B else VecInit(duplicate).asUInt.orR)
    }
    VecInit(accepted).asUInt
  }

  val priorityOrder = Seq(
    LocalMMUSourceClass.AccLoader0,
    LocalMMUSourceClass.TrLoader0,
    LocalMMUSourceClass.AScale,
    LocalMMUSourceClass.TrLoader1,
    LocalMMUSourceClass.BScale,
    LocalMMUSourceClass.AccStorer0,
    LocalMMUSourceClass.TrStorer0
  )

  if (cLoadPrechecked) {
    val candidates = io.candidates(LocalMMUSourceClass.AccLoader0)
    val conflicts = OmegaTopology.routeConflicts(
      candidates.map(_.bits.physicalInput), candidates.map(_.bits.returnBank), laneCount)
    for (i <- 0 until laneCount; j <- 0 until i) {
      assert(!(candidates(i).valid && candidates(j).valid && conflicts(i)(j)),
        "Prechecked C-load requests must have distinct L2 banks and compatible Omega routes")
    }
  }

  private def sourceMask(source: Int, tierEligible: Seq[Bool]): UInt = source match {
      case LocalMMUSourceClass.AccLoader0 if cLoadPrechecked =>
        VecInit(io.candidates(source).map(_.valid)).asUInt
      case LocalMMUSourceClass.AccLoader0 =>
        domainMask(source, cLoadResponseChannels, cLoadLegacy, tierEligible)
      case LocalMMUSourceClass.AccStorer0 if FramedMemoryIssue && cStoreLegacy && laneCount == 8 =>
        val mask = identityMask(source, tierEligible)
        assert(mask === domainMask(source, cStoreResponseChannels, legacy = true, tierEligible))
        mask
      case LocalMMUSourceClass.AccStorer0 =>
        domainMask(source, cStoreResponseChannels, cStoreLegacy, tierEligible)
      case LocalMMUSourceClass.TrStorer0 =>
        identityMask(source, tierEligible)
      case LocalMMUSourceClass.TrLoader0 =>
        if (!aLegacy && laneCount == 8 && aResponseChannels == laneCount) identityMask(source, tierEligible)
        else domainMask(source, aResponseChannels, aLegacy, tierEligible)
      case LocalMMUSourceClass.TrLoader1 =>
        if (!bLegacy && laneCount == 8 && bResponseChannels == laneCount) identityMask(source, tierEligible)
        else domainMask(source, bResponseChannels, bLegacy, tierEligible)
      case _ if FramedMemoryIssue => identityMask(source, tierEligible)
      case _ => VecInit((0 until laneCount).map(lane =>
        io.candidates(source)(lane).valid && tierEligible(lane))).asUInt
    }

  // Commit tiers progressively. Request lanes and addressed L2 banks selected
  // by higher-priority traffic are unavailable to lower tiers.
  val selectedBySource = Wire(Vec(LocalMMUSourceClass.Count, UInt(laneCount.W)))
  val survivorBySource = Wire(Vec(LocalMMUSourceClass.Count, UInt(laneCount.W)))
  val evaluatedBySource = Wire(Vec(LocalMMUSourceClass.Count, UInt(laneCount.W)))
  val collisionBySource = Wire(Vec(LocalMMUSourceClass.Count, UInt(laneCount.W)))
  selectedBySource := VecInit(Seq.fill(LocalMMUSourceClass.Count)(0.U(laneCount.W)))
  survivorBySource := VecInit(Seq.fill(LocalMMUSourceClass.Count)(0.U(laneCount.W)))
  evaluatedBySource := VecInit(Seq.fill(LocalMMUSourceClass.Count)(0.U(laneCount.W)))
  collisionBySource := VecInit(Seq.fill(LocalMMUSourceClass.Count)(0.U(laneCount.W)))
  io.frameWinner.foreach(_ := 0.U)
  if (FramedMemoryIssue) {
    val allLanes = Seq.fill(laneCount)(true.B)
    val offeredMasks = priorityOrder.map(source => VecInit(io.candidates(source).map(_.valid)).asUInt)
    val active = VecInit(offeredMasks.map(_.orR)).asUInt
    val winner = VecInit(priorityOrder.indices.map { index =>
      val higherPriorityActive = if (index == 0) false.B else active(index - 1, 0).orR
      active(index) && !higherPriorityActive
    }).asUInt
    io.frameWinner.foreach(_ := VecInit((0 until LocalMMUSourceClass.Count).map(source =>
      winner(priorityOrder.indexOf(source)))).asUInt)
    val sourceMasks = priorityOrder.map(source => sourceMask(source, allLanes))
    assert(PopCount(winner) <= 1.U)
    for ((source, index) <- priorityOrder.zipWithIndex) {
      val mask = sourceMasks(index)
      val offered = offeredMasks(index)
      assert(!winner(index) || mask.orR, "LocalMMU active source must have an eligible lane")
      selectedBySource(source) := Mux(winner(index), mask, 0.U)
      survivorBySource(source) := mask
      evaluatedBySource(source) := Mux(winner(index), offered, 0.U)
      collisionBySource(source) := Mux(winner(index), offered & ~mask, 0.U)
    }
  } else {
    var occupiedLanes: Seq[Bool] = Seq.fill(laneCount)(false.B)
    var occupiedPhysicalInputs: Seq[Bool] = Seq.fill(bankCount)(false.B)
    for (source <- priorityOrder) {
      val tierEligible = (0 until laneCount).map { lane =>
        val candidate = io.candidates(source)(lane)
        val physicalFree = Mux1H((0 until bankCount).map(physical =>
          (candidate.bits.physicalInput === physical.U) -> !occupiedPhysicalInputs(physical)))
        !occupiedLanes(lane) && physicalFree
      }
      val tierSurvivor = sourceMask(source, tierEligible)
      val evaluated = VecInit((0 until laneCount).map(lane =>
        io.candidates(source)(lane).valid && tierEligible(lane))).asUInt
      val selected = (0 until laneCount).map { lane =>
        io.candidates(source)(lane).valid && tierEligible(lane) && tierSurvivor(lane)
      }
      survivorBySource(source) := tierSurvivor
      evaluatedBySource(source) := evaluated
      collisionBySource(source) := evaluated & ~tierSurvivor
      selectedBySource(source) := VecInit(selected).asUInt
      occupiedLanes = occupiedLanes.zip(selected).map { case (occupied, wins) => occupied || wins }
      occupiedPhysicalInputs = occupiedPhysicalInputs.zipWithIndex.map { case (occupied, physical) =>
        occupied || (0 until laneCount).map(lane =>
          selected(lane) && io.candidates(source)(lane).bits.physicalInput === physical.U).reduce(_ || _)
      }
    }
  }
  io.survivor := VecInit(
    survivorBySource(LocalMMUSourceClass.AccLoader0),
    survivorBySource(LocalMMUSourceClass.AccStorer0),
    survivorBySource(LocalMMUSourceClass.TrLoader0),
    survivorBySource(LocalMMUSourceClass.TrLoader1)
  )
  io.collisionMasked := VecInit(
    collisionBySource(LocalMMUSourceClass.AccLoader0),
    collisionBySource(LocalMMUSourceClass.AccStorer0),
    collisionBySource(LocalMMUSourceClass.TrLoader0),
    collisionBySource(LocalMMUSourceClass.TrLoader1)
  )
  for (source <- 0 until LocalMMUSourceClass.Count) {
    val offered = VecInit(io.candidates(source).map(_.valid)).asUInt
    io.sourceGrant(source) := selectedBySource(source)
    io.evaluated(source) := evaluatedBySource(source)
    io.priorityBlocked(source) := offered & ~evaluatedBySource(source)
    io.selectedFire(source) := VecInit(io.candidates(source).map(_.fire)).asUInt
  }
  // Preserve the performance interface; no requests are held by this arbiter.
  io.held := 0.U
  val abRefillFire = io.selectedFire(LocalMMUSourceClass.TrLoader0) |
    io.selectedFire(LocalMMUSourceClass.AScale) |
    io.selectedFire(LocalMMUSourceClass.TrLoader1) |
    io.selectedFire(LocalMMUSourceClass.BScale)
  io.cLoadRefill := io.collisionMasked(0) & abRefillFire

  for (lane <- 0 until laneCount) {
    val grants = selectedBySource.map(_(lane))
    val selected = Wire(UInt(ownerWidth.W))
    selected := LocalMMUSourceClass.None.U
    for (source <- priorityOrder) {
      when(grants(source)) {
        selected := source.U
      }
    }

    // ParallelMux masks each request with its grant, including an all-zero result for an idle lane.
    val requests = io.candidates.map(_(lane).bits.request)
    io.llc(lane).bits := ParallelMux(grants, requests)
    io.selectedBank.foreach(_(lane) := Mux1H(grants, io.candidates.map(_(lane).bits.physicalInput)))
    io.llc(lane).valid := VecInit(grants).asUInt.orR
    io.selectedOwner(lane) := selected

    for (source <- 0 until LocalMMUSourceClass.Count) {
      val permit = if (framedAdmission)
        io.frameSpace.get && (!requests(source).UseAllocatedSourceID || io.allocPermit.get(lane))
      else io.llc(lane).ready
      io.candidates(source)(lane).ready := grants(source) && permit
    }

    assert(PopCount(grants) <= 1.U, s"LocalMMU LLC lane $lane granted multiple owners")
  }

  for (source <- 0 until LocalMMUSourceClass.Count) {
    XSPerfAccumulate(s"CUTE_LocalMMU_${LocalMMUSourceClass.names(source)}_offered",
      PopCount(io.candidates(source).map(_.valid)))
    XSPerfAccumulate(s"CUTE_LocalMMU_${LocalMMUSourceClass.names(source)}_issued",
      PopCount(io.candidates(source).map(_.fire)))
  }
  XSPerfAccumulate("CUTE_LocalMMU_CLoad_collision_masked", PopCount(io.collisionMasked(0)))
  XSPerfAccumulate("CUTE_LocalMMU_CStore_collision_masked", PopCount(io.collisionMasked(1)))
  XSPerfAccumulate("CUTE_LocalMMU_A_collision_masked", PopCount(io.collisionMasked(2)))
  XSPerfAccumulate("CUTE_LocalMMU_B_collision_masked", PopCount(io.collisionMasked(3)))
  XSPerfAccumulate("CUTE_LocalMMU_collision_reused_lane", PopCount(io.cLoadRefill))
}
