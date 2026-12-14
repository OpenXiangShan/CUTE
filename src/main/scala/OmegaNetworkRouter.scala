package cute

import chisel3._
import chisel3.util._

/**
  * Response bundle for omega network routing.
  * The bankId is stored in a configurable bit-range of sourceId.
  */
class RoutedResponse(val dataWidth: Int, val sourceIdWidth: Int) extends Bundle {
  val data = UInt(dataWidth.W)
  val sourceId = UInt(sourceIdWidth.W)
  val coherent = Bool()
}

private[cute] class OmegaResponseStageQueue(dataWidth: Int, sourceIdWidth: Int) extends Module {
  private class RouteHeader extends Bundle {
    val sourceId = UInt(sourceIdWidth.W)
    val coherent = Bool()
  }

  val io = IO(new QueueIO(new RoutedResponse(dataWidth, sourceIdWidth), 2))
  private val payload = Module(new MemoryHeadQueue(UInt(dataWidth.W), entries = 2)).io
  private val tailHeader = Reg(new RouteHeader)
  private val readPointer = RegInit(false.B)
  private val writePointer = RegInit(false.B)
  private val count = RegInit(0.U(2.W))
  private val routeHead = Reg(new RouteHeader)

  payload.enq.valid := io.enq.valid
  payload.enq.bits := io.enq.bits.data
  io.enq.ready := payload.enq.ready && count =/= 2.U
  payload.deq.ready := io.deq.ready
  io.deq.valid := payload.deq.valid
  io.deq.bits.data := payload.deq.bits
  io.deq.bits.sourceId := routeHead.sourceId
  io.deq.bits.coherent := routeHead.coherent
  io.count := count

  private val push = io.enq.fire
  private val pop = io.deq.fire
  private val promote = pop && count === 2.U
  private val direct = push && (readPointer === writePointer || pop)

  when(push) {
    when(readPointer =/= writePointer && !pop) {
      tailHeader.sourceId := io.enq.bits.sourceId
      tailHeader.coherent := io.enq.bits.coherent
    }
    writePointer := !writePointer
  }
  when(pop) { readPointer := !readPointer }
  when(promote) {
    routeHead := tailHeader
  }.elsewhen(direct) {
    routeHead.sourceId := io.enq.bits.sourceId
    routeHead.coherent := io.enq.bits.coherent
  }
  when(push =/= pop) {
    count := Mux(push, count + 1.U, count - 1.U)
  }

  assert(count <= 2.U)
  assert((readPointer ^ writePointer) === (count === 1.U))
  assert(payload.enq.ready === (count =/= 2.U))
  assert(payload.deq.valid === count.orR)
}

/** Fixed head with the non-flowing, non-pipelined Queue handshake. */
private[cute] class MemoryHeadQueue[T <: Data](
  gen: T,
  entries: Int = 2
) extends Module {
  require(entries >= 2)
  val io = IO(new QueueIO(gen, entries))
  val head = Reg(chiselTypeOf(io.enq.bits))
  val headValid = RegInit(false.B)
  io.deq.valid := headValid
  io.deq.bits := head

  val push = io.enq.fire
  val pop = io.deq.fire
  val holdHead = headValid && !pop
  val tail = if (entries == 2) {
    val spill = Reg(chiselTypeOf(io.enq.bits))
    val spillValid = RegInit(false.B)
    val port = Wire(Decoupled(chiselTypeOf(io.enq.bits)))
    port.valid := spillValid
    port.bits := spill
    io.enq.ready := !spillValid
    io.count := Cat(spillValid, headValid && !spillValid)

    val writeSpill = push && holdHead
    when(writeSpill) { spill := io.enq.bits }
    spillValid := (spillValid && !port.fire) || writeSpill
    port
  } else {
    val capacity = entries - 1
    val storage = Mem(capacity, chiselTypeOf(io.enq.bits))
    val enqueuePointer = RegInit(1.U(capacity.W))
    val dequeuePointer = RegInit(1.U(capacity.W))
    val tailCount = RegInit(0.U(log2Ceil(capacity + 1).W))
    val tailNonempty = RegInit(false.B)
    val tailSpace = RegInit(true.B)
    val port = Wire(Decoupled(chiselTypeOf(io.enq.bits)))
    port.valid := tailNonempty
    port.bits := Mux1H(dequeuePointer, VecInit((0 until capacity).map(storage(_))))
    io.enq.ready := tailSpace
    io.count := tailCount +& headValid.asUInt
    val writeTail = push && (holdHead || tailNonempty)
    when(writeTail) {
      for (slot <- 0 until capacity) {
        when(enqueuePointer(slot)) { storage(slot) := io.enq.bits }
      }
      if (capacity > 1) {
        enqueuePointer := Cat(enqueuePointer(capacity - 2, 0), enqueuePointer(capacity - 1))
      }
    }
    when(port.fire) {
      if (capacity > 1) {
        dequeuePointer := Cat(dequeuePointer(capacity - 2, 0), dequeuePointer(capacity - 1))
      }
    }
    when(writeTail =/= port.fire) {
      tailCount := Mux(writeTail, tailCount + 1.U, tailCount - 1.U)
      tailNonempty := writeTail || tailCount =/= 1.U
      tailSpace := !writeTail || tailCount =/= (capacity - 1).U
    }
    assert(tailNonempty === tailCount.orR)
    assert(tailSpace === (tailCount < capacity.U))
    assert(tailCount <= capacity.U)
    assert(PopCount(enqueuePointer) === 1.U)
    assert(PopCount(dequeuePointer) === 1.U)
    port
  }

  tail.ready := pop
  val promoteTail = tail.fire
  val writeHead = push && !holdHead && !tail.valid
  when(promoteTail || writeHead) {
    head := Mux(promoteTail, tail.bits, io.enq.bits)
  }
  headValid := holdHead || tail.valid || writeHead
  assert(!tail.valid || headValid)
  assert(!(tail.fire && writeHead))
}

class OmegaRouteToken(val laneCount: Int) extends Bundle {
  val valid = Bool()
  val destinationLane = UInt(log2Ceil(laneCount max 2).W)
  val origin = UInt(laneCount.W)
}

/** Shared topology equations used by both admission prediction and response routing. */
object OmegaTopology {
  def stageCount(laneCount: Int): Int = log2Ceil(laneCount)

  def perfectShuffle(index: Int, laneCount: Int): Int = {
    require(laneCount > 1)
    ((index << 1) & (laneCount - 1)) | (index >> (stageCount(laneCount) - 1))
  }

  def destinationLane(bankId: UInt, laneCount: Int, outputCount: Int, bankCount: Int): UInt = {
    val group = ResponseChannelHelper.groupIdOfBank(bankId, outputCount, bankCount)
    val laneStride = laneCount / outputCount
    if (laneStride == 1) group else (group << log2Ceil(laneStride))(log2Ceil(laneCount) - 1, 0)
  }

  def routeBit(destinationLane: UInt, laneCount: Int, stageIndex: Int): Bool = {
    destinationLane(stageCount(laneCount) - 1 - stageIndex)
  }

  /** Two deterministic routes conflict if they use the same input or share a switch output. */
  def routeConflicts(inputs: Seq[UInt], destinations: Seq[UInt], laneCount: Int): Vec[Vec[Bool]] = {
    require(inputs.size == destinations.size && isPow2(laneCount))
    val width = stageCount(laneCount)
    val outputs = inputs.zip(destinations).map { case (input, destination) =>
      var position = input
      (0 until width).map { stage =>
        val output = (position & ((laneCount - 1) ^ 1).U) | routeBit(destination, laneCount, stage)
        position = if (width == 1) output else Cat(output(width - 2, 0), output(width - 1))
        output
      }
    }
    val conflicts = Wire(Vec(inputs.size, Vec(inputs.size, Bool())))
    for (i <- inputs.indices) {
      conflicts(i)(i) := false.B
      for (j <- 0 until i) {
        val sharedOutput = outputs(i).zip(outputs(j)).map { case (a, b) => a === b }
          .reduceOption(_ || _).getOrElse(false.B)
        val conflict = inputs(i) === inputs(j) ||
          (inputs(i) < laneCount.U && inputs(j) < laneCount.U && sharedOutput)
        conflicts(i)(j) := conflict
        conflicts(j)(i) := conflict
      }
    }
    conflicts
  }

  /**
    * Predict the origins accepted by an Omega fabric when every exposed output is ready.
    * Tokens are removed at the exact stage where the router's static switch arbitration
    * would reject them, so a loser can never reappear at a later stage.
    */
  def survivorMask(valid: Seq[Bool], destinationLanes: Seq[UInt]): UInt = {
    require(valid.nonEmpty && isPow2(valid.size))
    require(valid.size == destinationLanes.size)
    val laneCount = valid.size
    if (laneCount == 1) {
      valid.head.asUInt
    } else {
      val stages = Seq.fill(stageCount(laneCount) + 1)(Wire(Vec(laneCount, new OmegaRouteToken(laneCount))))
      for (lane <- 0 until laneCount) {
        stages.head(lane).valid := valid(lane)
        stages.head(lane).destinationLane := destinationLanes(lane)
        stages.head(lane).origin := UIntToOH(lane.U, laneCount)
      }

      for (stage <- 0 until stageCount(laneCount)) {
        for (switch <- 0 until laneCount / 2) {
          val topIndex = switch * 2
          val bottomIndex = topIndex + 1
          val top = stages(stage)(topIndex)
          val bottom = stages(stage)(bottomIndex)
          val topSelect = routeBit(top.destinationLane, laneCount, stage)
          val bottomSelect = routeBit(bottom.destinationLane, laneCount, stage)
          val topWinsOut0 = top.valid && !topSelect
          val bottomWinsOut0 = bottom.valid && !bottomSelect && !topWinsOut0
          val bottomWinsOut1 = bottom.valid && bottomSelect
          val topWinsOut1 = top.valid && topSelect && !bottomWinsOut1
          val out0 = Wire(new OmegaRouteToken(laneCount))
          val out1 = Wire(new OmegaRouteToken(laneCount))

          out0 := Mux(topWinsOut0, top, bottom)
          out0.valid := topWinsOut0 || bottomWinsOut0
          out1 := Mux(bottomWinsOut1, bottom, top)
          out1.valid := bottomWinsOut1 || topWinsOut1

          val out0Index = if (stage == stageCount(laneCount) - 1) topIndex else perfectShuffle(topIndex, laneCount)
          val out1Index = if (stage == stageCount(laneCount) - 1) bottomIndex else perfectShuffle(bottomIndex, laneCount)
          stages(stage + 1)(out0Index) := out0
          stages(stage + 1)(out1Index) := out1
        }
      }

      stages.last.map(token => Mux(token.valid, token.origin, 0.U)).reduce(_ | _)
    }
  }

  /**
    * Admit routes in physical-input order without allowing a newcomer to
    * displace an already reserved route.  The returned bits retain physical
    * input identity, just like [[survivorMask]].
    */
  def incrementalCompatibleMask(
    valid: Seq[Bool],
    destinationLanes: Seq[UInt],
    reserved: Seq[Bool]
  ): UInt = {
    require(valid.nonEmpty && isPow2(valid.size))
    require(valid.size == destinationLanes.size)
    require(valid.size == reserved.size)

    var accepted = reserved
    for (physicalInput <- valid.indices) {
      val newcomer = valid(physicalInput) && !reserved(physicalInput)
      val tentative = accepted.updated(
        physicalInput,
        accepted(physicalInput) || newcomer
      )
      val tentativeSurvivors = survivorMask(tentative, destinationLanes)
      val preservesAccepted = accepted.zipWithIndex.map { case (route, input) =>
        !route || tentativeSurvivors(input)
      }.reduce(_ && _)
      val acceptNewcomer = newcomer &&
        tentativeSurvivors(physicalInput) && preservesAccepted
      accepted = accepted.updated(
        physicalInput,
        accepted(physicalInput) || acceptNewcomer
      )
    }
    VecInit(accepted).asUInt
  }
}

object VerilogNameHelper {
  def sanitize(raw: String): String = {
    val cleaned = raw.replaceAll("[^A-Za-z0-9_]", "_")
    if (cleaned.isEmpty || !cleaned.head.isLetter) s"CUTE_$cleaned" else cleaned
  }
}

/**
  * A single 2x2 switch for the omega network.
  *
  * Each input is routed to either the top output (out(0)) or bottom output (out(1))
  * based on its `sel` bit.  If both inputs target the same output, in0 wins and
  * in1 is back-pressured.
  */
class OmegaSwitch[T <: Data](gen: T, holdStalledOutput: Boolean = false) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Vec(2, Decoupled(gen)))
    val out = Vec(2, Decoupled(gen))
    val sel = Input(Vec(2, Bool())) // false -> out(0), true -> out(1)
    val blockedByConflict = Output(Vec(2, Bool()))
  })

  val grants = Wire(Vec(2, Vec(2, Bool())))
  for (port <- 0 until 2) {
    val other = 1 - port
    val preferredRequest = io.in(port).valid && io.sel(port) === port.U
    val otherRequest = io.in(other).valid && io.sel(other) === port.U
    val out = io.out(port)
    val prefer = if (holdStalledOutput) {
      val locked = RegInit(false.B)
      val lockedPreferred = Reg(Bool())
      val select = Mux(locked, lockedPreferred, preferredRequest)
      locked := out.valid && !out.ready
      when(out.valid && !out.ready) { lockedPreferred := select }
      when(locked) {
        assert(Mux(lockedPreferred, preferredRequest, otherRequest))
      }
      select
    } else {
      preferredRequest
    }

    grants(port)(port) := preferredRequest && prefer
    grants(port)(other) := otherRequest && !prefer
    out.valid := preferredRequest || otherRequest
    out.bits := Mux(prefer, io.in(port).bits, io.in(other).bits)
  }

  for (input <- 0 until 2) {
    io.in(input).ready := (grants(0)(input) && io.out(0).ready) ||
      (grants(1)(input) && io.out(1).ready)
    io.blockedByConflict(input) := io.in(input).valid && !(grants(0)(input) || grants(1)(input))
  }
}

/**
  * Omega-network based response router.
  *
  * Routes responses from LLC channels to MemoryLoader channels based on the
  * bankId embedded in a configurable bit-range of sourceId.
  *
  * @param n             Number of channels (must be power of 2)
  * @param dataWidth     Width of response data
  * @param sourceIdWidth Width of sourceId
  * @param bankIdWidth   Width of the bankId field within sourceId
  * @param bankIdOffset  Bit offset of the bankId field within sourceId (LSB position)
  * @param debugEnable   When true, enables cycle-by-cycle printf logs
  */
class OmegaResponseRouter(
  val n: Int,
  val dataWidth: Int,
  val sourceIdWidth: Int,
  val bankIdWidth: Int,
  val bankIdOffset: Int = 0,
  val outCount: Int = -1,
  val bankCount: Int = -1,
  val debugEnable: Boolean = false,
  val contextName: String = "Generic",
  val identityFriendlyInput: Boolean = false,
  val narrowControl: Boolean = false
) extends Module {
  private val outputCount = if (outCount == -1) n else outCount
  private val totalBanks = if (bankCount == -1) n else bankCount
  private val nameContext = VerilogNameHelper.sanitize(contextName)

  override def desiredName: String = s"OmegaResponseRouter_${nameContext}_${n}to${outputCount}_banks${totalBanks}"

  require(isPow2(n) && n >= 1, s"input channel count ($n) must be a power of 2 and >= 1")
  require(isPow2(outputCount) && outputCount >= 1, s"output channel count ($outputCount) must be a power of 2 and >= 1")
  require(isPow2(totalBanks) && totalBanks >= 1, s"bankCount ($totalBanks) must be a power of 2 and >= 1")
  require(totalBanks >= outputCount, s"bankCount ($totalBanks) must be >= outputCount ($outputCount)")
  require(totalBanks % outputCount == 0, s"bankCount ($totalBanks) must be divisible by outputCount ($outputCount)")
  require(bankIdWidth >= log2Ceil(totalBanks),
    s"bankIdWidth ($bankIdWidth) must be >= log2(bankCount) (${log2Ceil(totalBanks)}) to address all $totalBanks banks")
  require(bankIdOffset >= 0, s"bankIdOffset ($bankIdOffset) must be >= 0")
  require(bankIdOffset + bankIdWidth <= sourceIdWidth,
    s"bankId field [$bankIdOffset + $bankIdWidth - 1 : $bankIdOffset] exceeds sourceIdWidth ($sourceIdWidth)")

  private val outputIdxWidth = log2Ceil(outputCount max 2)
  private val bankIdxWidth = log2Ceil(totalBanks max 2)
  private val stageCount = log2Ceil(n)
  private val networkIdxWidth = log2Ceil(n max 2)
  private val laneStride = n / outputCount
  private val laneOffsetWidth = log2Ceil(laneStride)
  private val exposedOutputLanes = (0 until outputCount).map(_ * laneStride).toSet

  require(outputCount <= n, s"output channel count ($outputCount) must be <= input channel count ($n)")
  require(n % outputCount == 0, s"input channel count ($n) must be divisible by output channel count ($outputCount)")
  // The optional input permutation only optimizes the full 8x8 topology.
  // Other geometries retain the ordinary backpressured Omega fabric.
  private val useIdentityFriendlyInput = identityFriendlyInput &&
    n == 8 && outputCount == n && totalBanks == n
  require(!narrowControl || (n == 8 && outputCount == n && totalBanks == n))

  val io = IO(new Bundle {
    val timeStamp = Input(UInt(64.W))
    val in = Flipped(Vec(n, Decoupled(new RoutedResponse(dataWidth, sourceIdWidth))))
    val out = Vec(outputCount, Decoupled(new RoutedResponse(dataWidth, sourceIdWidth)))
    // Topology-only rejection with all outputs assumed ready. Downstream
    // backpressure is intentionally excluded from this mask.
    val blockedByOmega = Output(UInt(n.W))
  })

  /** Local log helper with unified timestamp format. */
  private def log(msg: => Printable): Unit = {
    if (debugEnable) printf(cf"[T${io.timeStamp}][OmegaRouter] " + msg + "\n")
  }

  /** Extract bankId from the configured bit-range of sourceId. */
  def extractBankId(sourceId: UInt): UInt = {
    if (bankIdWidth > 0) {
      sourceId(bankIdOffset + bankIdWidth - 1, bankIdOffset)
    } else {
      0.U(1.W)
    }
  }

  /** Normalize bankId width before group mapping. */
  def normalizedBankId(sourceId: UInt): UInt = {
    if (bankIdxWidth == 0) {
      0.U(1.W)
    } else {
      extractBankId(sourceId)(bankIdxWidth - 1, 0)
    }
  }

  /** Route to per-bank output for 8-channel mode, or to contiguous group output for 2/4-channel mode. */
  def destinationOf(sourceId: UInt): UInt = {
    val bankId = normalizedBankId(sourceId)
    if (outputCount == totalBanks) {
      bankId(outputIdxWidth - 1, 0)
    } else {
      ResponseChannelHelper.groupIdOfBank(bankId, outputCount, totalBanks)
    }
  }

  /** Left-align the exposed output group into the internal n-lane omega fabric. */
  def destinationLaneOf(sourceId: UInt): UInt = {
    val destination = destinationOf(sourceId)
    if (laneOffsetWidth == 0) {
      destination
    } else {
      (destination << laneOffsetWidth)(networkIdxWidth - 1, 0)
    }
  }

  private def routeBit(sourceId: UInt, stageIdx: Int): Bool =
    OmegaTopology.routeBit(destinationLaneOf(sourceId), n, stageIdx)

  val inDest = Wire(Vec(n, UInt(outputIdxWidth.W)))
  for (i <- 0 until n) {
    inDest(i) := destinationOf(io.in(i).bits.sourceId)
    when(io.in(i).valid) {
      val bid = normalizedBankId(io.in(i).bits.sourceId)
      log(cf"in[$i] valid bankId=$bid dest=${inDest(i)} sourceId=0x${io.in(i).bits.sourceId}%x")
    }
  }

  private val physicalValid = io.in.map(_.valid)
  private val physicalDest = io.in.map(in => destinationLaneOf(in.bits.sourceId))
  private val idealSurvivors = if (n == 1) {
    physicalValid.head.asUInt
  } else if (useIdentityFriendlyInput) {
    val physicalAtInternal = physicalValid.indices.sortBy(OmegaTopology.perfectShuffle(_, n))
    val internalSurvivors = OmegaTopology.survivorMask(
      physicalAtInternal.map(physicalValid),
      physicalAtInternal.map(physicalDest)
    )
    VecInit(physicalValid.indices.map { physical =>
      internalSurvivors(OmegaTopology.perfectShuffle(physical, n))
    }).asUInt
  } else {
    OmegaTopology.survivorMask(physicalValid, physicalDest)
  }
  if (!narrowControl) io.blockedByOmega := VecInit(physicalValid).asUInt & ~idealSurvivors

  if (n == 1) {
    io.out(0).valid := io.in(0).valid
    io.out(0).bits := io.in(0).bits
    io.in(0).ready := io.out(0).ready
  } else if (narrowControl) {
    val switches = Seq.fill(stageCount, n / 2) {
      Module(new OmegaSwitch(new RoutedResponse(dataWidth, sourceIdWidth), holdStalledOutput = true))
    }
    val cuts = Seq.tabulate(stageCount - 1, n) { (stage, lane) =>
      Module(new OmegaResponseStageQueue(dataWidth, sourceIdWidth))
        .suggestName(s"stage${stage + 1}_lane${lane}_queue")
    }

    val firstBlocked = Wire(Vec(n, Bool()))
    for (i <- 0 until n) {
      val internal = if (useIdentityFriendlyInput) OmegaTopology.perfectShuffle(i, n) else i
      val first = switches.head(internal / 2)
      first.io.in(internal % 2) <> io.in(i)
      first.io.sel(internal % 2) := OmegaTopology.routeBit(physicalDest(i), n, 0)
      firstBlocked(i) := first.io.blockedByConflict(internal % 2)
    }
    io.blockedByOmega := firstBlocked.asUInt
    for (stage <- 0 until stageCount) {
      val outputs = switches(stage).flatMap(_.io.out)
      for (i <- 0 until n) {
        if (stage > 0) {
          val head = cuts(stage - 1)(i).io.deq
          switches(stage)(i / 2).io.in(i % 2) <> head
          switches(stage)(i / 2).io.sel(i % 2) := routeBit(head.bits.sourceId, stage)
        }
        if (stage < stageCount - 1) {
          cuts(stage)(OmegaTopology.perfectShuffle(i, n)).io.enq <> outputs(i)
        } else {
          io.out(i) <> outputs(i)
        }
      }
      val inputs = if (stage == 0) io.in.toSeq else cuts(stage - 1).map(_.io.deq)
      assert(PopCount(inputs.map(_.fire)) === PopCount(outputs.map(_.fire)))
    }
  } else {
    val fabric = Seq.fill(stageCount + 1)(Wire(Vec(n, Decoupled(new RoutedResponse(dataWidth, sourceIdWidth)))))

    for (i <- 0 until n) {
      val internalInput = if (useIdentityFriendlyInput) {
        OmegaTopology.perfectShuffle(i, n)
      } else {
        i
      }
      fabric.head(internalInput).valid := io.in(i).valid
      fabric.head(internalInput).bits := io.in(i).bits
      io.in(i).ready := fabric.head(internalInput).ready
    }

    for (stageIdx <- 0 until stageCount) {
      for (switchIdx <- 0 until (n / 2)) {
        val switch = Module(new OmegaSwitch(new RoutedResponse(dataWidth, sourceIdWidth)))
        val topIn = switchIdx * 2
        val bottomIn = topIn + 1

        switch.io.in(0) <> fabric(stageIdx)(topIn)
        switch.io.in(1) <> fabric(stageIdx)(bottomIn)
        switch.io.sel(0) := routeBit(fabric(stageIdx)(topIn).bits.sourceId, stageIdx)
        switch.io.sel(1) := routeBit(fabric(stageIdx)(bottomIn).bits.sourceId, stageIdx)

        when(fabric(stageIdx)(topIn).valid && fabric(stageIdx)(bottomIn).valid &&
          switch.io.sel(0) === switch.io.sel(1)) {
          log(cf"stage[$stageIdx].switch[$switchIdx] conflict sel=${switch.io.sel(0)}")
        }

        for (port <- 0 until 2) {
          val switchOut = topIn + port
          val nextIdx = if (stageIdx == stageCount - 1) switchOut else OmegaTopology.perfectShuffle(switchOut, n)
          fabric(stageIdx + 1)(nextIdx) <> switch.io.out(port)
        }
      }
    }

    for (outIdx <- 0 until outputCount) {
      val laneIdx = outIdx * laneStride
      io.out(outIdx).valid := fabric.last(laneIdx).valid
      io.out(outIdx).bits := fabric.last(laneIdx).bits
      fabric.last(laneIdx).ready := io.out(outIdx).ready
    }

    for (laneIdx <- 0 until n if !exposedOutputLanes.contains(laneIdx)) {
      fabric.last(laneIdx).ready := true.B
      assert(!fabric.last(laneIdx).valid, s"OmegaResponseRouter routed a response to unused output $laneIdx")
    }
  }

  for (outIdx <- 0 until outputCount) {
    when(io.out(outIdx).valid) {
      val bid = normalizedBankId(io.out(outIdx).bits.sourceId)
      log(cf"out[$outIdx] valid bankId=$bid sourceId=0x${io.out(outIdx).bits.sourceId}%x ready=${io.out(outIdx).ready}")
    }
  }
}
