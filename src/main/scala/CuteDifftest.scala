package cute

import chisel3._
import difftest.{DiffAmuWritebackEvent, DiffAmuHashEvent, DifftestBundle, DifftestModule}
import difftest.common.DifftestWiring
import difftest.matrix.MatrixWritebackBatch
import difftest.util.MatrixHash
import freechips.rocketchip.util.{AsyncQueueParams, AsyncQueueSink, AsyncQueueSource}
import org.chipsalliance.cde.config.{Field, Parameters}

/** Difftest event transport for a CUTE clock domain that may be asynchronous to the core. */
object CuteDifftest {
  private def clockName(tag: String): String = s"${tag}_difftest_clock"
  private def resetName(tag: String): String = s"${tag}_difftest_reset"

  def publishSinkClock(tag: String, clock: Clock, reset: Bool): Unit = {
    DifftestWiring.addSource(clock, clockName(tag))
    DifftestWiring.addSource(reset, resetName(tag))
  }

  def apply[T <: DifftestBundle](
    gen: T,
    dontCare: Boolean = false,
    delay: Int = 0
  )(implicit p: Parameters): T = {
    p(CuteParamsKey).DifftestAsyncClockName match {
      case None => DifftestModule(gen, dontCare = dontCare, delay = delay)
      case Some(tag) =>
        val event = Wire(gen)
        if (dontCare) {
          event := DontCare
          event.bits.getValidOption.foreach(_ := false.B)
        }

        val sinkClock = Wire(Clock())
        val sinkReset = Wire(Bool())
        DifftestWiring.addSink(sinkClock, clockName(tag))
        DifftestWiring.addSink(sinkReset, resetName(tag))

        val params = AsyncQueueParams(depth = 64, sync = 3, safe = true)
        val source = Module(new AsyncQueueSource(chiselTypeOf(event), params))
        val sink = withClockAndReset(sinkClock, sinkReset.asAsyncReset) {
          Module(new AsyncQueueSink(chiselTypeOf(event), params))
        }
        source.io.async <> sink.io.async
        val eventValid = event.bits.getValidOption.getOrElse(
          throw new IllegalArgumentException(s"${gen.desiredModuleName} must provide a valid field for CDC transport")
        )
        source.io.enq.valid := eventValid
        source.io.enq.bits := event
        assert(!eventValid || source.io.enq.ready, "CUTE Difftest CDC queue overflow")

        sink.io.deq.ready := true.B
        val gatewayEvent = withClockAndReset(sinkClock, sinkReset.asAsyncReset) {
          DifftestModule(gen, dontCare = false, delay = delay)
        }
        gatewayEvent := sink.io.deq.bits
        gatewayEvent.bits.getValidOption.get := sink.io.deq.valid
        event
    }
  }

  def applyVec[T <: DifftestBundle](
    gens: Seq[T],
    dontCare: Boolean = false,
    delay: Int = 0
  )(implicit p: Parameters): Seq[T] = {
    gens.map(gen => apply(gen, dontCare = dontCare, delay = delay))
  }

  def matrixHash(
    banks: Int,
    bankBytes: Int,
    regBytes: Int,
    rowBytes: Int
  )(implicit p: Parameters): DiffAmuWritebackEvent =
    matrixHash(banks, bankBytes, regBytes, rowBytes, ports = 1).head

  def matrixHash(
    banks: Int,
    bankBytes: Int,
    regBytes: Int,
    rowBytes: Int,
    ports: Int
  )(implicit p: Parameters): Vec[DiffAmuWritebackEvent] = {
    val module = Module(new MatrixHash(banks, bankBytes, regBytes, rowBytes, ports))
    val writes = Wire(chiselTypeOf(module.io.in))
    module.io.in := writes
    // Combine concurrent writes in the accelerator domain, then transport
    // only the instruction's compact completion event across the clock boundary.
    apply(new DiffAmuHashEvent) := module.io.out
    writes
  }
}

/** Matrix-register write probe configuration resolved before hardware generation. */
object MatrixRegWriteProbes {
  private case object ProbeParamsKey extends Field[ProbeParams]

  case class MatrixRegWriteProbe(
    useHash: Boolean,
    banks: CuteParams => Int,
    bankBytes: CuteParams => Int,
    regBytes: CuteParams => Int,
    rowBytes: CuteParams => Int
  )

  case class Params(
    aLoad: MatrixRegWriteProbe = abLoadHash,
    bLoad: MatrixRegWriteProbe = abLoadHash,
    cLoad: MatrixRegWriteProbe = cLoadHash,
    mma: MatrixRegWriteProbe = MatrixRegWriteProbes.mma
  )(implicit p: Parameters) {
    private val probes = Seq(aLoad, bLoad, cLoad, mma)
    val writebackWordsPerBank: Int = maxWritebackWordsPerBank(probes)
    val writebackHasMask: Boolean = Seq(aLoad, bLoad, cLoad).exists(probe => !probe.useHash)

    def parameters(description: MatrixRegWriteProbe): Parameters = {
      require(probes.contains(description), "Matrix write probe must belong to this configuration")
      if (!p(CuteParamsKey).EnableDifftest) p
      else {
        val params = ProbeParams(description, writebackWordsPerBank, writebackHasMask, maxWritebackAddrBits(probes))
        // Forward queries directly: XSAI may supply a frozen Parameters cache.
        Parameters((_, _, _) => {
          case ProbeParamsKey => params
          case key: Field[_] if p.lift(key).isDefined => p(key)
        })
      }
    }
  }

  private case class ProbeParams(
    description: MatrixRegWriteProbe,
    writebackWordsPerBank: Int,
    writebackHasMask: Boolean,
    writebackAddrBits: Int
  ) {
    def genWriteProbes(ports: Int)(implicit p: Parameters): Seq[DiffAmuWritebackEvent] = {
      require(ports > 0, "Matrix probes require at least one port")
      val params = p(CuteParamsKey)
      if (description.useHash) {
        CuteDifftest.matrixHash(description.banks(params), description.bankBytes(params),
          description.regBytes(params), description.rowBytes(params), ports).toSeq
      } else {
        Seq.fill(ports) {
          val banks = description.banks(params)
          if (writebackHasMask) {
            CuteDifftest(new DiffAmuWritebackEvent(banks, writebackWordsPerBank, addrBits = writebackAddrBits), dontCare = true)
          } else {
            // Keep the local write probe masked; compact only the transported event.
            val writes = Wire(new DiffAmuWritebackEvent(banks, writebackWordsPerBank, addrBits = writebackAddrBits))
            writes := DontCare
            writes.valid := false.B
            val event = Wire(new DiffAmuWritebackEvent(banks, writebackWordsPerBank, hasMask = false, addrBits = writebackAddrBits))
            event.elements.foreach { case (name, field) => field := writes.elements(name) }
            if (ports == 1 && params.DifftestAsyncClockName.isEmpty) {
              val (block, finish) = MatrixWritebackBatch(event)
              CuteDifftest(chiselTypeOf(block)) := block
              CuteDifftest(chiselTypeOf(finish)) := finish
            } else {
              CuteDifftest(chiselTypeOf(event)) := event
            }
            val fullMask = ((BigInt(1) << description.bankBytes(params)) - 1).U
            for (bank <- 0 until banks) {
              when(writes.valid && writes.bankValid(bank)) {
                assert(writes.bankMask.get(bank) === fullMask, "Unmasked matrix writeback requires a full bank mask")
              }
            }
            writes
          }
        }
      }
    }
  }

  def genWriteProbes(default: MatrixRegWriteProbe, ports: Int = 1)
    (implicit p: Parameters): Seq[DiffAmuWritebackEvent] = {
    require(p(CuteParamsKey).EnableDifftest, "Matrix write probes require DiffTest")
    val params = p.lift(ProbeParamsKey).getOrElse {
      // A standalone producer derives its width from its own description.
      ProbeParams(default, maxWritebackWordsPerBank(Seq(default)), writebackHasMask = true, writebackAddrBits = maxWritebackAddrBits(Seq(default)))
    }
    val writes = params.genWriteProbes(ports)
    writes.foreach(_.halfMask.foreach(_.foreach(_ := 0.U)))
    writes
  }

  // Raw producers sharing a transported event must agree on its schema.
  // Keep the original 8 bits for bank depths up to 256.
  private def maxWritebackAddrBits(probes: Seq[MatrixRegWriteProbe])(implicit p: Parameters): Int = {
    val params = p(CuteParamsKey)
    probes.filterNot(_.useHash).foldLeft(8) { (bits, probe) =>
      bits max chisel3.util.log2Ceil(probe.regBytes(params) / (probe.banks(params) * probe.bankBytes(params)))
    }
  }

  private def maxWritebackWordsPerBank(probes: Seq[MatrixRegWriteProbe])(implicit p: Parameters): Int = {
    val params = p(CuteParamsKey)
    if (!params.EnableDifftest) 0
    else {
      val writes = probes.filterNot(_.useHash)
      require(writes.map(_.banks(params)).distinct.size <= 1, "Writeback probes must share a bank count")
      val wordBits = writebackWordBits
      val widths = writes.map(_.bankBytes(params) * 8)
      require(widths.forall(bits => bits > 0 && bits % wordBits == 0),
        s"Writeback bank width must be positive and $wordBits-bit aligned")
      (widths :+ 0).max / wordBits
    }
  }

  val abLoadHash: MatrixRegWriteProbe = MatrixRegWriteProbe(
    useHash = true,
    banks = _.TrMatrixRegNBanks,
    bankBytes = _.TrMatrixRegEntryByteSize,
    regBytes = _.TrMatrixRegSize,
    rowBytes = _.Tensor_K
  )
  val cLoadHash: MatrixRegWriteProbe = MatrixRegWriteProbe(
    useHash = true,
    banks = _.AccMatrixRegNBanks,
    bankBytes = _.AccMatrixRegEntryByteSize,
    regBytes = _.AccMatrixRegSize,
    rowBytes = params => params.Tensor_MN * params.ResultWidthByte
  )
  val abLoadNoHash: MatrixRegWriteProbe = abLoadHash.copy(useHash = false)
  val cLoadNoHash: MatrixRegWriteProbe = cLoadHash.copy(useHash = false)
  val mma: MatrixRegWriteProbe = cLoadHash.copy(useHash = false)

  def writebackWordBits: Int = (new DiffAmuWritebackEvent).data.head.getWidth
}

/** CRC32C of accepted logical TR lines. This observer never stores matrix data.
  * XOR linearity permits separate contributions from both halves of a packed
  * byte, even when two e4 transpose responses arrive in different cycles.
  */
private[cute] class TrLineHash(rows: Int, rowBytes: Int, lanes: Int, beatBytes: Int = 64) extends Module {
  import chisel3.util._
  private val size = rows * rowBytes
  val io = IO(new Bundle {
    val writes = Input(Vec(lanes, Valid(new TrLineWrite(rows, rowBytes, beatBytes))))
    val memoryRows = Input(UInt(log2Ceil((rows max (2 * rowBytes)) + 1).W))
    val finish = Input(Bool())
    val checksum = Output(UInt(32.W))
    val count = Output(UInt(32.W))
    val valid = Output(Bool())
  })

  // The architectural stream has nine bits per byte (MatrixHash / NEMU).
  private val ones = (BigInt(1) << 32) - 1
  private val polynomial = BigInt("11edc6f41", 16)
  private def shift(x: BigInt): BigInt =
    if (x.testBit(31)) (x << 1) ^ polynomial else x << 1
  private val powers = Iterator.iterate(BigInt(1))(shift).take(size * 9 + 33).toVector
  private val initial = (0 until size * 9).foldLeft(ones)((x, _) => shift(x))

  // Each output bit is the parity of a constant subset of the input bits.
  private def linear(data: UInt, weights: IndexedSeq[BigInt]): UInt = {
    require(data.getWidth == weights.length)
    VecInit((0 until 32).map { bit =>
      val mask = weights.indices.foldLeft(BigInt(0))((a, i) =>
        if (weights(i).testBit(bit)) a.setBit(i) else a)
      (data & mask.U(data.getWidth.W)).xorR
    }).asUInt
  }
  private def fragment(symbols: UInt, n: Int)(offset: Int => Int): UInt =
    linear(symbols, (0 until 9 * n).map(i => powers(32 + offset(i / 9) * 9 + i % 9)))

  private def multiply(a: UInt, b: UInt): UInt = {
    val product = (0 until 32).map(i => Mux(b(i), (a << i).pad(63), 0.U(63.W))).reduce(_ ^ _)
    val fixedProduct = Wire(UInt(63.W))
    fixedProduct := product
    linear(fixedProduct, powers.take(63))
  }

  private val contributions = io.writes.map { w =>
    val line = w.bits
    val pos = line.position
    val packedColumn = pos.transpose && pos.sew === Bundles.MSew.e4
    val high = pos.column(0)
    val oddLast = io.memoryRows(0) && pos.column === io.memoryRows - 1.U
    val nibbles = line.data.asTypeOf(Vec(2 * beatBytes, UInt(4.W)))
    val bytes = line.data.asTypeOf(Vec(beatBytes, UInt(8.W)))
    val symbols = VecInit((0 until beatBytes).map { i =>
      Mux(!line.mask(i * 2), 0.U(9.W),
        Mux(line.mask(i * 2 + 1), Cat(true.B, bytes(i)), Cat(1.U(5.W), nibbles(i * 2))))
    }).asUInt
    val halves = VecInit((0 until 2 * beatBytes).map { i =>
      val data = nibbles(i)
      // Only the low-column response supplies the full-byte validity bit.
      // For an odd final column use the architectural low-only symbol instead.
      Mux(!line.mask(i), 0.U(9.W), Mux(high, Cat(0.U(1.W), data, 0.U(4.W)),
        Mux(oddLast, Cat(1.U(5.W), data), Cat("b10000".U(5.W), data))))
    }).asUInt
    val packedCRC = fragment(halves, 2 * beatBytes)(i => i * rowBytes)
    val vertical = TrElementWidth.select(pos.sew) { e =>
      if (e == 4) packedCRC else fragment(symbols, beatBytes)(i => (i / (e / 8)) * rowBytes + i % (e / 8))
    }
    val local = Mux(pos.transpose, vertical, fragment(symbols, beatBytes)(i => i))
    val byRow = VecInit((0 until rows).map(r => powers(r * rowBytes * 9).U(32.W)))(pos.row)
    val byColumn = VecInit((0 until rowBytes).map(c => powers(c * 9).U(32.W)))(pos.column >> 1)
    val count = Mux(packedColumn, Mux(high, 0.U, PopCount(line.mask)),
      PopCount((0 until beatBytes).map(i => line.mask(2 * i))))
    val valid = RegNext(w.valid, false.B)
    val shifted = multiply(RegNext(multiply(local, byColumn)), RegNext(byRow))
    (Mux(valid, shifted, 0.U), Mux(valid, RegNext(count), 0.U))
  }
  private val acc = RegInit(0.U(32.W))
  private val byteCount = RegInit(0.U(32.W))
  private val hash = acc ^ contributions.map(_._1).reduce(_ ^ _)
  private val count = byteCount + contributions.map(_._2).reduce(_ +& _)
  private val closing = RegNext(io.finish, false.B)
  acc := Mux(closing, 0.U, hash)
  byteCount := Mux(closing, 0.U, count)
  io.valid := RegNext(closing, false.B)
  io.checksum := RegEnable(Reverse(hash ^ initial.U(32.W)) ^ ones.U, closing)
  io.count := RegEnable(count, closing)
}
