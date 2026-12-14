package cute

import chisel3._
import chisel3.util._

/** Modular address arithmetic with local carry propagation. */
private[cute] object MemoryAddressAdd {
    private val blockWidth = 8

    private def brentKungPrefix(generates: Seq[Bool], propagates: Seq[Bool]): (Seq[Bool], Seq[Bool]) = {
        require(generates.nonEmpty && generates.size == propagates.size)
        val prefixSize = 1 << log2Ceil(generates.size)
        var prefixG = generates.padTo(prefixSize, false.B)
        var prefixP = propagates.padTo(prefixSize, true.B)
        var distance = 1
        while (distance < prefixSize) {
            prefixG = prefixG.indices.map { current =>
                if (current % (2 * distance) == 2 * distance - 1)
                    prefixG(current) | (prefixP(current) & prefixG(current - distance))
                else prefixG(current)
            }
            prefixP = prefixP.indices.map { current =>
                if (current % (2 * distance) == 2 * distance - 1)
                    prefixP(current) & prefixP(current - distance)
                else prefixP(current)
            }
            distance *= 2
        }
        distance = prefixSize / 4
        while (distance >= 1) {
            val oldG = prefixG
            val oldP = prefixP
            prefixG = prefixG.indices.map { current =>
                if (current >= 3 * distance - 1 && (current + 1) % (2 * distance) == distance)
                    oldG(current) | (oldP(current) & oldG(current - distance))
                else oldG(current)
            }
            prefixP = prefixP.indices.map { current =>
                if (current >= 3 * distance - 1 && (current + 1) % (2 * distance) == distance)
                    oldP(current) & oldP(current - distance)
                else oldP(current)
            }
            distance /= 2
        }
        (prefixG.take(generates.size), prefixP.take(generates.size))
    }

    private[cute] def sumPartialProducts(products: Seq[UInt], width: Int): UInt = {
        val (sum, carry) = compressPartialProducts(products, width)
        apply(sum, carry)
    }

    private[cute] def compressPartialProducts(products: Seq[UInt], width: Int): (UInt, UInt) = {
        require(products.size >= 2 && width > 0)
        var terms = products.map(_.pad(width))
        while (terms.size > 2) {
            val reduced = scala.collection.mutable.ArrayBuffer.empty[UInt]
            terms.grouped(3).foreach {
                case Seq(a, b, c) =>
                    reduced += (a ^ b ^ c)
                    reduced += (((a & b) | (a & c) | (b & c)) << 1)(width - 1, 0)
                case remaining => reduced ++= remaining
            }
            terms = reduced.toSeq
        }
        (terms(0), terms(1))
    }

    def apply(x: UInt, y: UInt, nativeCarry: Boolean = false, carryIn: Bool = false.B): UInt = {
        val width = x.getWidth
        require(width > 0)
        val rhs = y.pad(width)
        if (nativeCarry) {
            (x + rhs + carryIn.asUInt)(width - 1, 0)
        } else {
            val blockCount = (width + blockWidth - 1) / blockWidth
            val groupGenerate = Wire(Vec(blockCount, Bool()))
            val groupPropagate = Wire(Vec(blockCount, Bool()))
            val localPropagates = scala.collection.mutable.ArrayBuffer.empty[Seq[Bool]]
            val localPrefixGenerate = scala.collection.mutable.ArrayBuffer.empty[Seq[Bool]]
            val localPrefixPropagate = scala.collection.mutable.ArrayBuffer.empty[Seq[Bool]]

            for (block <- 0 until blockCount) {
                val low = block * blockWidth
                val bits = (width - low) min blockWidth
                val left = x((low + bits - 1), low)
                val right = rhs((low + bits - 1), low)
                val bitGenerate = (0 until bits).map(index => left(index) & right(index))
                val bitPropagate = (0 until bits).map(index => left(index) ^ right(index))
                val (bitPrefixG, bitPrefixP) = brentKungPrefix(bitGenerate, bitPropagate)
                groupGenerate(block) := bitPrefixG.last
                groupPropagate(block) := bitPrefixP.last
                localPropagates += bitPropagate
                localPrefixGenerate += bitPrefixG
                localPrefixPropagate += bitPrefixP
            }

            val (prefixG, prefixP) = brentKungPrefix(groupGenerate.toSeq, groupPropagate.toSeq)

            val result = Wire(Vec(blockCount, UInt(blockWidth.W)))
            for (block <- 0 until blockCount) {
                val blockCarry = if (block == 0) carryIn
                    else prefixG(block - 1) | (prefixP(block - 1) & carryIn)
                val sumBits = localPropagates(block).indices.map { bit =>
                    val carry = if (bit == 0) blockCarry else
                        localPrefixGenerate(block)(bit - 1) |
                            (localPrefixPropagate(block)(bit - 1) & blockCarry)
                    localPropagates(block)(bit) ^ carry
                }
                result(block) := VecInit(sumBits).asUInt
            }
            Cat((0 until blockCount).reverse.map(result(_))).asUInt(width - 1, 0)
        }
    }

    def subtract(x: UInt, y: UInt): UInt = ~apply(~x, y)

    def offset(base: UInt, addend: UInt): UInt = {
        apply(base, addend)
    }
}

/** One settled low half and one high-half addition deferred across the advance edge. */
private[cute] class SplitBeatAddress(width: Int) {
    private val half = width / 2
    val low = Reg(UInt(half.W))
    val high = Reg(UInt((width - half).W))
    val pendingHigh = Reg(UInt((width - half).W))
    val carry = Reg(Bool())
    private val settledHigh = MemoryAddressAdd(high, pendingHigh, carryIn = carry)
    val address = Cat(settledHigh, low)

    def initialize(base: UInt, delta: UInt = 0.U): Unit = {
        val offset = delta.pad(width)
        val nextLow = base(half - 1, 0) +& offset(half - 1, 0)
        low := nextLow(half - 1, 0)
        high := base(width - 1, half)
        pendingHigh := offset(width - 1, half)
        carry := nextLow(half)
    }

    def advance(delta: UInt): Unit = initialize(address, delta)

    def copyFrom(other: SplitBeatAddress): Unit = {
        low := other.low
        high := other.high
        pendingHigh := other.pendingHigh
        carry := other.carry
    }
}
