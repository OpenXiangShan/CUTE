package cute

import chisel3._

/** Request traversal order; the selected row always retains its canonical identity. */
sealed trait ABBatchSchedule

object ABBatchSchedule {
  case object Natural extends ABBatchSchedule
  final case class Rotate(offset: Int) extends ABBatchSchedule {
    require(offset >= 0, "batch rotation offset must be non-negative")
  }
  final case class Permute(offset: Int, multiplier: Int) extends ABBatchSchedule {
    require(offset >= 0 && multiplier > 0, "batch permutation requires offset >= 0 and multiplier > 0")
  }

  def coprime(left: Int, right: Int): Boolean = BigInt(left).gcd(BigInt(right)) == 1

  private[cute] def reduceConstant(value: Int, count: UInt): UInt = {
    require(value >= 0)
    if (value <= 1) Mux(count > value.U, value.U, 0.U)
    else value.U % Mux(count === 0.U, 1.U, count)
  }

  def batch(ordinal: UInt, count: UInt, schedule: ABBatchSchedule): UInt = {
    val safeCount = Mux(count === 0.U, 1.U, count)
    schedule match {
      case Natural => ordinal
      case Rotate(offset) => (ordinal +& offset.U) % safeCount
      case Permute(offset, multiplier) => (ordinal * multiplier.U +& offset.U) % safeCount
    }
  }
}
