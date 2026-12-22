package cute

import chisel3._

/** Static set of operations implemented by a PE. Empty sets implement no operations. */
case class CuteFpeConfig(enabledOps: Set[FpeOp.Value] = FpeOp.Default) {
  import FpeOp._

  def hasAny(ops: Set[FpeOp.Value]): Boolean = enabledOps.exists(ops.contains)
  def enableInt8Int32: Boolean = hasAny(Int8)
  def enableFp16Fp32: Boolean = enabledOps(F16F16F32)
  def enableTf32Fp32: Boolean = enabledOps(TF32TF32F32)
  def enableNvfp4Fp32: Boolean = enabledOps(Nvfp4F32)
  def enableFp4withsf: Boolean = enabledOps(Mxfp4F32) || enableNvfp4Fp32
  def enableScalingFactor: Boolean = hasAny(Scaled)

  private def decode(code: UInt, ops: Set[FpeOp.Value]): Bool =
    ops.toSeq.sortBy(_.id)
      .map(op => code === op.id.U(Width.W)).reduceOption(_ || _).getOrElse(false.B)

  // Datapath predicates are evaluated only for accepted operations. A single
  // selected format can therefore remove the opcode mux altogether.
  def matches(code: UInt, ops: Set[FpeOp.Value]): Bool =
    if (enabledOps.nonEmpty && enabledOps.subsetOf(ops)) true.B
    else decode(code, enabledOps.intersect(ops))

  def is(code: UInt, ops: FpeOp.Value*): Bool = matches(code, ops.toSet)
  def accepts(code: UInt): Bool = decode(code, enabledOps)
  def needsScale(code: UInt): Bool = matches(code, Scaled)
}
