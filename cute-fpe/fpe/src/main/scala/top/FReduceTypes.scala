package cute

import chisel3._

/** Five-bit internal operation code shared by MatrixTE and the PE. */
object FpeOp extends Enumeration {
  val Width = 5
  val Invalid = 31
  val I8I8I32 = Value(0x00, "I8I8I32")
  val I8U8I32 = Value(0x01, "I8U8I32")
  val U8I8I32 = Value(0x02, "U8I8I32")
  val U8U8I32 = Value(0x03, "U8U8I32")
  val I4I4I32 = Value(0x04, "I4I4I32")
  val I4U4I32 = Value(0x05, "I4U4I32")
  val U4I4I32 = Value(0x06, "U4I4I32")
  val U4U4I32 = Value(0x07, "U4U4I32")
  val Fp8e4m3F32 = Value(0x08, "Fp8e4m3F32")
  val Fp8e5m2F32 = Value(0x09, "Fp8e5m2F32")
  val F16F16F32 = Value(0x0c, "F16F16F32")
  val BF16BF16F32 = Value(0x0d, "BF16BF16F32")
  val TF32TF32F32 = Value(0x0e, "TF32TF32F32")
  val Mxfp8e4m3F32 = Value(0x18, "Mxfp8e4m3F32")
  val Mxfp8e5m2F32 = Value(0x19, "Mxfp8e5m2F32")
  val Mxfp6e3m2F32 = Value(0x1a, "Mxfp6e3m2F32")
  val Mxfp6e2m3F32 = Value(0x1b, "Mxfp6e2m3F32")
  val Mxfp4F32 = Value(0x1c, "Mxfp4F32")
  val Nvfp4F32 = Value(0x1d, "Nvfp4F32")
  val Mxint4F32 = Value(0x1e, "Mxint4F32")

  val Int8 = Set(I8I8I32, I8U8I32, U8I8I32, U8U8I32)
  val Int4 = Set(I4I4I32, I4U4I32, U4I4I32, U4U4I32)
  val Fp8 = Set(Fp8e4m3F32, Fp8e5m2F32)
  val MxFp8 = Set(Mxfp8e4m3F32, Mxfp8e5m2F32)
  val MxFp6 = Set(Mxfp6e3m2F32, Mxfp6e2m3F32)
  val HighFloat = Set(F16F16F32, BF16BF16F32, TF32TF32F32)
  val Block4 = Set(Nvfp4F32, Mxfp4F32, Mxint4F32)
  val Scaled = MxFp8 ++ MxFp6 ++ Block4
  val Default = Int8 ++ Fp8 + BF16BF16F32
}

trait FpeWireCodes {
  final val ComputeTypeBitWidth = FpeOp.Width
  final def ComputeTypeUndef: UInt = FpeOp.Invalid.U(FpeOp.Width.W)
  final def I8I8I32: UInt = FpeOp.I8I8I32.id.U(FpeOp.Width.W)
  final def F16F16F32: UInt = FpeOp.F16F16F32.id.U(FpeOp.Width.W)
  final def BF16BF16F32: UInt = FpeOp.BF16BF16F32.id.U(FpeOp.Width.W)
  final def TF32TF32F32: UInt = FpeOp.TF32TF32F32.id.U(FpeOp.Width.W)
  final def I8U8I32: UInt = FpeOp.I8U8I32.id.U(FpeOp.Width.W)
  final def U8I8I32: UInt = FpeOp.U8I8I32.id.U(FpeOp.Width.W)
  final def U8U8I32: UInt = FpeOp.U8U8I32.id.U(FpeOp.Width.W)
  final def Mxfp8e4m3F32: UInt = FpeOp.Mxfp8e4m3F32.id.U(FpeOp.Width.W)
  final def Mxfp8e5m2F32: UInt = FpeOp.Mxfp8e5m2F32.id.U(FpeOp.Width.W)
  final def Nvfp4F32: UInt = FpeOp.Nvfp4F32.id.U(FpeOp.Width.W)
  final def Mxfp4F32: UInt = FpeOp.Mxfp4F32.id.U(FpeOp.Width.W)
  final def Fp8e4m3F32: UInt = FpeOp.Fp8e4m3F32.id.U(FpeOp.Width.W)
  final def Fp8e5m2F32: UInt = FpeOp.Fp8e5m2F32.id.U(FpeOp.Width.W)
  final def Mxfp6e3m2F32: UInt = FpeOp.Mxfp6e3m2F32.id.U(FpeOp.Width.W)
  final def Mxfp6e2m3F32: UInt = FpeOp.Mxfp6e2m3F32.id.U(FpeOp.Width.W)
  final def I4I4I32: UInt = FpeOp.I4I4I32.id.U(FpeOp.Width.W)
  final def I4U4I32: UInt = FpeOp.I4U4I32.id.U(FpeOp.Width.W)
  final def U4I4I32: UInt = FpeOp.U4I4I32.id.U(FpeOp.Width.W)
  final def U4U4I32: UInt = FpeOp.U4U4I32.id.U(FpeOp.Width.W)
  final def Mxint4F32: UInt = FpeOp.Mxint4F32.id.U(FpeOp.Width.W)
}

object FReduceComputeType extends FpeWireCodes

/** Common complete decode controls which cross the first two pipeline cuts. */
class FpeDecodeFlags extends Bundle {
  val highPrecision = Bool()
  val lowPrecision = Bool()
  val mxNvFp4 = Bool()
  val int8 = Bool()
  val int4 = Bool()
  val mxInt4 = Bool()
  val intFp4 = Bool()
  val mxIntFp4 = Bool()
}

/** Decoded one-side 32-bit lane fields before the complete multiplier selection. */
class FpeOperandDecode extends Bundle {
  val v8 = Vec(2, UInt(8.W))
  val v4 = Vec(2, UInt(4.W))
  val expE5 = Vec(4, UInt(5.W))
  val zero = Vec(4, Bool())
  val sign = UInt(8.W)
  val nzE5 = UInt(4.W)
  val nzE3 = UInt(4.W)
}

/** Complete decoded result for one 32-bit A/B lane pair. */
class FpeLaneDecode extends Bundle {
  val a8 = Vec(2, UInt(8.W))
  val a4 = Vec(2, UInt(4.W))
  val b4 = Vec(2, UInt(4.W))
  val b8 = Vec(2, UInt(8.W))
  val expE6 = Vec(4, UInt(6.W))
  val sign = UInt(8.W)
  val nan = Bool()
  val pInf = Bool()
  val nInf = Bool()
  val mxIntFp4AllZero = Bool()
  val mxFp86AllZero = Bool()
}

/** One 32-bit lane after the complete mantissa product packing stage. */
class FpeMulResult extends Bundle {
  val product = Vec(2, UInt(22.W))
  val expE6 = Vec(4, UInt(6.W))
}

class FpeExceptionVector extends Bundle {
  val nan = UInt(4.W)
  val inf = UInt(4.W)
  val zero = UInt(4.W)
}
