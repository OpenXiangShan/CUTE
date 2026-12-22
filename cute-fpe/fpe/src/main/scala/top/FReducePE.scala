/***************************************************************************************
* SPDX-License-Identifier: Apache-2.0 AND MulanPSL-2.0
*
* The original OpenCUTE code is licensed under the Apache License, Version 2.0.
* You may obtain a copy of the Apache License at:
*          https://www.apache.org/licenses/LICENSE-2.0
*
* OpenXiangShan modified this file for XSAI.
* These modifications are licensed under Mulan PSL v2.
* You can use these modifications according to the terms and conditions of Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

// The input handshake and pipeline register control are adapted from
// Shiyi Wang's OpenCUTE FReducePE. Jinpeng Ye added the top wrapper.
// https://github.com/OpenCUTE/cute-fpe/blob/df70827ef5c6147c63289f7f6a1a80a1c3436e23/fpe/src/main/scala/top/FReducePE.scala#L624-L765

package cute

import chisel3._
import chisel3.experimental.hierarchy.{instantiable, public}
import chisel3.util._
import org.chipsalliance.cde.config._

/** Nine elastic core stages following the MatrixTE input register. */
class FReduceCore(implicit p: Parameters) extends CuteFpeModule {
  private val scaleBusWidth = ReduceWidth / MinDataTypeWidth / MinGroupSize * ScaleElementWidth

  require(ReduceWidth == 256 || ReduceWidth == 512,
    s"CUTEFPE supports ReduceWidth=256 or 512, got $ReduceWidth")
  require(ResultWidth == 32, s"CUTEFPE requires ResultWidth=32, got $ResultWidth")

  val io = IO(new Bundle {
    val AVector = Flipped(DecoupledIO(UInt(ReduceWidth.W)))
    val BVector = Flipped(DecoupledIO(UInt(ReduceWidth.W)))
    val CAdd = Flipped(DecoupledIO(UInt(ResultWidth.W)))
    val AScale = Flipped(DecoupledIO(UInt(scaleBusWidth.W)))
    val BScale = Flipped(DecoupledIO(UInt(scaleBusWidth.W)))
    val opcode = Input(UInt(FpeOp.Width.W))
    val DResult = DecoupledIO(UInt(ResultWidth.W))
  })

  // Each module is the combinational logic between two named pipeline cuts.
  val pipe0 = Module(new FReduceMACPipe0)
  val pipe1 = Module(new FReduceMACPipe1)
  val pipe2 = Module(new FReduceMACPipe2)
  val pipe3 = Module(new FReduceMACPipe3)
  val pipe4 = Module(new FReduceMACPipe4)
  val pipe5 = Module(new FReduceMACPipe5)
  val pipe6 = Module(new FReduceMACPipe6)
  val pipe7 = Module(new FReduceMACPipe7)
  val pipe8 = Module(new FReduceMACPipe8)

  val PipeResRegValid = RegInit(VecInit(Seq.fill(9)(false.B)))
  val Pipe0ResReg = Reg(new FPipe0Result)
  val Pipe1ResReg = Reg(new FPipe1Result)
  val Pipe2ResReg = Reg(new FPipe2Result)
  val Pipe3ResReg = Reg(new FPipe3Result)
  val Pipe4ResReg = Reg(new FPipe4Result)
  val Pipe5ResReg = Reg(new FPipe5Result)
  val Pipe6ResReg = Reg(new FPipe6Result)
  val Pipe7ResReg = Reg(new FPipe7Result)
  val Pipe8ResReg = Reg(new FPipe8Result)

  val InReady = Wire(Bool())
  val Pipe1ResRegAllowIn = Wire(Bool())
  val Pipe2ResRegAllowIn = Wire(Bool())
  val Pipe3ResRegAllowIn = Wire(Bool())
  val Pipe4ResRegAllowIn = Wire(Bool())
  val Pipe5ResRegAllowIn = Wire(Bool())
  val Pipe6ResRegAllowIn = Wire(Bool())
  val Pipe7ResRegAllowIn = Wire(Bool())
  val Pipe8ResRegAllowIn = Wire(Bool())

  Pipe8ResRegAllowIn := !PipeResRegValid(8) || io.DResult.ready
  Pipe7ResRegAllowIn := !PipeResRegValid(7) || Pipe8ResRegAllowIn
  Pipe6ResRegAllowIn := !PipeResRegValid(6) || Pipe7ResRegAllowIn
  Pipe5ResRegAllowIn := !PipeResRegValid(5) || Pipe6ResRegAllowIn
  Pipe4ResRegAllowIn := !PipeResRegValid(4) || Pipe5ResRegAllowIn
  Pipe3ResRegAllowIn := !PipeResRegValid(3) || Pipe4ResRegAllowIn
  Pipe2ResRegAllowIn := !PipeResRegValid(2) || Pipe3ResRegAllowIn
  Pipe1ResRegAllowIn := !PipeResRegValid(1) || Pipe2ResRegAllowIn
  InReady := !PipeResRegValid(0) || Pipe1ResRegAllowIn

  val scaleRequired = cuteFpeConfig.needsScale(io.opcode)
  val inputValid = io.AVector.valid && io.BVector.valid && io.CAdd.valid &&
    (!scaleRequired || (io.AScale.valid && io.BScale.valid))

  // MatrixTE drives this interface as one lockstep input group.  Preserve the
  // established ready behavior for every member of that group, while the
  // input-valid predicate below remains the sole condition for a pipe0 write.
  io.AVector.ready := InReady
  io.BVector.ready := InReady
  io.CAdd.ready := InReady
  io.AScale.ready := InReady
  io.BScale.ready := InReady

  pipe0.io.aVector := io.AVector.bits
  pipe0.io.bVector := io.BVector.bits
  pipe0.io.cAdd := io.CAdd.bits
  pipe0.io.aScale := io.AScale.bits
  pipe0.io.bScale := io.BScale.bits
  pipe0.io.opcode := io.opcode
  pipe1.io.in := Pipe0ResReg
  pipe2.io.in := Pipe1ResReg
  pipe3.io.in := Pipe2ResReg
  pipe4.io.in := Pipe3ResReg
  pipe5.io.in := Pipe4ResReg
  pipe6.io.in := Pipe5ResReg
  pipe7.io.in := Pipe6ResReg
  pipe8.io.in := Pipe7ResReg

  when(Pipe8ResRegAllowIn) {
    PipeResRegValid(8) := PipeResRegValid(7)
    when(PipeResRegValid(7)) {
      Pipe8ResReg := pipe8.io.out
    }
  }

  when(Pipe7ResRegAllowIn) {
    PipeResRegValid(7) := PipeResRegValid(6)
    when(PipeResRegValid(6)) {
      Pipe7ResReg := pipe7.io.out
    }
  }

  when(Pipe6ResRegAllowIn) {
    PipeResRegValid(6) := PipeResRegValid(5)
    when(PipeResRegValid(5)) {
      Pipe6ResReg := pipe6.io.out
    }
  }

  when(Pipe5ResRegAllowIn) {
    PipeResRegValid(5) := PipeResRegValid(4)
    when(PipeResRegValid(4)) {
      Pipe5ResReg := pipe5.io.out
    }
  }

  when(Pipe4ResRegAllowIn) {
    PipeResRegValid(4) := PipeResRegValid(3)
    when(PipeResRegValid(3)) {
      Pipe4ResReg := pipe4.io.out
    }
  }

  when(Pipe3ResRegAllowIn) {
    PipeResRegValid(3) := PipeResRegValid(2)
    when(PipeResRegValid(2)) {
      Pipe3ResReg := pipe3.io.out
    }
  }

  when(Pipe2ResRegAllowIn) {
    PipeResRegValid(2) := PipeResRegValid(1)
    when(PipeResRegValid(1)) {
      Pipe2ResReg := pipe2.io.out
    }
  }

  when(Pipe1ResRegAllowIn) {
    PipeResRegValid(1) := PipeResRegValid(0)
    when(PipeResRegValid(0)) {
      Pipe1ResReg := pipe1.io.out
    }
  }

  when(InReady) {
    PipeResRegValid(0) := inputValid
    when(inputValid) {
      Pipe0ResReg := pipe0.io.out
    }
  }

  if (DEBUG_FP8 || DEBUG_FP4) {
    val fp8 = cuteFpeConfig.matches(io.opcode, FpeOp.Fp8 ++ FpeOp.MxFp8)
    val fp4 = cuteFpeConfig.is(io.opcode, FpeOp.Nvfp4F32, FpeOp.Mxfp4F32)
    val trace = (DEBUG_FP8.B && fp8) || (DEBUG_FP4.B && fp4)
    val advance = Seq(InReady, Pipe1ResRegAllowIn, Pipe2ResRegAllowIn, Pipe3ResRegAllowIn,
      Pipe4ResRegAllowIn, Pipe5ResRegAllowIn, Pipe6ResRegAllowIn, Pipe7ResRegAllowIn, Pipe8ResRegAllowIn)
    val traced = advance.scanLeft(trace)((tag, enable) => RegEnable(tag, enable))
    when(trace && inputValid && InReady) {
      printf(p"FPE input op=${io.opcode} A=${Hexadecimal(io.AVector.bits)} B=${Hexadecimal(io.BVector.bits)} C=${Hexadecimal(io.CAdd.bits)} scales=${Hexadecimal(io.AScale.bits)}/${Hexadecimal(io.BScale.bits)}\n")
    }
    when(traced(3) && PipeResRegValid(2) && Pipe3ResRegAllowIn) {
      printf(p"FPE P2 lane0 product=${Hexadecimal(Pipe2ResReg.product(0).asUInt)} exp=${Hexadecimal(Pipe2ResReg.expE6(0).asUInt)}\n")
    }
    when(traced(6) && PipeResRegValid(5) && Pipe6ResRegAllowIn) {
      printf(p"FPE P5 sum=${Hexadecimal(Pipe5ResReg.signAfterAdd1.asUInt)} blockSum=${Hexadecimal(Pipe5ResReg.blockSigAfterShift.asUInt)}\n")
    }
    when(traced(9) && PipeResRegValid(8) && io.DResult.ready) {
      printf(p"FPE result=${Hexadecimal(Pipe8ResReg.result)}\n")
    }
  }

  io.DResult.valid := PipeResRegValid(8)
  io.DResult.bits := Pipe8ResReg.result
}

/** MatrixTE entry point with the established optional Scale-port convention. */
@instantiable
class FReducePE(implicit p: Parameters) extends CuteFpeModule {
  private val scaleBusWidth = ReduceWidth / MinDataTypeWidth / MinGroupSize * ScaleElementWidth

  @public val io = IO(new Bundle {
    val AVector = Flipped(DecoupledIO(UInt(ReduceWidth.W)))
    val BVector = Flipped(DecoupledIO(UInt(ReduceWidth.W)))
    val CAdd = Flipped(DecoupledIO(UInt(ResultWidth.W)))
    val AScale = Option.when(cuteFpeConfig.enableScalingFactor)(
      Flipped(DecoupledIO(UInt(scaleBusWidth.W)))
    )
    val BScale = Option.when(cuteFpeConfig.enableScalingFactor)(
      Flipped(DecoupledIO(UInt(scaleBusWidth.W)))
    )
    val DResult = DecoupledIO(UInt(ResultWidth.W))
    val opcode = Input(UInt(FReduceComputeType.ComputeTypeBitWidth.W))
  })

  val core = Module(new FReduceCore)
  // This input stage and the nine core stages preserve the even ACC bank phase.
  val inputValid = RegInit(false.B)
  val allowInput = !inputValid || core.io.AVector.ready
  val scalePresent = io.AScale.zip(io.BScale).map { case (a, b) =>
    a.valid && b.valid
  }.getOrElse(false.B)
  val operandsPresent = io.AVector.valid && io.BVector.valid && io.CAdd.valid
  val needsScale = cuteFpeConfig.needsScale(io.opcode)
  val legal = cuteFpeConfig.accepts(io.opcode)
  val complete = operandsPresent && (!needsScale || scalePresent)
  val capture = allowInput && complete && legal

  when(allowInput && complete) { assert(legal, "Unsupported FPE operation") }
  when(allowInput) { inputValid := complete && legal }
  // A/B/C form the lockstep operand stream. Join both scale words atomically.
  val noOperands = !io.AVector.valid && !io.BVector.valid && !io.CAdd.valid
  val scaledReady = io.AScale.zip(io.BScale).map { case (a, b) =>
    (noOperands && !a.valid && !b.valid) || (operandsPresent && scalePresent)
  }.getOrElse(false.B)
  val operandsReady = allowInput && (!needsScale || scaledReady)
  io.AVector.ready := operandsReady
  io.BVector.ready := operandsReady
  io.CAdd.ready := operandsReady
  io.AScale.zip(io.BScale).foreach { case (a, b) =>
    a.ready := allowInput && needsScale && operandsPresent && b.valid
    b.ready := allowInput && needsScale && operandsPresent && a.valid
  }

  core.io.AVector.valid := inputValid
  core.io.BVector.valid := inputValid
  core.io.CAdd.valid := inputValid
  core.io.AScale.valid := inputValid
  core.io.BScale.valid := inputValid
  core.io.AVector.bits := RegEnable(io.AVector.bits, capture)
  core.io.BVector.bits := RegEnable(io.BVector.bits, capture)
  core.io.CAdd.bits := RegEnable(io.CAdd.bits, capture)
  core.io.AScale.bits := io.AScale.map(s => RegEnable(s.bits, capture)).getOrElse(0.U)
  core.io.BScale.bits := io.BScale.map(s => RegEnable(s.bits, capture)).getOrElse(0.U)
  core.io.opcode := RegEnable(io.opcode, capture)
  io.DResult <> core.io.DResult
}

class top(implicit p: Parameters) extends FReducePE {}
