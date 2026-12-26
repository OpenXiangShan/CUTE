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

// The task completion handshake comes from Jinpeng Ye's OpenCUTE controller.
// Bin Yuan contributed the M_Iterator wraparound check.
// https://github.com/OpenCUTE/CUTE/blob/d6569cedde99f5cb4ae954504812c88cc2268673/src/main/scala/ADataController.scala

package cute

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._

class ADataController(implicit p: Parameters) extends CuteModule {
    val io = IO(new Bundle {
        val FromMatrixRegIO = Flipped(new TrDataControlMatrixRegIO)
        val ConfigInfo = Flipped(new ADCMicroTaskConfigIO)
        val scaleRead = Option.when(cuteMatrixExtension.enableScalingFactor)(Valid(new ScaleReadPosition))
        val VectorA = DecoupledIO(UInt((ReduceWidth*Matrix_MN).W))
        val ComputeGo = Input(Bool())// TE lockstep signal: the next operand can be accepted.
        val DebugInfo = Input(new DebugInfoIO)
        val MatrixRegId = Output(UInt(TrMatrixRegIdWidth.W))
        val block = Flipped(Valid(new MmaBlock))
        val sameTR = Input(Bool())
    })

    private val cfg = io.ConfigInfo
    private val operand = new MmaOperand(io.block, io.block.bits.row, io.block.bits.newRow, io.sameTR, io.FromMatrixRegIO,
        io.scaleRead, io.VectorA, io.ComputeGo)
    cfg.MicroTaskReady := operand.idle
    cfg.MicroTaskEndValid := operand.done
    io.MatrixRegId := RegEnable(cfg.MatrixRegId, cfg.MicroTaskValid && cfg.MicroTaskReady)
    operand.control(cfg.MicroTaskValid, cfg.MicroTaskEndReady,
        cfg.MatrixRegTensor_M === 0.U || cfg.MatrixRegTensor_N === 0.U || cfg.MatrixRegTensor_K === 0.U)
}

/** A logical block always produces a token, even if its data is reused.
  * A stalled return and a reused operand share the same holding register.
  */
private[cute] object MmaOperand {
    def drive(out: DecoupledIO[UInt], bits: UInt, issue: Bool, fetch: Bool, sameTR: Bool): Unit = {
        val returned = RegNext(issue, false.B)
        val fresh = RegNext(fetch, false.B)
        val stalled = RegInit(false.B)
        val saved = RegEnable(bits, fresh && (sameTR || !out.ready))
        out.valid := returned || stalled
        out.bits := Mux(fresh, bits, saved)
        stalled := out.valid && !out.ready
    }
}

private[cute] class MmaOperand(block: ValidIO[MmaBlock], index: UInt, changed: Bool, sameTR: Bool,
    port: TrDataControlMatrixRegIO,
    scale: Option[ValidIO[ScaleReadPosition]], vector: DecoupledIO[UInt], go: Bool)
    (implicit val p: Parameters) extends CUTEImplParameters {
    val idle = RegInit(true.B)
    val done = RegInit(false.B)
    val request = block.valid && go
    // The top gates the routed SRAM request with go after address selection.
    port.BankAddr.valid := block.valid && (!sameTR || changed)
    val fetch = port.BankAddr.valid && go
    port.BankAddr.bits.foreach(_ := index * ReduceGroupSize.U + block.bits.k)
    scale.foreach { read =>
        read.valid := fetch
        read.bits.row := index << log2Ceil(Matrix_MN)
        read.bits.k := block.bits.k
    }
    assert(go === vector.ready)
    when (request) { assert(!idle && !done) }
    when (fetch) { assert(port.BankAddr.ready) }
    assert(port.Data.valid === RegNext(fetch, false.B))
    val last = RegEnable(block.bits.last, request)
    MmaOperand.drive(vector, port.Data.bits.asUInt, request, fetch, sameTR)

    def control(start: Bool, endReady: Bool, empty: Bool): Unit = {
        when (idle && start) {
            idle := false.B
            done := empty
        }.elsewhen (vector.fire && last) {
            done := true.B
        }.elsewhen (done && endReady) {
            idle := true.B
            done := false.B
        }
    }
}
