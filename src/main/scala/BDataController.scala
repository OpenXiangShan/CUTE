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
// https://github.com/OpenCUTE/CUTE/blob/d6569cedde99f5cb4ae954504812c88cc2268673/src/main/scala/BDataController.scala

package cute

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._

class BDataController(implicit p: Parameters) extends CuteModule {
    val io = IO(new Bundle {
        val FromMatrixRegIO = Flipped(new TrDataControlMatrixRegIO)
        val ConfigInfo = Flipped(new BDCMicroTaskConfigIO)
        val scaleRead = Option.when(cuteMatrixExtension.enableScalingFactor)(Valid(new ScaleReadPosition))
        val VectorB = DecoupledIO(UInt((ReduceWidth*Matrix_MN).W))
        val ComputeGo = Input(Bool())// TE lockstep signal: the next operand can be accepted.
        val DebugInfo = Input(new DebugInfoIO)
        val MatrixRegId = Output(UInt(TrMatrixRegIdWidth.W))
        val block = Flipped(Valid(new MmaBlock))
        val sameTR = Input(Bool())
    })

    private val cfg = io.ConfigInfo
    private val operand = new MmaOperand(io.block, io.block.bits.column, io.block.bits.newColumn, io.sameTR, io.FromMatrixRegIO,
        io.scaleRead, io.VectorB, io.ComputeGo)
    cfg.MicroTaskReady := operand.idle
    cfg.MicroTaskEndValid := operand.done
    io.MatrixRegId := RegEnable(cfg.MatrixRegId, cfg.MicroTaskValid && cfg.MicroTaskReady)
    operand.control(cfg.MicroTaskValid, cfg.MicroTaskEndReady,
        cfg.MatrixRegTensor_M === 0.U || cfg.MatrixRegTensor_N === 0.U || cfg.MatrixRegTensor_K === 0.U)
}
