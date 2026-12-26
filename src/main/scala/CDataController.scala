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
// Bin Yuan contributed the result_K_Iterator updates and transpose condition.
// https://github.com/OpenCUTE/CUTE/blob/d6569cedde99f5cb4ae954504812c88cc2268673/src/main/scala/CDataController.scala

package cute

import chisel3._
import chisel3.util._
import difftest._
import org.chipsalliance.cde.config.Parameters

/** Schedule matching A, B and C reads and retire ACC writes in the same order. */
class CDataController(implicit p: Parameters) extends CuteModule{
    val io = IO(new Bundle{

        // Matrix-register interface.
        val FromMatrixRegIO = Flipped(new AccDataControlMatrixRegIO)
        val ConfigInfo = Flipped(new CDCMicroTaskConfigIO)
        val Matrix_C = DecoupledIO(UInt((ResultWidth*Matrix_MN*Matrix_MN).W))
        val ResultMatrix_D = Flipped(DecoupledIO(UInt((ResultWidth*Matrix_MN*Matrix_MN).W)))
        val ComputeGo = Input(Bool())// TE lockstep signal: the next operand can be accepted.
        val block = Valid(new MmaBlock)
        val DebugInfo = Input(new DebugInfoIO)
        val MatrixRegId = Output(UInt(AccMatrixRegIdWidth.W))
    })

    private val cfg = io.ConfigInfo
    private val port = io.FromMatrixRegIO
    private val idle :: init :: run :: finish :: Nil = Enum(4)
    private val state = RegInit(idle)
    cfg.MicroTaskReady := state === idle
    cfg.MicroTaskEndValid := state === finish
    cfg.MicroTask_TEComputeEndValid := false.B
    private val accept = cfg.MicroTaskValid && cfg.MicroTaskReady
    io.MatrixRegId := RegEnable(cfg.MatrixRegId, accept)
    private val transpose = RegEnable(cfg.Is_Transpose && cfg.Is_AfterOps_Tile, accept)
    private def blocks(n: UInt): UInt = {
        val shift = log2Ceil(Matrix_MN)
        ((n >> shift) +& n(shift - 1, 0).orR)(cuteParams.mmaMNGroupCountWidth - 1, 0)
    }
    private val rows = RegEnable(blocks(cfg.MatrixRegTensor_M), accept)
    private val columns = RegEnable(blocks(cfg.MatrixRegTensor_N), accept)
    private val groups = RegEnable(cfg.MatrixRegTensor_K(cuteParams.mmaKGroupCountWidth - 1, 0), accept)
    private val start = state === init
    private val lastRow = RegEnable(rows - 1.U, start)
    private val lastColumn = RegEnable(columns - 1.U, start)
    private val lastGroup = RegEnable(groups - 1.U, start)
    private val read = new MmaCursor(start, lastRow, lastColumn, lastGroup)
    private val write = new MmaCursor(start, lastRow, lastColumn, lastGroup)
    private val readsDone = RegInit(false.B)

    // Writes retire in read order. Allow at most one sweep outstanding before
    // re-reading a block. Twelve slots cover the 1 + 10 cycle SRAM/PE pipeline.
    // Test the actual write side so a bubble or stall cannot cause a port clash.
    private val sweep = rows * columns
    private val credits = Reg(UInt(4.W))
    io.ResultMatrix_D.ready := state === run
    private val writing = io.ResultMatrix_D.fire
    private val conflict = writing && read.address(0) === write.address(0)
    io.block.valid := state === run && !readsDone && credits.orR && !conflict
    io.block.bits := read.block
    private val reading = io.block.valid && io.ComputeGo
    read.advance(reading)
    write.advance(writing)
    when (accept) { state := init }
    when (start) {
        state := Mux(!rows.orR || !columns.orR || !groups.orR, finish, run)
        credits := Mux(sweep >= 12.U, 12.U, sweep)
        readsDone := false.B
    }.elsewhen (state === run) {
        when (reading && read.block.last) { readsDone := true.B }
        when (reading =/= writing) {
            credits := Mux(reading, credits - 1.U, credits + 1.U)
        }
        when (writing && write.block.last) {
            assert(readsDone)
            state := finish
        }
    }.elsewhen (cfg.MicroTaskEndValid && cfg.MicroTaskEndReady) {
        state := idle
    }

    private val request = Wire(new MatrixRegTask)
    request.ReadFromMemoryLoader := false.B
    request.WriteFromMemoryLoader := false.B
    request.ReadFromDataController := reading
    request.WriteFromDataController := writing
    port.ReadWriteRequest := request.asUInt
    private val result = io.ResultMatrix_D.bits.asTypeOf(Vec(Matrix_MN, Vec(Matrix_MN, UInt(ResultWidth.W))))
    for (bank <- 0 until AccMatrixRegNBanks) {
        port.ReadBankAddr(bank).valid := reading
        port.ReadBankAddr(bank).bits := read.address
        port.WriteBankAddr(bank).valid := writing
        port.WriteBankAddr(bank).bits := write.address
        port.WriteRequestData(bank).valid := writing
        port.WriteRequestData(bank).bits := Mux(transpose && write.block.lastK,
            VecInit(result.map(_(bank))).asUInt, result(bank).asUInt)
    }

    assert(io.ComputeGo === io.Matrix_C.ready)
    private val returned = port.ReadResponseData.map(_.valid).reduce(_ && _)
    private val data = VecInit(port.ReadResponseData.map(_.bits)).asUInt
    private val held = RegInit(false.B)
    private val saved = RegEnable(data, returned && !io.ComputeGo)
    io.Matrix_C.valid := returned || held
    io.Matrix_C.bits := Mux(held, saved, data)
    when (returned || io.Matrix_C.fire) { held := !io.ComputeGo }

    if (EnableDifftest) {
        val pcReg = Reg(UInt(64.W))
        val coreidReg = Reg(UInt(8.W))
        when (io.ConfigInfo.MicroTaskValid && io.ConfigInfo.MicroTaskReady) {
          pcReg := io.ConfigInfo.pc.get
          coreidReg := io.ConfigInfo.coreid.get
        }
        val difftestAmuFinish = MatrixRegWriteProbes.genWriteProbes(MatrixRegWriteProbes.mma, ports = 1).head
        // Initialize defaults.
        difftestAmuFinish.coreid := coreidReg
        difftestAmuFinish.index := 0.U
        // Each K sweep overwrites the same output entries. Only the final sweep
        // survives in the host result buffer; intermediate physical writes still run.
        val finalKWriteback = write.block.lastK
        difftestAmuFinish.valid := ((io.FromMatrixRegIO.WriteBankAddr.map(_.valid).reduce(_||_) && finalKWriteback)
          || (io.ConfigInfo.MicroTaskEndValid && io.ConfigInfo.MicroTaskEndReady))
        difftestAmuFinish.pc := pcReg
        difftestAmuFinish.bankValid := VecInit(io.FromMatrixRegIO.WriteBankAddr.map(_.valid)).asUInt
        for (i <- 0 until AccMatrixRegNBanks) {
          difftestAmuFinish.bankAddr(i) := AccBlockLayout.remap(io.FromMatrixRegIO.WriteBankAddr(i).bits, Tensor_MN / Matrix_MN)
          difftestAmuFinish.bankMask.get(i) := Fill(AccMatrixRegEntryByteSize, true.B)
        }
        val bankBits = difftestAmuFinish.wordsPerBank * MatrixRegWriteProbes.writebackWordBits
        // Pad each bank before flattening into the common writeback layout.
        difftestAmuFinish.data := VecInit(io.FromMatrixRegIO.WriteRequestData.map(_.bits.pad(bankBits)))
          .asUInt.asTypeOf(difftestAmuFinish.data)
        difftestAmuFinish.finish := io.ConfigInfo.MicroTaskEndValid && io.ConfigInfo.MicroTaskEndReady
    }
}

/** One logical output block. The ACC port owns the issue order for all operands. */
class MmaBlock(implicit p: Parameters) extends CuteBundle {
    val row = UInt(log2Ceil(cuteParams.mmaMaxMNGroupsPerAxis).max(1).W)
    val column = UInt(log2Ceil(cuteParams.mmaMaxMNGroupsPerAxis).max(1).W)
    val newRow = Bool()
    val newColumn = Bool()
    val k = UInt(cuteParams.mmaKGroupCountWidth.W)
    val lastK = Bool()
    val last = Bool()
}

/** Advance only on an accepted read or write. Each K sweep starts at (0, 0). */
private[cute] class MmaCursor(start: Bool, lastRow: UInt, lastColumn: UInt, lastGroup: UInt)
    (implicit val p: Parameters) extends CUTEImplParameters {
    private val width = log2Ceil(cuteParams.mmaMaxMNGroupsPerAxis).max(1)
    private val row = Reg(UInt(width.W))
    private val column = Reg(UInt(width.W))
    private val k = Reg(UInt(cuteParams.mmaKGroupCountWidth.W))
    private val rowEnd = Mux(row(0), column === 0.U, column === lastColumn)
    private val sweepEnd = rowEnd && row === lastRow
    val block = Wire(new MmaBlock)
    block.row := row
    block.column := column
    // The first block of each K sweep needs both operands. A snake step
    // changes just one coordinate. Keep these flags aligned across stalls.
    private val newRow = Reg(Bool())
    private val newColumn = Reg(Bool())
    block.newRow := newRow
    block.newColumn := newColumn
    block.k := k
    block.lastK := k === lastGroup
    block.last := sweepEnd && block.lastK
    val address = AccBlockLayout.remap(Cat(row, column), cuteParams.mmaMaxMNGroupsPerAxis)

    def advance(fire: Bool): Unit = {
        when (start) {
            newRow := true.B
            newColumn := true.B
            row := 0.U
            column := 0.U
            k := 0.U
        }.elsewhen (fire) {
            newRow := rowEnd
            newColumn := !rowEnd || sweepEnd
            when (sweepEnd) {
                row := 0.U
                column := 0.U
                k := k + 1.U
            }.elsewhen (rowEnd) {
                row := row + 1.U
            }.otherwise {
                column := Mux(row(0), column - 1.U, column + 1.U)
            }
        }
    }
}
