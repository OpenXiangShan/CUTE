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

// The request merging and decoding logic adapts Jinpeng Ye's OpenCUTE
// scratchpad implementation, including the conflict checks added by Bin Yuan.
// https://github.com/OpenCUTE/CUTE/blob/d6569cedde99f5cb4ae954504812c88cc2268673/src/main/scala/CScratchpad.scala#L45-L57


package cute

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import utility.sram.SRAMTemplate

// Bit zero selects the SRAM. Swapping adjacent columns on odd block rows
// leaves the set unchanged and makes horizontal and vertical neighbors disjoint.
object AccBlockLayout {
    def swapColumn(row: UInt, col: UInt): UInt = col ^ row(0)
    def remap(addr: UInt, columns: Int): UInt = {
        require(isPow2(columns))
        if (columns == 1) addr else addr ^ (addr >> log2Ceil(columns))(0)
    }
}

class AccMatrixRegIO(implicit p: Parameters) extends CuteBundle {
    val FromDataController = new AccDataControlMatrixRegIO
    val FromMemoryLoader = new AccMemoryMatrixRegIO
}

class AccMatrixReg(scp_id: Int)(implicit p: Parameters) extends CuteModule {
    val io = IO(new Bundle {
        val MatrixRegIO = new AccMatrixRegIO
    })

    io.MatrixRegIO.FromDataController.ReadWriteResponse := io.MatrixRegIO.FromDataController.ReadWriteRequest
    io.MatrixRegIO.FromMemoryLoader.LoadReadWriteResponse := io.MatrixRegIO.FromMemoryLoader.LoadReadWriteRequest
    io.MatrixRegIO.FromMemoryLoader.StoreReadWriteResponse := io.MatrixRegIO.FromMemoryLoader.StoreReadWriteRequest

    val request = io.MatrixRegIO.FromDataController.ReadWriteRequest |
      io.MatrixRegIO.FromMemoryLoader.LoadReadWriteRequest |
      io.MatrixRegIO.FromMemoryLoader.StoreReadWriteRequest
    val preRequest = RegNext(request)
    val decodeRequest = new MatrixRegTaskDecode(request)
    val decodePreRequest = new MatrixRegTaskDecode(preRequest)

    assert(
        !(decodeRequest.IsReadFromDataController && decodeRequest.IsReadFromMemoryLoader),
        "AccMatrixReg: data controller and memory loader reads cannot be active together"
    )
    assert(
        !(decodeRequest.IsWriteFromDataController && decodeRequest.IsWriteFromMemoryLoader),
        "AccMatrixReg: data controller and memory loader writes cannot be active together"
    )

    val sramBanks = (0 until AccMatrixRegNBanks).map { bankIdx =>
        val bankDepthHalf = (AccMatrixRegBankNEntries + 1) / 2
        val evenBank = Module(new SRAMTemplate(
            gen = UInt(8.W),
            set = bankDepthHalf,
            way = AccMatrixRegEntryByteSize,
            singlePort = true,
            latency = 1,
            withClockGate = true,
            hasMbist = false,
            hasSramCtl = false,
            suffix = Some("cute_cmat")
        )).suggestName("CUTE-Acc-MatrixReg-Even-SRAM")
        val oddBank = Module(new SRAMTemplate(
            gen = UInt(8.W),
            set = bankDepthHalf,
            way = AccMatrixRegEntryByteSize,
            singlePort = true,
            latency = 1,
            withClockGate = true,
            hasMbist = false,
            hasSramCtl = false,
            suffix = Some("cute_cmat")
        )).suggestName("CUTE-Acc-MatrixReg-Odd-SRAM")

        val dc = io.MatrixRegIO.FromDataController
        val store = io.MatrixRegIO.FromMemoryLoader.ReadRequestToMatrixReg
        val dcRead = decodeRequest.IsReadFromDataController && dc.ReadBankAddr(bankIdx).valid
        val storeRead = store.BankAddr(bankIdx).map(port => decodeRequest.IsReadFromMemoryLoader && port.valid)
        val readValid = Seq(dcRead || storeRead(0), storeRead(1))
        val readAddr = Seq(Mux(dcRead, dc.ReadBankAddr(bankIdx).bits, store.BankAddr(bankIdx)(0).bits),
            store.BankAddr(bankIdx)(1).bits)
        // Decode parity at each source before merging the three addresses.
        val sources = (dcRead -> dc.ReadBankAddr(bankIdx).bits) +:
            storeRead.zip(store.BankAddr(bankIdx).map(_.bits))
        val memories = Seq(evenBank, oddBank)
        for ((mem, parity) <- memories.zipWithIndex) {
            val select = sources.map { case (valid, addr) => valid && addr(0) === parity.U }
            assert(PopCount(select) <= 1.U, "ACC read slots must select different SRAMs")
            mem.io.r.req.valid := select.reduce(_ || _)
            mem.io.r.req.bits.setIdx := Mux1H(select, sources.map(_._2 >> 1))
        }
        for (slot <- readAddr.indices) {
            val odd = RegNext(readAddr(slot)(0))
            val data = Mux(odd, oddBank.io.r.resp.data.asUInt, evenBank.io.r.resp.data.asUInt)
            val valid = RegNext(readValid(slot), false.B)
            store.ReadResponseData(bankIdx)(slot).bits := data
            store.ReadResponseData(bankIdx)(slot).valid := valid && decodePreRequest.IsReadFromMemoryLoader
            if (slot == 0) {
                dc.ReadResponseData(bankIdx).valid := valid && decodePreRequest.IsReadFromDataController
                dc.ReadResponseData(bankIdx).bits := data
            }
        }

        val dcWriteAddr = io.MatrixRegIO.FromDataController.WriteBankAddr(bankIdx).bits
        val dcWriteData = io.MatrixRegIO.FromDataController.WriteRequestData(bankIdx).bits
        val dcWriteValid = decodeRequest.IsWriteFromDataController &&
          io.MatrixRegIO.FromDataController.WriteRequestData(bankIdx).valid

        val loaderWrites = io.MatrixRegIO.FromMemoryLoader.WriteRequestToMatrixReg.WriteRequest(bankIdx)
        val loaderLaneValid = Wire(Vec(2, Bool()))
        for (lane <- 0 until 2) {
            val valids = Cat(
                loaderWrites(lane).BankAddr.valid,
                loaderWrites(lane).Data.valid,
                loaderWrites(lane).ByteMask.valid
            )
            loaderLaneValid(lane) := decodeRequest.IsWriteFromMemoryLoader && loaderWrites(lane).BankAddr.valid
            assert(valids === 0.U || valids.andR, "AccMatrixReg: loader lane valids must agree")
        }
        for ((mem, parity) <- memories.zipWithIndex) {
            val compute = dcWriteValid && dcWriteAddr(0) === parity.U
            val load = loaderWrites.indices.map { lane =>
                loaderLaneValid(lane) && loaderWrites(lane).BankAddr.bits(0) === parity.U
            }
            val select = compute +: load
            val write = mem.io.w.req
            assert(PopCount(select) <= 1.U, "ACC writes must select different SRAMs")
            write.valid := select.reduce(_ || _)
            write.bits.setIdx := Mux1H(select, dcWriteAddr +: loaderWrites.map(_.BankAddr.bits)) >> 1
            write.bits.data := Mux1H(select, dcWriteData +: loaderWrites.map(_.Data.bits))
                .asTypeOf(Vec(AccMatrixRegEntryByteSize, UInt(8.W)))
            val full = Fill(AccMatrixRegEntryByteSize, true.B)
            write.bits.waymask.get := Mux1H(select, full +: loaderWrites.map(_.ByteMask.bits))
            assert(!(mem.io.r.req.valid && write.valid), "ACC single-port SRAM read/write conflict")
        }

        (evenBank, oddBank)
    }
}
