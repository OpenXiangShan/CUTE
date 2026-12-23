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

// The YGJK parameters and request, command and buffer bundles come from
// Jinpeng Ye's OpenCUTE implementation.
// https://github.com/OpenCUTE/CUTE/blob/d6569cedde99f5cb4ae954504812c88cc2268673/src/main/scala/config_ygjk.scala

package cute

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import cute.Bundles._
// import boom.acc._

trait YGJKParameters{
    val accNum = 1

    val JKDataNum = 16 //数据接口bufferLine个数
    val dataNum = 16
    val dataWidth = 32
//    val sourceNum = 16
    val sourceNum = 32
    val addrWidth = 64
    val ygjk_memWidth = 64   //单位byte,一个访存请求的数据量
    val regWidth = 64
}

class AccReq  extends Bundle with YGJKParameters{
    val addr = UInt(addrWidth.W)
    val cmd = UInt(1.W) //0-R 1-W
    val data = Vec(JKDataNum,Bits(dataWidth.W))   // 写数据, 也是16*32
}

class YGJKCommand extends Bundle{
  val acc_req_a = Flipped(Decoupled(new AccReq))
  val acc_req_b = Flipped(Decoupled(new AccReq))
  val req_id = Output(UInt((5+1).W))
}

class YGJKBuffer extends Bundle with YGJKParameters{
  val data = Vec(JKDataNum,UInt(dataWidth.W))   // 读取的信息 16*32 = 512bit = 64byte
  val id = UInt(6.W)
}

class MreleaseIO(implicit p: Parameters) extends CuteBundle {
  val msyncRd = Vec(CuteMsyncRegs, Bool())
}

class YGJKControl(implicit p: Parameters) extends CuteBundle{
  val reset = Output(Bool())
  val amuCtrl = Decoupled(new AmuCtrlIO)
  val mrelease = Flipped(Decoupled(new MreleaseIO))
}

class YGJKIO(implicit p: Parameters) extends CuteBundle {
  val cmd     = new YGJKCommand   // 访存请求
  val buffer0  = Valid(new YGJKBuffer)    // 数据返回通道
  val buffer1 = Valid(new YGJKBuffer)
  val ctl     = new YGJKControl   // 控制命令通道
}

case object BuildYGAC extends Field[Parameters => MyACCModule]
abstract class MyACCModule(implicit p: Parameters) extends CuteModule with YGJKParameters{
   val io = IO(Flipped(new YGJKIO))  
}
