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

// The standalone top.v writer is adapted from Shiyi Wang's OpenCUTE
// generator and Jinpeng Ye's call to emit the top module.
// https://github.com/OpenCUTE/cute-fpe/blob/df70827ef5c6147c63289f7f6a1a80a1c3436e23/fpe/src/main/scala/top/main.scala#L11-L15

package cute

import chisel3._
import chisel3.experimental._
import org.chipsalliance.cde.config.Parameters
import java.io.{File, PrintWriter}

/** Emits the default legacy FPE wrapper for the standalone Verilator flow. */
object Main extends App {
  val writer = new PrintWriter(new File("top.v"))
  try {
    writer.write(getVerilogString(new top()(Parameters.empty)))
  } finally {
    writer.close()
  }
}
