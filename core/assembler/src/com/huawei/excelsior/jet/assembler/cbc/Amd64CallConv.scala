/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.jet.assembler.amd64.GPR
import com.huawei.excelsior.jet.assembler.amd64.GPR.{R11, RAX, RCX, RDI, RDX, RSI}

/** The integer part of the SysV ABI on amd64.
  *
  * `R11` is caller-saved and holds nothing machine code cares about, so it is
  * free to use when a move cycle has to be broken.
  */
private final class Amd64CallConv extends CallConv[GPR] {
  override def abi: ABI = ABI.SysV

  override def intArgs: IndexedSeq[GPR] = IndexedSeq(RDI, RSI, RDX, RCX)

  /** The second return register is unused so far, but the ABI defines it and
    * the mapping is shared with the argument registers.
    */
  override def intReturns: IndexedSeq[GPR] = IndexedSeq(RAX, RDX)

  override def scratch: GPR = R11
}
