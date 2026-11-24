/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.jet.assembler.arm64.IRegister.X
import com.huawei.excelsior.jet.assembler.arm64.IRegister.X.{IP0, X0, X1, X2, X3}

/** The integer part of the AAPCS64 ABI on arm64.
  *
  * `IP0` is the intra-procedure-call scratch register, which any callee may
  * clobber, so it is free to use when a move cycle has to be broken.
  */
private final class Arm64CallConv extends CallConv[X] {
  override def abi: ABI = ABI.Aapcs64

  override def intArgs: IndexedSeq[X] = IndexedSeq(X0, X1, X2, X3)

  override def intReturns: IndexedSeq[X] = IndexedSeq(X0, X1)

  override def scratch: X = IP0
}
