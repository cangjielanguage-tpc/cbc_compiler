/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.common.Arch
import com.huawei.excelsior.jet.assembler.Symbol
import com.huawei.excelsior.jet.assembler.arm64.IRegister.X.{X0, X1, X2}
import com.huawei.excelsior.jet.assembler.arm64.{Arg, Assembler, ShiftMode}

/** arm64 implementation of [[MachineEmitter]].
  *
  * The integer argument registers start at `X0`, which is also where an
  * integer is returned, so the value CBC leaves in `IR1` needs no move.
  */
private final class Arm64MachineEmitter extends MachineEmitter {
  override protected type Gen = Assembler
  override protected val gen = new Assembler

  override def arch: Arch = Arch.ARM64

  override def leaArg(symbol: Symbol, index: Int): Unit = gen.adr(arg(index), symbol)

  /** A 32-bit offset is sign-extended by `ldrsw`, then added to the descriptor
    * with an ordinary pair add.
    */
  override def leaArgPlusField(index: Int, descriptor: Symbol, offset: Int): Unit = {
    gen.adr(X2, descriptor)
    gen.ldrsw(X2, Arg.M(X2, offset))
    gen.add(arg(index), X2, Arg.R(X2, ShiftMode.LSL, 0))
  }

  override def call(symbol: Symbol): Unit = gen.bl(symbol)

  /** arm64 requires the stack pointer to be 16-byte aligned at a call, which
    * the ABI already guarantees on method entry, so nothing is needed here.
    */
  override def alignStackAroundCall(): Unit = ()

  override def ret(): Unit = gen.ret()

  private def arg(index: Int) = index match {
    case 0 => X0
    case 1 => X1
    case other => throw new IllegalArgumentException(s"arm64 argument $other not supported")
  }
}
