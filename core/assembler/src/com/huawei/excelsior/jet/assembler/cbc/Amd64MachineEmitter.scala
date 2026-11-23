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
import com.huawei.excelsior.jet.assembler.amd64.GPR.{RBP, RDI, RSI, RSP}
import com.huawei.excelsior.jet.assembler.amd64.{AddrMode, Assembler}

/** amd64 implementation of [[MachineEmitter]].
  *
  * The integer argument registers start at `RDI`, and `RAX` is where an
  * integer is returned, so the value CBC leaves in `IR1` needs no move at all.
  */
private final class Amd64MachineEmitter extends MachineEmitter {
  override protected type Gen = Assembler
  override protected val gen = new Assembler

  override def arch: Arch = Arch.AMD64

  override def leaArg(symbol: Symbol, index: Int): Unit =
    gen.lea(arg(index), AddrMode.M(symbol))

  override def call(symbol: Symbol): Unit = gen.call(symbol)

  /** `RBP` is callee-saved, so it is the one register the frame must preserve;
    * pushing it also moves the stack pointer from 8 mod 16 to 0 mod 16.
    */
  override def prologue(): Unit = {
    gen.push(RBP)
    gen.mov(RBP, RSP)
  }

  override def ret(): Unit = {
    gen.mov(RSP, RBP)
    gen.pop(RBP)
    gen.ret()
  }

  private def arg(index: Int) = index match {
    case 0 => RDI
    case 1 => RSI
    case other => throw new IllegalArgumentException(s"amd64 argument $other not supported")
  }
}
