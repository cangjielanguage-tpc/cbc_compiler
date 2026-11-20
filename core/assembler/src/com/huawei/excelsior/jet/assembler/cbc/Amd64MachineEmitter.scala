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
import com.huawei.excelsior.jet.assembler.amd64.GPR.{R11, RAX, RDI, RSI}
import com.huawei.excelsior.jet.assembler.amd64.{AddrMode, Assembler, IntelWidth}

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

  /** The descriptor stores 32-bit offsets, which must be sign-extended before
    * they can be added to an address. `RAX` is the assembler's scratch
    * register for expressions like this.
    */
  override def leaArgPlusField(index: Int, descriptor: Symbol, offset: Int): Unit = {
    val reg = arg(index)
    gen.lea(reg, AddrMode.M(descriptor))
    gen.movsxd(RAX, AddrMode.M(IntelWidth.DWORD, descriptor, offset))
    gen.add(reg, RAX)
  }

  override def call(symbol: Symbol): Unit = gen.call(symbol)

  /** `R11` is caller-saved and holds neither an argument nor the return value,
    * so it is free to park the return address on.
    */
  override def alignStackAroundCall(): Unit = {
    gen.push(R11)
    gen.pop(R11)
  }

  override def ret(): Unit = gen.ret()

  private def arg(index: Int) = index match {
    case 0 => RDI
    case 1 => RSI
    case other => throw new IllegalArgumentException(s"amd64 argument $other not supported")
  }
}
