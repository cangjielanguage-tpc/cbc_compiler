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
import com.huawei.excelsior.jet.assembler.arm64.Assembler
import com.huawei.excelsior.jet.assembler.arm64.Arg.M
import com.huawei.excelsior.jet.assembler.arm64.IRegister.X
import com.huawei.excelsior.jet.assembler.arm64.IRegister.X.{IP1, LR, SP, X29}
import com.huawei.excelsior.jet.assembler.arm64.MemAddrMode.{POST_IDX, PRE_IDX}
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.MethodReference
import com.huawei.excelsior.jet.assembler.cbc.Register.IR

/** arm64 implementation of [[MachineEmitter]].
  *
  * The integer argument registers start at `x0`, which is also where an
  * integer is returned, so the value CBC leaves in `IR1` needs no move.
  */
private final class Arm64MachineEmitter extends MachineEmitter {
  override protected type Gen = Assembler
  override protected val gen = new Assembler

  override protected type Reg = X
  override protected def conv: CallConv[X] = new Arm64CallConv

  override def arch: Arch = Arch.ARM64

  override def leaArg(symbol: Symbol, index: Int): Unit = gen.adr(conv.intArgs(index), symbol)

  override def call(symbol: Symbol): Unit = gen.bl(symbol)

  /** The stub calls the registrar, and `bl` overwrites the link register, so
    * the return address has to be spilled. The pair of 64-bit registers keeps
    * the stack pointer 0 mod 16, which is what a call instruction expects.
    */
  override def prologue(): Unit = gen.stp(X29, LR, M(PRE_IDX, SP, -16))

  override def ret(): Unit = {
    gen.ldp(X29, LR, M(POST_IDX, SP, 16))
    gen.ret(LR)
  }

  /** `movz`/`movn`/`orr` cover the common immediates in one instruction; any
    * other 64-bit value is built from its 16-bit chunks, `movz` setting the
    * lowest one and `movk` inserting the rest without disturbing it.
    */
  override def movi64(dst: IR, imm: Long): Unit = {
    val reg = home(dst)
    if (!gen.tryMovImm(reg, imm)) {
      gen.movz(reg, (imm & 0xffff).toInt, 0)
      for (shift <- Seq(16, 32, 48)) {
        val chunk = ((imm >>> shift) & 0xffff).toInt
        if (chunk != 0) {
          gen.movk(reg, chunk, shift)
        }
      }
    }
  }

  /** The slot load leaves the callee in `ip1`, which `blr` then reaches;
    * aarch64 has no indirect call through memory.
    */
  override def callSlot(target: MethodReference): Unit = {
    gen.aotSlot(target)
    gen.blr(IP1)
  }

  override protected def move(dst: X, src: X): Unit = gen.mov(dst, src)

  override def trampolineStubSize: Int = Arm64MachineEmitter.TrampolineStubSize

  override def trampolineStub(index: Int, toTrampoline: Int): Unit =
    gen.trampolineStub(index, toTrampoline)

  override def universalTrampoline(slotTable: Symbol): Unit = gen.universalTrampoline(slotTable)
}

private object Arm64MachineEmitter {

  /** `movz x9, index` then `b trampoline`, which matches `AOT_TRAMP_SIZE` in
    * the engine.
    */
  val TrampolineStubSize = 8
}
