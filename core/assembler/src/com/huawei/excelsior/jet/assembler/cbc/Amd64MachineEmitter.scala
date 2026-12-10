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
import com.huawei.excelsior.jet.assembler.amd64.GPR
import com.huawei.excelsior.jet.assembler.amd64.GPR.{RBP, RSP}
import com.huawei.excelsior.jet.assembler.amd64.{AddrMode, Assembler}
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.MethodReference
import com.huawei.excelsior.jet.assembler.cbc.Register.IR

/** amd64 implementation of [[MachineEmitter]].
  *
  * The integer argument registers start at `RDI`, and `RAX` is where an
  * integer is returned, so the value CBC leaves in `IR1` needs no move at all.
  */
private final class Amd64MachineEmitter extends MachineEmitter {
  override protected type Gen = Assembler
  override protected val gen = new Assembler

  override protected type Reg = GPR
  override protected def conv: CallConv[GPR] = new Amd64CallConv

  override def arch: Arch = Arch.AMD64

  override def leaArg(symbol: Symbol, index: Int): Unit =
    gen.lea(conv.intArgs(index), AddrMode.M(symbol))

  override def call(symbol: Symbol): Unit = gen.call(symbol)

  override def trampolineStubSize: Int = Amd64MachineEmitter.TrampolineStubSize

  override def trampolineStub(index: Int, toTrampoline: Int): Unit =
    gen.trampolineStub(index, toTrampoline)

  override def universalTrampoline(slotTable: Symbol): Unit = gen.universalTrampoline(slotTable)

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

  override def movi64(dst: IR, imm: Long): Unit = gen.mov(home(dst), imm)

  /** The slot load and the call are one instruction: the call reads
    * `slot_table[s].target` and calls it directly.
    */
  override def callSlot(target: MethodReference): Unit = gen.aotSlot(target)

  override protected def move(dst: GPR, src: GPR): Unit = gen.mov(dst, src)
}

private object Amd64MachineEmitter {

  /** `mov eax, index` then `jmp trampoline`, which matches
    * `AOT_TRAMP_SIZE` in the engine.
    */
  val TrampolineStubSize = 10
}
