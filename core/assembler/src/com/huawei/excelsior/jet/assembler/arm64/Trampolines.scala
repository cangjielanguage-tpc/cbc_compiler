/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.arm64

import com.huawei.excelsior.jet.assembler.arm64.Arg.{M, R}
import com.huawei.excelsior.jet.assembler.arm64.IRegister.X.{X9, X10, X11}
import com.huawei.excelsior.jet.assembler.arm64.ShiftMode.LSL
import com.huawei.excelsior.jet.assembler.{Label, Symbol}

/** The trampolines of the AOT call path, emitted through [[Assembler]].
  *
  * A slot starts out pointing at a stub, which hands the slot index to the
  * universal trampoline in `x9`. Both are a fixed number of bytes, because a
  * slot's stale target is replaced by a stride the interpreter writes into.
  */
object Trampolines {

  /** `movz x9, index` then `b trampoline`. */
  val StubSize = 8

  /** Offset of the code address inside a function handle, shared with the
    * interpreter through `FUNCTION_HANDLE_CODE_ADDR_OFFSET`.
    */
  val CodeAddrOffset = 24

  /** Emit one stub, branching to `trampoline` with the slot index in `x9`.
    *
    * `movz` is one instruction as long as the index fits 16 bits, which the
    * scaled load offset of a slot caps at 2047.
    */
  def stub(asm: Assembler, index: Int, trampoline: Label): Unit = {
    assert(index >= 0 && (index & ~0xffff) == 0, s"slot index does not fit MOVZ: $index")
    val start = asm.currentPosition
    asm.movz(X9, index, 0)
    asm.b(trampoline)
    val size = asm.currentPosition - start
    assert(size == StubSize, s"trampoline stub is $size bytes, expected $StubSize")
  }

  /** Emit the trampoline every stub of a unit branches to. */
  def universal(asm: Assembler, slotTable: Symbol): Unit = {
    asm.adr(X11, slotTable) // x11 <- &slot_table, adrp + add
    // A slot is 16 bytes; a scaled load immediate caps at 32760, which a table
    // of more than 2047 slots would overflow. x9 is zero extended.
    asm.add(X11, X11, R(X9, LSL, 4))
    asm.ldr(X9, M(X11, 0)) // x9 <- slot_table[index].fuh
    asm.ldr(X10, M(X9, CodeAddrOffset)) // x10 <- fuh->codeAddr
    asm.br(X10) // x11 survives for the wrapper
  }
}
