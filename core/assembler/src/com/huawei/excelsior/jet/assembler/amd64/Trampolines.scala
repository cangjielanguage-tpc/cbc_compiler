/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.amd64

import com.huawei.excelsior.jet.assembler.amd64.AddrMode.M
import com.huawei.excelsior.jet.assembler.amd64.GPR.{RAX, R11}
import com.huawei.excelsior.jet.assembler.amd64.Register32.EAX
import com.huawei.excelsior.jet.assembler.{Label, Symbol}

/** The trampolines of the AOT call path, emitted through [[Assembler]].
  *
  * A slot starts out pointing at a stub, which hands the slot index to the
  * universal trampoline in `rax`. Both are a fixed number of bytes, because a
  * slot's stale target is replaced by a stride the interpreter writes into.
  */
object Trampolines {

  /** `mov eax, index` then `jmp trampoline`. */
  val StubSize = 10

  /** Offset of the code address inside a function handle, shared with the
    * interpreter through `FUNCTION_HANDLE_CODE_ADDR_OFFSET`.
    */
  val CodeAddrOffset = 24

  /** Emit one stub, branching to `trampoline` with the slot index in `rax`.
    *
    * The index is loaded into `eax`, not `rax`: writing the 32-bit register
    * clears the upper half, and it is five bytes instead of ten.
    */
  def stub(asm: Assembler, index: Int, trampoline: Label): Unit = {
    assert(index >= 0, s"negative slot index: $index")
    val start = asm.currentPosition
    asm.mov(EAX, index.toLong)
    asm.jmp(trampoline)
    val size = asm.currentPosition - start
    assert(size == StubSize, s"trampoline stub is $size bytes, expected $StubSize")
  }

  /** Emit the trampoline every stub of a unit branches to. */
  def universal(asm: Assembler, slotTable: Symbol): Unit = {
    asm.lea(R11, M(slotTable)) // r11 <- &slot_table, RIP-relative
    // A slot is 16 bytes and the `lea` scale field encodes 1, 2, 4 and 8 only.
    // The stub wrote `eax`, so the shift sees the index alone.
    asm.shl(RAX, 4)
    asm.add(R11, RAX) // r11 <- &slot_table[index]
    asm.mov(RAX, M(R11)) // rax <- slot_table[index].fuh
    asm.jmp(M(RAX, CodeAddrOffset)) // jmp [rax + codeAddr]; r11 survives for the wrapper
  }
}
