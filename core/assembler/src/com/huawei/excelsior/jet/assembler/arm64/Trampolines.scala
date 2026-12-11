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
  * A slot starts out pointing at a stub. The stub hands the slot index to the
  * universal trampoline in `x9` and branches to it, and the trampoline jumps
  * through the code address of the handle the slot holds. Both are a fixed
  * number of bytes: a slot's stale target is replaced by a fixed stride the
  * interpreter writes into, and by a branch the object writer resolves without
  * knowing the slot.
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
    assert((index & ~0xffff) == 0, s"slot index does not fit MOVZ: $index")
    val start = asm.currentPosition
    asm.movz(X9, index, 0)
    asm.b(trampoline)
    val size = asm.currentPosition - start
    assert(size == StubSize, s"trampoline stub is $size bytes, expected $StubSize")
  }

  /** Emit the trampoline every stub of a unit branches to.
    *
    * `adr` builds `&slot_table[index]` from `adrp`/`add`, the same symbol
    * addressing an external reference uses. The scaled add applies the 16-byte
    * slot stride, because a load's scaled immediate caps at 32760 and a table
    * of more than 2047 slots would overflow it; `x9` is zero extended, so the
    * shift is exact.
    *
    * The handle is then read from the slot into `x9` and branched through the
    * code address. `x11` still holds `&slot_table[index]` at the branch, which
    * the self-healing wrapper writes back through.
    */
  def universal(asm: Assembler, slotTable: Symbol): Unit = {
    asm.adr(X11, slotTable)
    asm.add(X11, X11, R(X9, LSL, 4))
    asm.ldr(X9, M(X11, 0))
    asm.ldr(X10, M(X9, CodeAddrOffset))
    asm.br(X10)
  }
}
