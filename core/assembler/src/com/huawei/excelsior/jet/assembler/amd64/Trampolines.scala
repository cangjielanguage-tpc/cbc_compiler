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
  * A slot starts out pointing at a stub. The stub hands the slot index to the
  * universal trampoline in a scratch register and branches to it, and the
  * trampoline jumps through the code address of the handle the slot holds.
  * Both are a fixed number of bytes: a slot's stale target is replaced by a
  * fixed stride the interpreter writes into, and by a branch the object writer
  * resolves without knowing the slot.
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

  /** Emit the trampoline every stub of a unit branches to.
    *
    * It builds `&slot_table[index]` in three instructions. `lea` loads the
    * table address, RIP-relative, so its displacement is an `OFFS32` addend.
    * The index is scaled by `shl` rather than by the `lea` scale field, which
    * encodes 1, 2, 4 and 8 only, and a slot is 16 bytes; the stub wrote `eax`,
    * so the shift sees the index alone.
    *
    * The handle is then read from the slot and jumped through. `r11` still
    * holds `&slot_table[index]` at the jump, which the self-healing wrapper
    * writes back through.
    */
  def universal(asm: Assembler, slotTable: Symbol): Unit = {
    asm.lea(R11, M(slotTable))
    asm.shl(RAX, 4)
    asm.add(R11, RAX)
    asm.mov(RAX, M(R11))
    asm.jmp(M(RAX, CodeAddrOffset))
  }
}
