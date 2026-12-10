/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.amd64

import com.huawei.excelsior.jet.assembler.Fixup
import com.huawei.excelsior.jet.assembler.Symbol
import com.huawei.excelsior.jet.assembler.Width.W32
import com.huawei.excelsior.jet.assembler.fixups.FixedSizeFixup
import com.huawei.excelsior.jet.assembler.fixups.Relocation
import com.huawei.excelsior.jet.assembler.fixups.RelocationKind.OFFS32

/** The trampoline every slot stub of a unit jumps to, with the slot index in
  * `rax`, in five instructions.
  *
  * `lea`/`add` build `&slot_table[index]`. The index is scaled by `shl` rather
  * than by the `lea` scale field, because that field encodes 1, 2, 4 and 8 only,
  * and a slot is 16 bytes. The stub writes `eax`, so the upper half of `rax` is
  * zero and the shift operates on the index alone.
  *
  * The handle is then read from the slot and jumped through: the code address is
  * the one field of the handle a call site may reach, and it is what the
  * self-healing wrapper and the prepared body are behind. `r11` still holds
  * `&slot_table[index]` at the jump, which the wrapper writes back through.
  *
  * `lea`'s displacement is RIP-relative, so it is an `OFFS32` addend: the
  * distance from the field to the end of the instruction is subtracted.
  */
private[amd64] final class UniversalTrampolineAmd64(slotTable: Symbol) extends FixedSizeFixup(20) {
  override def resolve(converter: Relocation.Converter): Unit = {
    // 4C 8D 1D: lea r11, [rip + disp32]
    segment.setByte(position, 0x4c)
    segment.setByte(position + 1, 0x8d)
    segment.setByte(position + 2, 0x1d)
    segment.setSigned(W32, position + 3, -4)
    converter.send(position + 3, OFFS32, slotTable)

    // 48 C1 E0 04: shl rax, 4
    segment.setByte(position + 7, 0x48)
    segment.setByte(position + 8, 0xc1)
    segment.setByte(position + 9, 0xe0)
    segment.setByte(position + 10, 0x04)

    // 49 01 C3: add r11, rax
    segment.setByte(position + 11, 0x49)
    segment.setByte(position + 12, 0x01)
    segment.setByte(position + 13, 0xc3)

    // 49 8B 03: mov rax, [r11]
    segment.setByte(position + 14, 0x49)
    segment.setByte(position + 15, 0x8b)
    segment.setByte(position + 16, 0x03)

    // FF 60 18: jmp qword ptr [rax + 24], the code address of the handle.
    segment.setByte(position + 17, 0xff)
    segment.setByte(position + 18, 0x60)
    segment.setByte(position + 19, UniversalTrampolineAmd64.CodeAddrOffset)
  }

  override protected def guts = Fixup.seq(slotTable)
}

private[amd64] object UniversalTrampolineAmd64 {

  /** Offset of the code address inside a function handle. Shared with the
    * interpreter through `FUNCTION_HANDLE_CODE_ADDR_OFFSET`.
    */
  val CodeAddrOffset = 24
}
