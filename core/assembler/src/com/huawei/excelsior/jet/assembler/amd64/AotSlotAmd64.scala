/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.amd64

import com.huawei.excelsior.jet.assembler.Fixup
import com.huawei.excelsior.jet.assembler.Width.W32
import com.huawei.excelsior.jet.assembler.cbc.AotSlot
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.MethodReference
import com.huawei.excelsior.jet.assembler.fixups.Relocation
import com.huawei.excelsior.jet.assembler.fixups.RelocationKind.OFFS32

/** `call qword ptr [rip + slot_table + 16 * s + 8]`, six bytes.
  *
  * The whole call site is this one instruction: it reads `slot_table[s].target`
  * and calls it, so no register is clobbered and no other instruction is
  * needed.
  *
  * The displacement is RIP-relative, so the first two bytes are the opcode and
  * the field at `+2` is a plain `OFFS32` addend: the slot offset less the
  * distance from the field to the end of the instruction.
  */
private[amd64] final class AotSlotAmd64(target: MethodReference) extends AotSlot(6, target) {
  override def resolve(converter: Relocation.Converter): Unit = {
    // FF 15: call r/m64, mod=00, reg=010, rm=101 (RIP-relative).
    segment.setByte(position, 0xff)
    segment.setByte(position + 1, 0x15)
    segment.setSigned(W32, position + 2, slot.toLong * 16 + 8 - 4)
    converter.send(position + 2, OFFS32, table)
  }

  override protected def guts = Fixup.seq(target)
}
