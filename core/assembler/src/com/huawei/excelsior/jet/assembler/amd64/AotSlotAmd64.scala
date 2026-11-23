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

/** `mov r11, [rip + func_table + slot * 8]`, seven bytes.
  *
  * `r11` is the scratch register the call sequence is allowed to clobber, and
  * the caller follows this load with `call r11`.
  *
  * The displacement is RIP-relative, so the first four bytes are the opcode
  * and the field at `+3` is a plain `OFFS32` addend: the slot offset less the
  * distance from the field to the end of the instruction.
  */
private[amd64] final class AotSlotAmd64(target: MethodReference) extends AotSlot(7, target) {
  override def resolve(converter: Relocation.Converter): Unit = {
    // 4C 8B 1D: REX.WR + mov r64, r/m64 + mod=00, reg=011, rm=101 (RIP-relative).
    segment.setByte(position, 0x4c)
    segment.setByte(position + 1, 0x8b)
    segment.setByte(position + 2, 0x1d)
    segment.setSigned(W32, position + 3, slot.toLong * 8 - 4)
    converter.send(position + 3, OFFS32, table)
  }

  override protected def guts = Fixup.seq(target)
}
