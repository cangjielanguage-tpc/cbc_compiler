/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.arm64

import com.huawei.excelsior.jet.assembler.Fixup
import com.huawei.excelsior.jet.assembler.Symbol
import com.huawei.excelsior.jet.assembler.Width.W64
import com.huawei.excelsior.jet.assembler.arm64.Enums.AddSubOp.ADD
import com.huawei.excelsior.jet.assembler.arm64.Enums.MemOp.LD
import com.huawei.excelsior.jet.assembler.arm64.IRegister.X.{X9, X10, X11}
import com.huawei.excelsior.jet.assembler.arm64.ShiftMode.LSL
import com.huawei.excelsior.jet.assembler.arm64.immediates.ShiftedImm12
import com.huawei.excelsior.jet.assembler.fixups.FixedSizeFixup
import com.huawei.excelsior.jet.assembler.fixups.Relocation
import com.huawei.excelsior.jet.assembler.fixups.RelocationKind.{ARM64_ADD_IMM_LO12, ARM64_ADRP_IMM}

/** The trampoline every slot stub of a unit branches to, with the slot index in
  * `x9`, in six instructions.
  *
  * `adrp`/`add` build `&slot_table[index]` -- the same symbol addressing `adr`
  * uses for an external symbol, for the reason given in [[Fixups.FuhSlot]]. The
  * scaled add applies the 16-byte slot stride, because a load's scaled
  * immediate caps at 32760 and a table of more than 2047 slots would overflow
  * it; `9` is zero extended, so the shift is exact.
  *
  * The handle is then read from the slot into `x9` and branched through the
  * code address, the one field of the handle a call site may reach, which is
  * what the self-healing wrapper and the prepared body are behind. `x11` still
  * holds `&slot_table[index]` at the branch, which the wrapper writes back
  * through.
  */
private[arm64] final class UniversalTrampolineArm64(slotTable: Symbol) extends FixedSizeFixup(24) {
  override def resolve(converter: Relocation.Converter): Unit = {
    segment.setW32(position, Bits.adrp(X11, 0))
    converter.send(position, ARM64_ADRP_IMM, slotTable)

    segment.setW32(position + 4, Bits.addSub(ADD, X11, X11, ShiftedImm12.encode(0)))
    converter.send(position + 4, ARM64_ADD_IMM_LO12, slotTable)

    // add x11, x11, x9, lsl #4
    segment.setW32(position + 8, Bits.addSub(ADD, X11, X11, Arg.R(X9, LSL, 4)))

    // ldr x9, [x11] -- the function handle of the slot.
    segment.setW32(position + 12, Bits.loadStoreReg(LD, W64, X9, Arg.M(X11, 0)))

    // ldr x10, [x9, #24] -- its code address.
    segment.setW32(position + 16,
      Bits.loadStoreReg(LD, W64, X10, Arg.M(X9, UniversalTrampolineArm64.CodeAddrOffset)))

    segment.setW32(position + 20, Bits.br(X10))
  }

  override protected def guts = Fixup.seq(slotTable)
}

private[arm64] object UniversalTrampolineArm64 {

  /** Offset of the code address inside a function handle. Shared with the
    * interpreter through `FUNCTION_HANDLE_CODE_ADDR_OFFSET`.
    */
  val CodeAddrOffset = 24
}
