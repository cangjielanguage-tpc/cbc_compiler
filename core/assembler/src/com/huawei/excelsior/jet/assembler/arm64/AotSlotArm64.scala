/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.arm64

import com.huawei.excelsior.jet.assembler.Width.W64
import com.huawei.excelsior.jet.assembler.Fixup
import com.huawei.excelsior.jet.assembler.arm64.Enums.AddSubOp.ADD
import com.huawei.excelsior.jet.assembler.arm64.Enums.MemOp.LD
import com.huawei.excelsior.jet.assembler.arm64.IRegister.X.{IP0, IP1}
import com.huawei.excelsior.jet.assembler.arm64.immediates.ShiftedImm12
import com.huawei.excelsior.jet.assembler.cbc.AotSlot
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.MethodReference
import com.huawei.excelsior.jet.assembler.fixups.RelocationKind.{ARM64_ADD_IMM_LO12, ARM64_ADRP_IMM}
import com.huawei.excelsior.jet.assembler.fixups.Relocation

/** The address of a `slot_table` entry, then a load from it, in three
  * instructions.
  *
  * aarch64 has no indirect call through memory, so the call site builds the
  * slot address, loads it, and the caller follows with `blr IP1`.
  *
  * The load takes the slot offset as an unsigned immediate scaled by 8, which
  * is a plain field of the instruction word: it needs no relocation, only a
  * write once the slot is known. It caps the table at 2047 entries. `IP0`/`IP1`
  * are the intra-procedure-call scratch registers, which is exactly what the
  * call sequence may clobber.
  */
private[arm64] final class AotSlotArm64(target: MethodReference) extends AotSlot(12, target) {
  override def resolve(converter: Relocation.Converter): Unit = {
    segment.setW32(position, Bits.adrp(IP0, 0))
    converter.send(position, ARM64_ADRP_IMM, table)

    // TODO: fold the low 12 bits into the load with R_AARCH64_LDST64_ABS_LO12_NC
    // and drop the `add`, once the relocation exists.
    segment.setW32(position + 4, Bits.addSub(ADD, IP0, IP0, ShiftedImm12.encode(0)))
    converter.send(position + 4, ARM64_ADD_IMM_LO12, table)

    segment.setW32(position + 8, Bits.loadStoreReg(LD, W64, IP1, Arg.M(IP0, slot * 16 + 8)))
  }

  override protected def guts = Fixup.seq(target)
}
