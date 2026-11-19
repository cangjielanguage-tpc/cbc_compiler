/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.objfile.elf

import com.huawei.excelsior.common.Arch

/** AArch64 relocation types, as defined by the ELF for the ARM 64-bit
  * Architecture supplement.
  *
  * Only the ones a code generator can plausibly emit are listed; adding a
  * missing one is a one-line change.
  */
enum Arm64Relocation(val code: Int) extends Elf64Relocation {

  def arch: Arch = Arch.ARM64

  /** `S + A`, absolute 64-bit. */
  case R_AARCH64_ABS64 extends Arm64Relocation(257)

  /** `S + A`, absolute 32-bit. */
  case R_AARCH64_ABS32 extends Arm64Relocation(258)

  /** `S + A - P`, 32-bit PC-relative. */
  case R_AARCH64_PREL32 extends Arm64Relocation(261)

  /** `Page(S + A) - Page(P)`, encoded into the `ADRP` immediate. */
  case R_AARCH64_ADR_PREL_PG_HI21 extends Arm64Relocation(275)

  /** Low 12 bits of `S + A`, encoded into an `ADD` immediate. */
  case R_AARCH64_ADD_ABS_LO12_NC extends Arm64Relocation(277)

  /** `S + A - P`, encoded into the `B` immediate. */
  case R_AARCH64_JUMP26 extends Arm64Relocation(282)

  /** `S + A - P`, encoded into the `BL` immediate. */
  case R_AARCH64_CALL26 extends Arm64Relocation(283)
}
