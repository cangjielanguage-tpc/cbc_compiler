/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.objfile.elf

import com.huawei.excelsior.common.Arch

/** x86-64 relocation types, as defined by the System V ABI.
  *
  * Only the ones a code generator can plausibly emit are listed; adding a
  * missing one is a one-line change.
  */
enum Amd64Relocation(val code: Int) extends Elf64Relocation {

  def arch: Arch = Arch.AMD64

  /** `S + A`, absolute 64-bit. */
  case R_X86_64_64 extends Amd64Relocation(1)

  /** `S + A - P`, 32-bit PC-relative. */
  case R_X86_64_PC32 extends Amd64Relocation(2)

  /** Like `PC32`, but the linker may route the call through a PLT stub. */
  case R_X86_64_PLT32 extends Amd64Relocation(4)

  /** `S + A`, absolute 32-bit, zero-extended. */
  case R_X86_64_32 extends Amd64Relocation(10)

  /** `S + A`, absolute 32-bit, sign-extended. */
  case R_X86_64_32S extends Amd64Relocation(11)

  /** `S + A - P`, 64-bit PC-relative. */
  case R_X86_64_PC64 extends Amd64Relocation(24)
}
