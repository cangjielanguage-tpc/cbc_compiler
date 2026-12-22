/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.objfile.elf

import com.huawei.excelsior.common.Arch
import com.huawei.excelsior.objfile.ObjectFile.RelocationKind

/** A relocation kind that an ELF writer can encode.
  *
  * Each architecture numbers its relocations independently, so the kind also
  * says which architecture it belongs to. [[Elf64Writer]] checks that a file
  * is not built from kinds of a different machine than its own.
  */
trait Elf64Relocation extends RelocationKind {

  /** Relocation type as it appears in the low half of `r_info`. */
  def code: Int

  /** Architecture whose numbering [[code]] belongs to. */
  def arch: Arch
}
