/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.objfile.elf

import com.huawei.excelsior.common.Arch

/** System V ABI constants and structure sizes shared by [[Elf64Writer]] and
  * [[Elf64Reader]].
  */
private[elf] object Elf64Constants {

  val EI_NIDENT = 16
  val ELFCLASS64 = 2
  val ELFDATA2LSB = 1
  val EV_CURRENT = 1
  val ELFOSABI_NONE = 0

  val ET_REL = 1

  val SHT_NULL = 0
  val SHT_PROGBITS = 1
  val SHT_SYMTAB = 2
  val SHT_STRTAB = 3
  val SHT_RELA = 4
  val SHT_NOBITS = 8
  val SHT_INIT_ARRAY = 14

  val SHF_WRITE = 0x1L
  val SHF_ALLOC = 0x2L
  val SHF_EXECINSTR = 0x4L
  val SHF_INFO_LINK = 0x40L

  val SHN_UNDEF = 0
  val SHN_ABS = 0xfff1

  val STB_LOCAL = 0
  val STB_GLOBAL = 1

  val EM_AMD64 = 62
  val EM_ARM64 = 183

  /** Sizes of the ELF64 structures this format is made of. */
  val EHDR_SIZE = 64
  val SHDR_SIZE = 64
  val SYM_SIZE = 24
  val RELA_SIZE = 24

  /** Value of `e_machine` for `arch`, per the System V ABI register of machine
    * identifiers.
    */
  def machineOf(arch: Arch): Int = arch match {
    case Arch.AMD64 => EM_AMD64
    case Arch.ARM64 => EM_ARM64
    case Arch.CBC =>
      throw new IllegalArgumentException(s"$arch is not an ELF machine")
  }
}
