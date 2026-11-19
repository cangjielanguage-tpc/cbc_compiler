/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.objfile.elf

import com.huawei.excelsior.common.Arch
import com.huawei.excelsior.objfile.*
import xscala.io.ByteBuffer

import java.nio.file.{Files, Paths}

/** Developer harness: builds reference objects through the model and the
  * writer and drops them on disk for external tools to inspect.
  *
  * This is deliberately a `main` and not a `*Suite`: it writes files, and the
  * unit tests in this module must stay free of I/O. Run it with
  *
  * {{{
  *   sbt "objfile/Test/runMain com.huawei.excelsior.objfile.elf.WriterHarness <dir>"
  * }}}
  *
  * The produced objects are meant to be diffed against the hand-written
  * `as`-based references with `samples/compare.py`.
  */
object WriterHarness {

  private def le32(v: Int): Array[Byte] = {
    Array[Byte]((v & 0xff).toByte, ((v >> 8) & 0xff).toByte,
      ((v >> 16) & 0xff).toByte, ((v >> 24) & 0xff).toByte)
  }

  private def le32Ints(v: Int): Seq[Int] = {
    Seq(v & 0xff, (v >> 8) & 0xff, (v >> 16) & 0xff, (v >> 24) & 0xff)
  }

  /** The minimal unit of `samples/01-minimal-unit`, expressed through the
    * model. Every offset below mirrors that sample's `unit.s`.
    */
  def minimalUnit(): ObjectFile = {
    val file = new ObjectFile(Arch.AMD64)

    // .text: def_table (2 x int32 offsets), then add and sub.
    // The entries are intra-section and therefore resolved here, in a scratch
    // buffer, the same way the assembler resolves them before the writer runs.
    val textBuf = new ByteBuffer
    textBuf.putZeroes(8) // def_table, filled in below
    textBuf.align(16)
    val addOff = textBuf.length.toLong
    textBuf.putBytes(Array[Byte](0x48, 0x8d.toByte, 0x04, 0x37, 0xc3.toByte))
    textBuf.align(16)
    val subOff = textBuf.length.toLong
    textBuf.putBytes(Array[Byte](0x48, 0x89.toByte, 0xf8.toByte,
      0x48, 0x29, 0xf0.toByte, 0xc3.toByte))
    textBuf.setBytes(0, le32Ints(addOff.toInt))
    textBuf.setBytes(4, le32Ints(subOff.toInt))

    val text = file.section(".text", SectionKind.Text, 16)
    val defTable = new Symbol("def_table")
    val add = new Symbol("add", Binding.Global, SymbolType.Func, size = 5)
    val sub = new Symbol("sub", Binding.Global, SymbolType.Func, size = 7)
    text.putBytes(textBuf.toByteArray)
    text.defineSymbolAt(defTable, 0)
    text.defineSymbolAt(add, addOff)
    text.defineSymbolAt(sub, subOff)

    // .bss: the three interpreter-filled tables.
    val bss = file.bssSection(".bss", 8)
    val funcTable = new Symbol("func_table")
    bss.defineSymbol(funcTable)
    bss.reserve(16)
    val fuhTable = new Symbol("fuh_table")
    bss.defineSymbol(fuhTable)
    bss.reserve(16)
    val gvTable = new Symbol("gv_table")
    bss.defineSymbol(gvTable)
    bss.reserve(8)

    // .init: the register call, no ret and no alignment.
    val init = file.section(".init", SectionKind.Text, 1)
    val initSym = new Symbol("cj_unit_init", Binding.Global, SymbolType.Func, size = 12)
    init.defineSymbol(initSym)
    init.putBytes(Array[Byte](
      0x48, 0x8d.toByte, 0x3d, 0, 0, 0, 0, // lea desc(%rip), %rdi
      0xe8.toByte, 0, 0, 0, 0              // call cj_register_unit@PLT
    ))

    val runtime = file.symbol("cj_register_unit", Binding.Global)

    // .cjinit_info: seven int32 fields, then the unit name inline.
    val desc = file.section(".cjinit_info", SectionKind.RData, 4)
    val descSym = new Symbol("desc", Binding.Local, SymbolType.Object, size = 44)
    val name = new Symbol("name", Binding.Local)
    desc.defineSymbolAt(descSym, 0)
    // Field 0 is the name offset: the name lives in this same section, so the
    // assembler resolves `name - desc` to a constant and emits no relocation.
    desc.putBytes(le32(28))
    desc.putZeroes(16)
    desc.putBytes(le32(2)) // N, informational
    desc.putBytes(le32(1)) // M, informational
    desc.defineSymbol(name)
    desc.putBytes("01-minimal-unit\u0000".getBytes("UTF-8"))

    // Each field stores target - desc. A PC32 relocation computes S + A - P,
    // and P is the field's own address (desc + fieldOffset), so the addend has
    // to be exactly the field offset to cancel it out.
    val fields = Seq((4, defTable), (8, funcTable), (12, fuhTable), (16, gvTable))
    for ((offset, target) <- fields) {
      desc.reloc(offset, Amd64Relocation.R_X86_64_PC32, BySymbol(target), offset)
    }

    init.reloc(3, Amd64Relocation.R_X86_64_PC32, BySymbol(descSym), -4)
    init.reloc(8, Amd64Relocation.R_X86_64_PLT32, BySymbol(runtime), -4)

    file
  }

  def main(args: Array[String]): Unit = {
    val dir = Paths.get(if (args.nonEmpty) args(0) else ".")
    Files.createDirectories(dir)

    val out = dir.resolve("gen.o")
    Files.write(out, Elf64Writer.write(minimalUnit()))
    println(s"wrote $out")
  }
}
