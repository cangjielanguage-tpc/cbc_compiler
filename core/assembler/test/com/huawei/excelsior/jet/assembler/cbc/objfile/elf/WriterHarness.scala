/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc.objfile.elf

import com.huawei.excelsior.common.Arch
import com.huawei.excelsior.objfile.*
import com.huawei.excelsior.objfile.elf.*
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
  * `as`-based references with `samples/compare.py`. Both architectures are
  * emitted; the amd64 file keeps its `gen.o` name.
  */
object WriterHarness {

  private def le32(v: Int): Array[Byte] = {
    Array[Byte]((v & 0xff).toByte, ((v >> 8) & 0xff).toByte,
      ((v >> 16) & 0xff).toByte, ((v >> 24) & 0xff).toByte)
  }

  private def le32Ints(v: Int): Seq[Int] = {
    Seq(v & 0xff, (v >> 8) & 0xff, (v >> 16) & 0xff, (v >> 24) & 0xff)
  }

  /** The aarch64 no-operation, word `0xD503201F`. As a little-endian pair of
    * bytes on disk this reads `1f 20 03 d5`, which is what the reference
    * assembles for code alignment.
    */
  private val nop: Array[Byte] = le32(0xD503201F)

  /** The minimal unit of `samples/01-minimal-unit`, expressed through the
    * model. Every offset below mirrors that sample's `unit.s`.
    *
    * The layout is the same on both architectures: the descriptor stores
    * 32-bit offsets relative to itself, so the field contents and the addend
    * rule are identical. What differs is the instruction encoding and the
    * relocation numbering.
    */
  def minimalUnit(arch: Arch): ObjectFile = {
    val file = new ObjectFile(arch)

    // .text: def_table (2 x int32 offsets), then add and sub.
    // The entries are intra-section and therefore resolved here, in a scratch
    // buffer, the same way the assembler resolves them before the writer runs.
    val textBuf = new ByteBuffer
    textBuf.putZeroes(8) // def_table, filled in below

    // `as` fills code alignment with NOPs on aarch64 and with a multi-byte
    // pattern on amd64; the amd64 side keeps plain zero fill here because that
    // difference is already known and diffed.
    def alignCode(): Unit = {
      if (arch == Arch.ARM64) {
        while (textBuf.length % 16 != 0) {
          textBuf.putBytes(nop)
        }
      } else {
        textBuf.align(16)
      }
    }

    val addBody = arch match {
      case Arch.ARM64 => le32(0x0b010000) ++ le32(0xd65f03c0) // add w0, w0, w1; ret
      case _ => Array[Byte](0x48, 0x8d.toByte, 0x04, 0x37, 0xc3.toByte)
    }
    val subBody = arch match {
      case Arch.ARM64 => le32(0x4b010000) ++ le32(0xd65f03c0) // sub w0, w0, w1; ret
      case _ => Array[Byte](0x48, 0x89.toByte, 0xf8.toByte,
        0x48, 0x29, 0xf0.toByte, 0xc3.toByte)
    }

    alignCode()
    val addOff = textBuf.length.toLong
    textBuf.putBytes(addBody)
    alignCode()
    val subOff = textBuf.length.toLong
    textBuf.putBytes(subBody)
    textBuf.setBytes(0, le32Ints(addOff.toInt))
    textBuf.setBytes(4, le32Ints(subOff.toInt))

    val text = file.section(".text", SectionKind.Text, 16)
    val defTable = new Symbol("def_table")
    val add = new Symbol("add", Binding.Global, SymbolType.Func, size = addBody.length)
    val sub = new Symbol("sub", Binding.Global, SymbolType.Func, size = subBody.length)
    text.putBytes(textBuf.toByteArray)
    text.defineSymbolAt(defTable, 0)
    text.defineSymbolAt(add, addOff)
    text.defineSymbolAt(sub, subOff)

    // .bss: the four interpreter-filled tables.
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
    val typeTable = new Symbol("type_table")
    bss.defineSymbol(typeTable)
    bss.reserve(8)

    // .text continues with the init stub: an ordinary function, ret included.
    val initBody = arch match {
      // adrp x0, desc ; add x0, x0, :lo12:desc ; bl cj_register_unit ; ret
      case Arch.ARM64 =>
        le32(0x90000000) ++ le32(0x91000000) ++ le32(0x94000000) ++ le32(0xd65f03c0)
      case _ => Array[Byte](
        0x48, 0x8d.toByte, 0x3d, 0, 0, 0, 0, // lea desc(%rip), %rdi
        0xe8.toByte, 0, 0, 0, 0,             // call cj_register_unit@PLT
        0xc3.toByte                          // ret
      )
    }
    // `as` puts `.p2align 4` before the stub, so it starts on a 16-byte
    // boundary; the padding goes in before the symbol is defined.
    text.align(16)
    val initOffset = text.length
    val initSym = new Symbol("cj_unit_init", Binding.Global, SymbolType.Func,
      size = initBody.length)
    text.defineSymbolAt(initSym, initOffset)
    text.putBytes(initBody)

    // .init_array: one pointer to the stub, which is what the loader walks.
    val initArray = file.section(".init_array", SectionKind.InitArray, 8)
    initArray.putZeroes(8)

    val runtime = file.symbol("cj_register_unit", Binding.Global)

    // .cjinit_info: nine int32 fields, then the unit name inline.
    val desc = file.section(".cjinit_info", SectionKind.RData, 4)
    // The name is inlined behind the fields, and `.size desc, .-desc` covers
    // it, so the symbol spans the whole descriptor including the name.
    val descName = "01-minimal-unit\u0000"
    val descSym = new Symbol("desc", Binding.Local, SymbolType.Object,
      size = 36 + descName.getBytes("UTF-8").length.toLong)
    val name = new Symbol("name", Binding.Local)
    desc.defineSymbolAt(descSym, 0)
    // Field 0 is the name offset: the name lives in this same section, so the
    // assembler resolves `name - desc` to a constant and emits no relocation.
    desc.putBytes(le32(36))
    desc.putZeroes(20)
    desc.putBytes(le32(2)) // N, informational
    desc.putBytes(le32(1)) // M, informational
    desc.putBytes(le32(1)) // T, informational
    desc.defineSymbol(name)
    desc.putBytes(descName.getBytes("UTF-8"))

    // Each field stores target - desc. A PC32 relocation computes S + A - P,
    // and P is the field's own address (desc + fieldOffset), so the addend has
    // to be exactly the field offset to cancel it out.
    // The kind differs per architecture, the rule does not: `PRE`/`PC` mean
    // the same `S + A - P` on both.
    val pcRel = arch match {
      case Arch.ARM64 => Arm64Relocation.R_AARCH64_PREL32
      case _ => Amd64Relocation.R_X86_64_PC32
    }

    val fields = Seq((4, defTable), (8, funcTable), (12, fuhTable), (16, gvTable),
      (20, typeTable))
    for ((offset, target) <- fields) {
      desc.reloc(offset, pcRel, BySymbol(target), offset)
    }

    val initStart = initOffset.toInt
    arch match {
      case Arch.ARM64 =>
        // The page and page-offset halves of `desc`; the call is a direct
        // branch, so its addend is zero like `as` leaves it.
        text.reloc(initStart, Arm64Relocation.R_AARCH64_ADR_PREL_PG_HI21, BySymbol(descSym), 0)
        text.reloc(initStart + 4, Arm64Relocation.R_AARCH64_ADD_ABS_LO12_NC, BySymbol(descSym), 0)
        text.reloc(initStart + 8, Arm64Relocation.R_AARCH64_CALL26, BySymbol(runtime), 0)
      case _ =>
        text.reloc(initStart + 3, Amd64Relocation.R_X86_64_PC32, BySymbol(descSym), -4)
        text.reloc(initStart + 8, Amd64Relocation.R_X86_64_PLT32, BySymbol(runtime), -4)
    }

    // The table entry is an absolute pointer to the stub. Absolute, not
    // PC-relative: the loader reads the value as an address, so R_X86_64_64 /
    // R_AARCH64_ABS64 is the only encoding that works.
    val abs64 = arch match {
      case Arch.ARM64 => Arm64Relocation.R_AARCH64_ABS64
      case _ => Amd64Relocation.R_X86_64_64
    }
    initArray.reloc(0, abs64, BySymbol(initSym), 0)

    file
  }

  def main(args: Array[String]): Unit = {
    val dir = Paths.get(if (args.nonEmpty) args(0) else ".")
    Files.createDirectories(dir)

    for ((arch, name) <- Seq(Arch.AMD64 -> "gen.o", Arch.ARM64 -> "gen-arm64.o")) {
      val out = dir.resolve(name)
      Files.write(out, Elf64Writer.write(minimalUnit(arch)))
      println(s"wrote $out")
    }
  }
}
