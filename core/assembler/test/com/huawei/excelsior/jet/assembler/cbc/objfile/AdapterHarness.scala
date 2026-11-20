/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc.objfile

import com.huawei.excelsior.common.Arch
import com.huawei.excelsior.jet.assembler.amd64.AddrMode.M
import com.huawei.excelsior.jet.assembler.amd64.GPR.{RAX, RDI, RSI}
import com.huawei.excelsior.jet.assembler.amd64.{Assembler, Feature}
import com.huawei.excelsior.jet.assembler.{Segment, Symbol as AsmSymbol}
import com.huawei.excelsior.objfile.*
import com.huawei.excelsior.objfile.elf.*
import com.huawei.excelsior.objfile.elf.{Amd64Relocation, Arm64Relocation, Elf64Writer}

import java.nio.file.{Files, Paths}

/** Developer harness for [[SegmentAdapter]]: builds the unit of
  * `samples/01-minimal-unit` out of real assembler segments.
  *
  * The bytes come from [[Assembler]] and the relocations from real fixups, so
  * what is exercised here is what the compiler will really feed the adapter.
  * Like the object-file harness this is a `main` on purpose: it writes files,
  * and the module's unit tests must stay free of I/O.
  *
  * {{{
  *   sbt "objfile/Test/runMain com.huawei.excelsior.objfile.asm.AdapterHarness <dir>"
  * }}}
  */
object AdapterHarness {

  /** A symbol that carries no meaning of its own, used to name segments and
    * imports. The assembler only uses it as a relocation target.
    */
  private final class NamedSymbol(name: String) extends AsmSymbol {
    override def toString = s"NamedSymbol($name)"
  }

  def minimalUnit(): ObjectFile = {
    val file = new ObjectFile(Arch.AMD64)
    val adapter = new SegmentAdapter(Arch.AMD64)
    val initTarget = new NamedSymbol("desc-info")
    val runtimeSymbol = new NamedSymbol("cj_register_unit")

    // .text: the def_table, then the two bodies, each padded to 16 bytes with
    // NOPs. CodeAlignment is a variable-size fixup, so the label positions are
    // only final once the segment is frozen.
    val asm = new Assembler(Feature.SHORTJUMPS)
    asm.setUp()
    asm.alignStart(16)
    val tableLabel = asm.newBoundLabel
    asm.emitData(_.putZeroes(8))
    asm.alignCode(16)
    val addLabel = asm.newBoundLabel
    asm.lea(RAX, M(RDI, RSI))
    asm.ret()
    asm.alignCode(16)
    val subLabel = asm.newBoundLabel
    asm.mov(RAX, RDI)
    asm.sub(RAX, RSI)
    asm.ret()
    // The init stub is an ordinary function: alignment and a ret of its own,
    // so it lives here rather than in a linker-provided fragment.
    asm.alignCode(16)
    val initLabel = asm.newBoundLabel
    asm.lea(RDI, M(initTarget))
    asm.call(runtimeSymbol)
    asm.ret()
    asm.freeze()

    val codeSegment = asm.tearDown()
    codeSegment.bind(new NamedSymbol("text"))
    codeSegment.setW32(0, addLabel.position)
    codeSegment.setW32(4, subLabel.position)

    val addSym = new Symbol("add", Binding.Global, SymbolType.Func, size = 5)
    val subSym = new Symbol("sub", Binding.Global, SymbolType.Func, size = 7)
    val runtime = file.symbol("cj_register_unit", Binding.Global)
    val descSym = new Symbol("desc", Binding.Local, SymbolType.Object, size = 48)

    val text = adapter.addContent(file, ".text", SectionKind.Text, codeSegment)
    val defTableSymbol = new Symbol("def_table")
    text.defineSymbolAt(defTableSymbol, tableLabel.position)
    text.defineSymbolAt(addSym, addLabel.position)
    text.defineSymbolAt(subSym, subLabel.position)

    // .bss: the tables the interpreter fills.
    val bssSegment = new Segment
    bssSegment.alignStart(8)
    bssSegment.putZeroes(16 + 16 + 8 + 8)
    val bss = adapter.addBss(file, ".bss", bssSegment)
    val funcTable = new Symbol("func_table")
    val fuhTable = new Symbol("fuh_table")
    val gvTable = new Symbol("gv_table")
    val typeTable = new Symbol("type_table")
    bss.defineSymbolAt(funcTable, 0)
    bss.defineSymbolAt(fuhTable, 16)
    bss.defineSymbolAt(gvTable, 32)
    bss.defineSymbolAt(typeTable, 40)

    // The stub's fixups came out of the same capture as the rest of .text.
    val initSym = new Symbol("cj_unit_init", Binding.Global, SymbolType.Func,
      size = codeSegment.length - initLabel.position)
    text.defineSymbolAt(initSym, initLabel.position)

    // .init_array: one pointer to the stub. Absolute, because the loader reads
    // the entry as an address rather than computing an offset from it.
    val initArraySegment = new Segment
    initArraySegment.alignStart(8)
    initArraySegment.putZeroes(8)
    val initArray = adapter.addContent(file, ".init_array", SectionKind.InitArray, initArraySegment)
    initArray.reloc(0, Amd64Relocation.R_X86_64_64, BySymbol(initSym), 0)

    // .cjinit_info: 32-bit offsets from the descriptor, then the name inline.
    val infoSegment = new Segment
    infoSegment.alignStart(4)
    infoSegment.putZeroes(24)
    infoSegment.putW32(2) // N, informational
    infoSegment.putW32(1) // M, informational
    infoSegment.putW32(1) // T, informational
    infoSegment.putBytes("01-minimal-unit\u0000".getBytes("UTF-8"))
    infoSegment.setW32(0, 36)

    // The descriptor is the whole segment, so its offset inside the section is
    // zero and the two bindings simplify to the same thing.
    adapter.bind(initTarget, descSym)
    adapter.bind(runtimeSymbol, runtime)

    val info = adapter.addContent(file, ".cjinit_info", SectionKind.RData, infoSegment)
    info.defineSymbolAt(descSym, 0)
    info.defineSymbolAt(new Symbol("name"), 36)
    info.reloc(4, Amd64Relocation.R_X86_64_PC32, BySymbol(defTableSymbol), 4)
    info.reloc(8, Amd64Relocation.R_X86_64_PC32, BySymbol(funcTable), 8)
    info.reloc(12, Amd64Relocation.R_X86_64_PC32, BySymbol(fuhTable), 12)
    info.reloc(16, Amd64Relocation.R_X86_64_PC32, BySymbol(gvTable), 16)
    info.reloc(20, Amd64Relocation.R_X86_64_PC32, BySymbol(typeTable), 20)

    // .text refers into .cjinit_info, which is added after it, so add-order and
    // reference-order genuinely differ. That is why resolution waits for an
    // explicit finish.
    adapter.finish()
    file
  }

  /** The same unit, assembled from real aarch64 segments.
    *
    * The point of this harness is that the fixups here are not amd64 field
    * patching: `bl`, `adrp` and `add` encode their immediate into instruction
    * bits, and their [[RelocationKind]] carries no width at all. The adapter
    * must translate them without ever reading or writing a whole field.
    */
  def minimalUnitArm64(): ObjectFile = {
    import com.huawei.excelsior.jet.assembler.arm64.{Assembler as Arm64Assembler}
    import com.huawei.excelsior.jet.assembler.arm64.IRegister.X.X0
    import com.huawei.excelsior.jet.assembler.arm64.IRegister.W.{W0, W1}
    import com.huawei.excelsior.jet.assembler.arm64.{Arg, ShiftMode}

    val file = new ObjectFile(Arch.ARM64)
    val adapter = new SegmentAdapter(Arch.ARM64)
    val initTarget = new NamedSymbol("desc-info")
    val runtimeSymbol = new NamedSymbol("cj_register_unit")

    // .text: def_table, then add and sub, each padded to 16 bytes with NOPs.
    val asm = new Arm64Assembler
    asm.setUp()
    asm.alignStart(16)
    val tableLabel = asm.newBoundLabel
    asm.emitData(_.putZeroes(8))
    asm.alignCode(16)
    val addLabel = asm.newBoundLabel
    asm.add(W0, W0, Arg.R(W1, ShiftMode.LSL, 0))
    asm.ret()
    asm.alignCode(16)
    val subLabel = asm.newBoundLabel
    asm.sub(W0, W0, Arg.R(W1, ShiftMode.LSL, 0))
    asm.ret()
    // The init stub is an ordinary function: alignment and a ret of its own,
    // so it lives here rather than in a linker-provided fragment.
    asm.alignCode(16)
    val initLabel = asm.newBoundLabel
    asm.adr(X0, initTarget)
    asm.bl(runtimeSymbol)
    asm.ret()
    asm.freeze()

    val codeSegment = asm.tearDown()
    codeSegment.bind(new NamedSymbol("text"))
    codeSegment.setW32(0, addLabel.position)
    codeSegment.setW32(4, subLabel.position)

    val addSym = new Symbol("add", Binding.Global, SymbolType.Func, size = 8)
    val subSym = new Symbol("sub", Binding.Global, SymbolType.Func, size = 8)
    val runtime = file.symbol("cj_register_unit", Binding.Global)
    val descSym = new Symbol("desc", Binding.Local, SymbolType.Object, size = 48)

    val text = adapter.addContent(file, ".text", SectionKind.Text, codeSegment)
    val defTableSymbol = new Symbol("def_table")
    text.defineSymbolAt(defTableSymbol, tableLabel.position)
    text.defineSymbolAt(addSym, addLabel.position)
    text.defineSymbolAt(subSym, subLabel.position)

    // .bss: the tables the interpreter fills.
    val bssSegment = new Segment
    bssSegment.alignStart(8)
    bssSegment.putZeroes(16 + 16 + 8 + 8)
    val bss = adapter.addBss(file, ".bss", bssSegment)
    val funcTable = new Symbol("func_table")
    val fuhTable = new Symbol("fuh_table")
    val gvTable = new Symbol("gv_table")
    val typeTable = new Symbol("type_table")
    bss.defineSymbolAt(funcTable, 0)
    bss.defineSymbolAt(fuhTable, 16)
    bss.defineSymbolAt(gvTable, 32)
    bss.defineSymbolAt(typeTable, 40)

    // The stub's fixups came out of the same capture as the rest of .text.
    val initSym = new Symbol("cj_unit_init", Binding.Global, SymbolType.Func,
      size = codeSegment.length - initLabel.position)
    text.defineSymbolAt(initSym, initLabel.position)

    // .init_array: one pointer to the stub. Absolute, because the loader reads
    // the entry as an address rather than computing an offset from it.
    val initArraySegment = new Segment
    initArraySegment.alignStart(8)
    initArraySegment.putZeroes(8)
    val initArray = adapter.addContent(file, ".init_array", SectionKind.InitArray,
      initArraySegment)
    initArray.reloc(0, Arm64Relocation.R_AARCH64_ABS64, BySymbol(initSym), 0)

    // .cjinit_info: 32-bit offsets from the descriptor, then the name inline.
    val infoSegment = new Segment
    infoSegment.alignStart(4)
    infoSegment.putZeroes(24)
    infoSegment.putW32(2) // N, informational
    infoSegment.putW32(1) // M, informational
    infoSegment.putW32(1) // T, informational
    infoSegment.putBytes("01-minimal-unit\u0000".getBytes("UTF-8"))
    infoSegment.setW32(0, 36)

    adapter.bind(initTarget, descSym)
    adapter.bind(runtimeSymbol, runtime)

    val info = adapter.addContent(file, ".cjinit_info", SectionKind.RData, infoSegment)
    info.defineSymbolAt(descSym, 0)
    info.defineSymbolAt(new Symbol("name"), 36)
    info.reloc(4, Arm64Relocation.R_AARCH64_PREL32, BySymbol(defTableSymbol), 4)
    info.reloc(8, Arm64Relocation.R_AARCH64_PREL32, BySymbol(funcTable), 8)
    info.reloc(12, Arm64Relocation.R_AARCH64_PREL32, BySymbol(fuhTable), 12)
    info.reloc(16, Arm64Relocation.R_AARCH64_PREL32, BySymbol(gvTable), 16)
    info.reloc(20, Arm64Relocation.R_AARCH64_PREL32, BySymbol(typeTable), 20)

    adapter.finish()
    file
  }

  def main(args: Array[String]): Unit = {
    val dir = Paths.get(if (args.nonEmpty) args(0) else ".")
    Files.createDirectories(dir)

    val out = dir.resolve("adapted.o")
    Files.write(out, Elf64Writer.write(minimalUnit()))
    println(s"wrote $out")

    val outArm64 = dir.resolve("adapted-arm64.o")
    Files.write(outArm64, Elf64Writer.write(minimalUnitArm64()))
    println(s"wrote $outArm64")
  }
}
