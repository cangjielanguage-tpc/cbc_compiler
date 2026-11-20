/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.common.Arch
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.*
import com.huawei.excelsior.jet.assembler.cbc.objfile.SegmentAdapter
import com.huawei.excelsior.jet.assembler.{Segment, Symbol as AsmSymbol}
import com.huawei.excelsior.objfile.elf.{Amd64Relocation, Arm64Relocation, Elf64Relocation}
import com.huawei.excelsior.objfile.{Binding, BssSection, BySymbol, ContentSection, ObjectFile, SectionKind, Symbol, SymbolType}

/** Writes the object file that accompanies a `.cbc`.
  *
  * The two files describe one unit from opposite sides: the `.cbc` carries the
  * interpreted methods and the symbolic references, the object carries the
  * machine code of the methods flagged [[MethodFlag.AOT]] plus the tables the
  * interpreter needs to bind them. Neither is complete without the other, so
  * the writer is a sibling of [[CbcFileEncoder]] rather than part of it -- see
  * `docs/design/aot-codegen.md`.
  *
  * The unit's package name is a parameter, because `CbcFile` carries none.
  *
  * Prototype 0 writes the tables at their real size but zero-filled: the
  * reference lists that would fill them need a whole-file view and land later.
  * The descriptor is written for real, so the layout is exercised from the
  * first object rather than from the first table.
  */
object CbcFileObjectWriter {

  /** Field offsets inside the descriptor, and the size of the fixed part
    * before the package name is inlined right behind it.
    */
  private object Descriptor {
    val Name = 0
    val DefTable = 4
    val FuncTable = 8
    val FuhTable = 12
    val GvTable = 16
    val TypeTable = 20
    val DefCount = 24
    val FuncCount = 28
    val GvCount = 32
    val TypeCount = 36
    val Size = 40
  }

  private val CodeAlignment = 16
  private val AddrSize = 8

  /** Prototype 0 calls `puts` where the registrar will be called, because the
    * engine does not expose it yet. The shape of the stub is the same, so only
    * the callee changes when it lands.
    */
  private val StubPrint = "puts"

  /** Names of the init stub and of the descriptor it hands over. */
  private val InitStub = "cbc_init"
  private val DescriptorSymbol = "cbc_desc"

  def write(file: CbcFile, packageName: String, arch: Arch): ObjectFile =
    new UnitWriter(packageName, arch, aotMethods(file)).write()

  /** Every machine-code method of the unit, in definition order.
    *
    * Types come before extensions because that is the order the `.cbc`
    * serialises them, so `def_table` stays cross-checkable against that file.
    */
  private def aotMethods(file: CbcFile): Seq[Method] = {
    val fromTypes = file.types.flatMap(_.methods)
    val fromExtensions = file.extensions.flatMap(_.methods)
    (fromTypes ++ fromExtensions).filter(_.aotCode.isDefined)
  }

  private final class UnitWriter(packageName: String,
                                 arch: Arch,
                                 methods: Seq[Method]) {

    private val file = new ObjectFile(arch)
    private val adapter = new SegmentAdapter(arch)
    private val defCount = methods.length

    // Prototype 0 collects no references, so every table is empty. The
    // descriptor still carries the real (zero) counts.
    private val funcCount = 0
    private val gvCount = 0
    private val typeCount = 0

    // Targets the init stub refers to. They are bound to the object-file
    // symbols once those are defined, since a segment can only be added to a
    // section that exists.
    private val initStubRef = new NamedSymbol(InitStub)
    private val printfRef = new NamedSymbol(StubPrint)
    private val descriptorRef = new NamedSymbol(DescriptorSymbol)

    private var defTableSymbol: Symbol = _
    private var initStubSymbol: Symbol = _
    private val tableSymbols = collection.mutable.LinkedHashMap.empty[String, Symbol]

    def write(): ObjectFile = {
      writeText()
      writeBss()
      writeDescriptor()
      writeInitArray()
      adapter.bind(printfRef, file.symbol(StubPrint, Binding.Global))
      adapter.finish()
      file
    }

    /** `.text`: `def_table`, then the method bodies, then the init stub.
      *
      * Each body is already an emitted segment, appended verbatim; appending
      * rebases its labels, so the fixups it carries stay correct.
      */
    private def writeText(): ContentSection = {
      val asm = MachineEmitter(arch)
      asm.setUp(new Segment)
      asm.alignStart(CodeAlignment)
      val tableLabel = asm.newBoundLabel
      asm.emitData(_.putZeroes(defCount * 4))

      val labels = methods.map { method =>
        asm.alignCode(CodeAlignment)
        val label = asm.newBoundLabel
        asm.appendCode(method.aotCode.get.segment)
        label
      }

      asm.alignCode(CodeAlignment)
      val initLabel = asm.newBoundLabel
      // `puts(desc + desc->name)` prints the unit name straight out of the
      // descriptor, so the stub depends on the descriptor being correct rather
      // than on a string the writer also emitted.
      asm.leaArgPlusField(0, descriptorRef, Descriptor.Name)
      asm.alignStackAroundCall()
      asm.call(printfRef)
      asm.ret()
      asm.freeze()

      val segment = asm.tearDown()
      segment.bind(new NamedSymbol("text"))

      // def_table entries are offsets from the start of def_table, so this is
      // an intra-section difference and needs no relocation.
      for ((label, i) <- labels.zipWithIndex) {
        segment.setW32(tableLabel.position + i * 4, label.position - tableLabel.position)
      }

      val text = adapter.addContent(file, ".text", SectionKind.Text, segment)
      defTableSymbol = new Symbol("def_table", Binding.Local, SymbolType.Object, size = defCount * 4L)
      text.defineSymbolAt(defTableSymbol, tableLabel.position)
      val initStub = new Symbol(InitStub, Binding.Local, SymbolType.Func, size = segment.length - initLabel.position)
      text.defineSymbolAt(initStub, initLabel.position)
      adapter.bind(initStubRef, initStub)
      initStubSymbol = initStub
      text
    }

    /** `.bss`: the four tables the interpreter fills.
      *
      * Zero at load, hence `.bss`. `func_table` and `fuh_table` share
      * `func_count`; prototype 0 has no references at all, so every count is
      * zero and the tables are empty.
      */
    private def writeBss(): BssSection = {
      val sizes = Seq(
        "func_table" -> funcCount * AddrSize,
        "fuh_table" -> funcCount * AddrSize, // parallel to func_table
        "gv_table" -> gvCount * AddrSize,
        "type_table" -> typeCount * AddrSize
      )

      val segment = new Segment
      segment.alignStart(8)
      segment.putZeroes(sizes.map(_._2).sum)
      val bss = adapter.addBss(file, ".bss", segment)

      var offset = 0
      for ((name, size) <- sizes) {
        val symbol = new Symbol(name, Binding.Local, SymbolType.Object, size = size.toLong)
        bss.defineSymbolAt(symbol, offset)
        tableSymbols.put(name, symbol)
        offset += size
      }
      bss
    }

    /** The descriptor: 32-bit offsets from its own start, then the name inline.
      *
      * Read-only and position independent -- absolute pointers would force
      * `DT_TEXTREL` under PIE, so the tables are reached by offset instead.
      */
    private def writeDescriptor(): ContentSection = {
      val info = new Segment
      info.alignStart(4)
      info.putZeroes(Descriptor.Size)
      info.putBytes((packageName + "\u0000").getBytes("UTF-8"))
      info.setW32(Descriptor.Name, Descriptor.Size)

      val desc = new Symbol(DescriptorSymbol, Binding.Local, SymbolType.Object, size = info.length)
      val section = adapter.addContent(file, ".cbc_info", SectionKind.RData, info)
      section.defineSymbolAt(desc, 0)
      adapter.bind(descriptorRef, desc)

      val tables = Seq(
        Descriptor.DefTable -> defTableSymbol,
        Descriptor.FuncTable -> tableSymbols("func_table"),
        Descriptor.FuhTable -> tableSymbols("fuh_table"),
        Descriptor.GvTable -> tableSymbols("gv_table"),
        Descriptor.TypeTable -> tableSymbols("type_table")
      )
      // A PC32 relocation computes `S + A - P`, and `P` here is the field
      // itself, so the addend must be the field's offset for the result to be
      // exactly `table - desc`.
      for ((offset, target) <- tables) {
        section.reloc(offset, pc32, BySymbol(target), offset)
      }
      section
    }

    /** `.init_array`: one absolute pointer to the init stub.
      *
      * The loader walks it and calls what it points at, so the entry is an
      * address rather than an offset.
      */
    private def writeInitArray(): Unit = {
      val segment = new Segment
      segment.alignStart(8)
      segment.putZeroes(AddrSize)
      val initArray = adapter.addContent(file, ".init_array", SectionKind.InitArray, segment)
      initArray.reloc(0, abs64, BySymbol(initStubSymbol), 0)
    }

    private def pc32: Elf64Relocation = arch match {
      case Arch.AMD64 => Amd64Relocation.R_X86_64_PC32
      case Arch.ARM64 => Arm64Relocation.R_AARCH64_PREL32
      case other => throw new IllegalArgumentException(s"no pc32 relocation for $other")
    }

    private def abs64: Elf64Relocation = arch match {
      case Arch.AMD64 => Amd64Relocation.R_X86_64_64
      case Arch.ARM64 => Arm64Relocation.R_AARCH64_ABS64
      case other => throw new IllegalArgumentException(s"no abs64 relocation for $other")
    }
  }

  /** A symbol that carries no meaning of its own, used to name segments and
    * relocation targets the assembler only refers to.
    */
  private final class NamedSymbol(name: String) extends AsmSymbol {
    override def toString = name
  }
}
