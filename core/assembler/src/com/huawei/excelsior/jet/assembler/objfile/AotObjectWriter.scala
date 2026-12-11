/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.objfile

import com.huawei.excelsior.common.Arch
import com.huawei.excelsior.jet.assembler.{amd64, arm64, AsmEmitter, Label, Segment, Symbol as AsmSymbol}
import com.huawei.excelsior.objfile.ObjectFile
import com.huawei.excelsior.objfile.ObjectFile.{Binding, BssSection, BySymbol, ContentSection,
  SectionKind, Symbol, SymbolType}
import com.huawei.excelsior.objfile.elf.{Amd64Relocation, Arm64Relocation, Elf64Relocation}

/** Writes the object file that accompanies a `.cbc`.
  *
  * The two files describe one unit from opposite sides: the `.cbc` carries the
  * interpreted methods and the symbolic references, the object carries the
  * machine code of the methods marked as native plus the tables the interpreter
  * needs to bind them. Neither is complete without the other, so the writer is a
  * sibling of the `.cbc` encoder rather than part of it -- see
  * `docs/design/aot-codegen.md`.
  *
  * Nothing here knows about the `.cbc` format: the writer is handed the unit's
  * references and the bodies, and picks the foreign names out of the fixups of
  * the bodies as it translates them. What it knows on its own is the layout the
  * runtime expects.
  *
  * The tables are written at their real size, filled as far as
  * [[AotUnitRefs]] knows them: direct calls are numbered, the remaining tables
  * have no references yet and are empty. The descriptor is written in full, so
  * the layout is exercised from the first object rather than from the first
  * table.
  */
object AotObjectWriter {

  /** Field offsets inside the descriptor, and the size of the fixed part
    * before the fingerprint is inlined right behind it.
    *
    * A field is either the offset of a table from the start of the descriptor,
    * or a count. Every offset is relative, so the section stays position
    * independent and the unit can be loaded anywhere.
    */
  private object Descriptor {
    val Fingerprint = 0
    val DefTable = 4
    val SlotTable = 8
    val TrampTable = 12
    val GvTable = 16
    val TypeTable = 20
    val DefCount = 24
    val FuncCount = 28
    val GvCount = 32
    val TypeCount = 36
    val Size = 40
  }

  /** Field offsets and size of the node the runtime links the unit into its
    * registry through. It lives in the unit's `.bss`, so the runtime needs no
    * storage of its own and no allocation at load time.
    */
  private object Link {
    val Descriptor = 0
    val Next = 8
    val Size = 16
  }

  /** One `slot_table` entry: the function handle and the address to call.
    *
    * The pair is what lets a call site be filled in one place and read
    * without a lock: the handle is claimed once by compare-and-swap, and the
    * target is then published to it. Shared with `AOT_SLOT_SIZE`.
    */
  private val SlotSize = 16

  private val CodeAlignment = 16
  private val AddrSize = 8

  /** Runtime entry point the init stub hands the descriptor to. It is
    * undefined in the object and resolved from the interpreter library.
    */
  private val Registrar = "engine_register_aot_unit"

  /** Names of the init stub and of what it hands over. */
  private val InitStub = "cbc_init"
  private val DescriptorSymbol = "cbc_desc"
  private val LinkSymbol = "cbc_link"

  def write(refs: AotUnitRefs, arch: Arch): ObjectFile = new UnitWriter(arch, refs).write()

  private final class UnitWriter(arch: Arch, refs: AotUnitRefs) {

    private val file = new ObjectFile(arch)
    private val adapter = new SegmentAdapter(arch)
    private val methods = refs.methods.map(_.code)
    private val defCount = methods.length

    // Only direct calls are numbered so far; the remaining tables have no
    // references to carry and are still written at their (zero) size.
    private val funcCount = refs.funcCount
    private val gvCount = 0
    private val typeCount = 0

    // Targets the init stub refers to. They are bound to the object-file
    // symbols once those are defined, since a segment can only be added to a
    // section that exists.
    private val initStubRef = new NamedSymbol(InitStub)
    private val registrarRef = new NamedSymbol(Registrar)
    private val descriptorRef = new NamedSymbol(DescriptorSymbol)
    private val linkRef = new NamedSymbol(LinkSymbol)

    private var defTableSymbol: Symbol = _
    private var trampTableSymbol: Symbol = _
    private var universalTrampolineSymbol: Symbol = _
    private var initStubSymbol: Symbol = _
    private val tableSymbols = collection.mutable.LinkedHashMap.empty[String, Symbol]

    def write(): ObjectFile = {
      writeText()
      writeBss()
      writeDescriptor()
      writeInitArray()
      adapter.bind(registrarRef, file.symbol(Registrar, Binding.Global))
      bindForeignSymbols()
      adapter.finish()
      file
    }

    /** Binds each foreign call to a named global symbol.
      *
      * Every call site carries its own reference, since a call is emitted
      * before the file is complete; the references to one name are collapsed
      * here, into the single symbol the linker will resolve.
      *
      * The targets come from the adapter, which sees them as relocation
      * targets. That misses the foreign functions a CBC body calls, since those
      * live in the `.cbc` rather than in the object; TODO: collect them too.
      */
    private def bindForeignSymbols(): Unit = {
      for ((name, refs) <- adapter.foreignSymbols.groupBy(_.linkageName)) {
        val symbol = file.symbol(name, Binding.Global, SymbolType.Func)
        for (ref <- refs) {
          adapter.bind(ref, symbol)
        }
      }
    }

    /** `.text`: `def_table`, the method bodies, `tramp_table`, the universal
      * trampoline, then the init stub.
      *
      * Each body is already an emitted segment, appended verbatim; appending
      * rebases its labels, so the fixups it carries stay correct.
      *
      * The stubs follow each other with no alignment between them, so that the
      * trampoline they all branch to directly follows the last one.
      */
    private def writeText(): ContentSection = {
      val asm = newAssembler()
      asm.setUp(new Segment)
      asm.alignStart(CodeAlignment)
      val tableLabel = asm.newBoundLabel
      asm.emitData(_.putZeroes(defCount * 4))

      val labels = methods.map { method =>
        asm.alignCode(CodeAlignment)
        val label = asm.newBoundLabel
        asm.appendCode(method)
        label
      }

      asm.alignCode(CodeAlignment)
      val trampLabel = asm.newBoundLabel
      // Every stub branches to the trampoline that directly follows the last
      // one, so the label has to be created before the first stub but bound
      // after it.
      val trampolineLabel = asm.newLabel
      stubs(asm, funcCount, trampolineLabel)

      asm.bind(trampolineLabel)
      universalTrampoline(asm, refs.slotTable)
      // The label marks the trampoline's end, so that its size stays its own
      // rather than growing to the alignment padding that follows.
      val trampolineEnd = asm.newBoundLabel

      asm.alignCode(CodeAlignment)
      val initLabel = asm.newBoundLabel
      emitInitStub(asm, descriptorRef, linkRef, registrarRef)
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

      // The stubs run back to back, so the table's extent is exactly the gap
      // between the two labels around them.
      trampTableSymbol = new Symbol("tramp_table", Binding.Local, SymbolType.Object,
        size = trampolineLabel.position - trampLabel.position)
      text.defineSymbolAt(trampTableSymbol, trampLabel.position)

      // Nothing branches here by name, but the symbol is what makes the
      // trampoline visible in a disassembly.
      universalTrampolineSymbol = new Symbol("universal_trampoline", Binding.Local, SymbolType.Func,
        size = trampolineEnd.position - trampolineLabel.position)
      text.defineSymbolAt(universalTrampolineSymbol, trampolineLabel.position)

      initStubSymbol = new Symbol(InitStub, Binding.Local, SymbolType.Func,
        size = segment.length - initLabel.position)
      text.defineSymbolAt(initStubSymbol, initLabel.position)
      adapter.bind(initStubRef, initStubSymbol)
      text
    }

    /** `.bss`: the tables the interpreter fills, and the registry node.
      *
      * Zero at load, hence `.bss`. `slot_table` and `tramp_table` share
      * `func_count`, so the two always stay index-compatible.
      *
      * `slot_table` comes first for tidiness: a slot is addressed relative to
      * the table's symbol, which the linker adds, so the table may sit
      * anywhere in `.bss`.
      */
    private def writeBss(): BssSection = {
      val sizes = Seq(
        "slot_table" -> funcCount * SlotSize,
        "gv_table" -> gvCount * AddrSize,
        "type_table" -> typeCount * AddrSize,
        LinkSymbol -> Link.Size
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
      adapter.bind(refs.slotTable, tableSymbols("slot_table"))
      adapter.bind(refs.trampTable, trampTableSymbol)
      adapter.bind(linkRef, tableSymbols(LinkSymbol))
      bss
    }

    /** The descriptor: 32-bit offsets from its own start, then the fingerprint
      * inline.
      *
      * Read-only and position independent -- absolute pointers would force
      * `DT_TEXTREL` under PIE, so the tables are reached by offset instead.
      */
    private def writeDescriptor(): ContentSection = {
      val info = new Segment
      info.alignStart(4)
      info.putZeroes(Descriptor.Size)
      info.putBytes((refs.fingerprint + "\u0000").getBytes("UTF-8"))
      info.setW32(Descriptor.Fingerprint, Descriptor.Size)
      info.setW32(Descriptor.DefCount, defCount)
      info.setW32(Descriptor.FuncCount, funcCount)
      info.setW32(Descriptor.GvCount, gvCount)
      info.setW32(Descriptor.TypeCount, typeCount)

      val desc = new Symbol(DescriptorSymbol, Binding.Local, SymbolType.Object, size = info.length)
      val section = adapter.addContent(file, ".cbc_info", SectionKind.RData, info)
      section.defineSymbolAt(desc, 0)
      adapter.bind(descriptorRef, desc)

      val tables = Seq(
        Descriptor.DefTable -> defTableSymbol,
        Descriptor.SlotTable -> tableSymbols("slot_table"),
        Descriptor.TrampTable -> trampTableSymbol,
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

    private def newAssembler(): AsmEmitter = arch match {
      case Arch.AMD64 => new amd64.Assembler
      case Arch.ARM64 => new arm64.Assembler
      case other => throw new IllegalArgumentException(s"no assembler for $other")
    }

    /** The stubs of `tramp_table`, which differ by arch; each one is a couple
      * of instructions, so they are written by the arch packages rather than
      * abstracted over.
      */
    private def stubs(asm: AsmEmitter, count: Int, trampoline: Label): Unit = asm match {
      case a: amd64.Assembler => for (slot <- 0 until count) amd64.Trampolines.stub(a, slot, trampoline)
      case a: arm64.Assembler => for (slot <- 0 until count) arm64.Trampolines.stub(a, slot, trampoline)
      case other => throw new IllegalArgumentException(s"no trampoline stub for $other")
    }

    private def universalTrampoline(asm: AsmEmitter, slotTable: AsmSymbol): Unit = asm match {
      case a: amd64.Assembler => amd64.Trampolines.universal(a, slotTable)
      case a: arm64.Assembler => arm64.Trampolines.universal(a, slotTable)
      case other => throw new IllegalArgumentException(s"no universal trampoline for $other")
    }

    private def emitInitStub(asm: AsmEmitter, descriptor: AsmSymbol, link: AsmSymbol,
                             registrar: AsmSymbol): Unit = asm match {
      case a: amd64.Assembler => amd64.InitStub.emit(a, descriptor, link, registrar)
      case a: arm64.Assembler => arm64.InitStub.emit(a, descriptor, link, registrar)
      case other => throw new IllegalArgumentException(s"no init stub for $other")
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
