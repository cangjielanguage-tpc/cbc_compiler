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
import org.scalatest.funsuite.AnyFunSuite

/** Unit tests for [[Elf64Writer]].
  *
  * Everything here works on the bytes the writer returns, decoded by
  * [[ElfImage]]. No file is written and no external tool is run, so the tests
  * say something about the format itself rather than about the toolchain that
  * happens to be installed.
  *
  * Numbers are spelled out from the System V ABI on purpose: importing them
  * from the writer would let a wrong constant agree with itself.
  */
class Elf64WriterSuite extends AnyFunSuite {

  private val ET_REL = 1
  private val EM_AMD64 = 62
  private val EM_AARCH64 = 183

  private val SHT_NULL = 0
  private val SHT_PROGBITS = 1
  private val SHT_SYMTAB = 2
  private val SHT_STRTAB = 3
  private val SHT_RELA = 4
  private val SHT_INIT_ARRAY = 14

  private val SHF_WRITE = 0x1L
  private val SHF_ALLOC = 0x2L
  private val SHF_EXECINSTR = 0x4L

  private val STB_LOCAL = 0
  private val STB_GLOBAL = 1
  private val STT_SECTION = 3

  /** A file with one code section, one data section and one BSS section.
    *
    * The sections are kept because [[ObjectFile.section]] creates sections;
    * it does not look them up.
    */
  private final case class Sample(file: ObjectFile,
                                  text: ContentSection,
                                  data: ContentSection,
                                  bss: BssSection)

  private def sample(arch: Arch): Sample = {
    val file = new ObjectFile(arch)
    val text = file.section(".text", SectionKind.Text, 16)
    text.putBytes(Array[Byte](0x90.toByte, 0x90.toByte, 0xc3.toByte))
    val data = file.section(".data", SectionKind.Data, 8)
    data.putZeroes(8)
    val bss = file.bssSection(".bss", 8)
    bss.reserve(16)
    Sample(file, text, data, bss)
  }

  private def emit(file: ObjectFile): ElfImage = ElfImage.parse(Elf64Writer.write(file))

  private def emit(sample: Sample): ElfImage = emit(sample.file)

  test("ident carries the ELF magic, 64-bit little-endian encoding") {
    val image = emit(sample(Arch.AMD64).file)

    assert(image.ident.take(4) == Seq(0x7f, 'E'.toInt, 'L'.toInt, 'F'.toInt))
    assert(image.ident(4) == 2, "EI_CLASS must be ELFCLASS64")
    assert(image.ident(5) == 1, "EI_DATA must be ELFDATA2LSB")
    assert(image.ident(6) == 1, "EI_VERSION must be EV_CURRENT")
    assert(image.ident(7) == 0, "EI_OSABI must be ELFOSABI_NONE")
  }

  test("header describes a relocatable object with no program headers") {
    val image = emit(sample(Arch.AMD64).file)

    assert(image.eType == ET_REL)
    assert(image.entry == 0)
    assert(image.programHeaderOffset == 0)
    assert(image.programHeaderCount == 0)
    assert(image.programHeaderEntrySize == 0)
    assert(image.headerSize == 64)
    assert(image.sectionHeaderEntrySize == 64)
  }

  test("e_machine follows the file's architecture") {
    assert(emit(sample(Arch.AMD64).file).machine == EM_AMD64)
    assert(emit(sample(Arch.ARM64).file).machine == EM_AARCH64)
  }

  test("a file for a non-ELF architecture is rejected") {
    val error = intercept[IllegalArgumentException] {
      Elf64Writer.write(new ObjectFile(Arch.CBC))
    }
    assert(error.getMessage.contains("cbc"))
  }

  test("the section table starts with an empty null section") {
    val image = emit(sample(Arch.AMD64).file)

    val nullSection = image.sections.head
    assert(nullSection.name == "")
    assert(nullSection.shType == SHT_NULL)
    assert(nullSection.flags == 0)
    assert(nullSection.offset == 0)
    assert(nullSection.size == 0)
    assert(nullSection.link == 0)
    assert(nullSection.info == 0)
    assert(nullSection.alignment == 0)
    assert(nullSection.entsize == 0)
  }

  test("the null section names the empty string at offset zero") {
    val image = emit(sample(Arch.AMD64).file)

    // Decoding alone cannot catch this: a spurious second empty string in
    // shstrtab still reads back as "". What matters is the stored offset, since
    // offset zero is the string table's own null entry and must be shared.
    assert(image.sections.head.nameOffset == 0)
    assert(ElfImage.parse(Elf64Writer.write(new ObjectFile(Arch.AMD64)))
      .sections.head.nameOffset == 0)
  }

  test("input sections keep their order, name, flags and type") {
    val image = emit(sample(Arch.AMD64).file)

    val text = image.section(".text")
    assert(text.shType == SHT_PROGBITS)
    assert(text.flags == (SHF_ALLOC | SHF_EXECINSTR))
    assert(text.alignment == 16)
    assert(text.size == 3)

    val data = image.section(".data")
    assert(data.shType == SHT_PROGBITS)
    assert(data.flags == (SHF_ALLOC | SHF_WRITE))
    assert(data.size == 8)

    val bss = image.section(".bss")
    assert(bss.shType == 8, "BSS must be SHT_NOBITS")
    assert(bss.flags == (SHF_ALLOC | SHF_WRITE))
    assert(bss.size == 16)

    val names = image.sections.map(_.name).filter(_.nonEmpty)
    assert(names.take(3) == Seq(".text", ".data", ".bss"))
  }

  test("read-only sections are allocated but neither writable nor executable") {
    val file = new ObjectFile(Arch.AMD64)
    file.section(".rodata", SectionKind.RData, 4).putZeroes(4)

    assert(emit(file).section(".rodata").flags == SHF_ALLOC)
  }

  test("init array sections are typed so the loader walks them") {
    for (arch <- Seq(Arch.AMD64, Arch.ARM64)) {
      val file = new ObjectFile(arch)
      val initArray = file.section(".init_array", SectionKind.InitArray, 8)
      initArray.putZeroes(arch.addressSize)

      val section = emit(file).section(".init_array")

      // The type is what makes the loader call the entry; the same bytes in a
      // PROGBITS section would be inert, so this assertion is the whole point.
      assert(section.shType == SHT_INIT_ARRAY, s"$arch: init_array must be SHT_INIT_ARRAY")
      assert(section.flags == (SHF_ALLOC | SHF_WRITE), s"$arch: init_array must be writable")
      assert(section.entsize == arch.addressSize,
        s"$arch: an entry is a pointer, so sh_entsize is the address size")
      assert(section.size == arch.addressSize)
    }
  }

  test("e_shstrndx points at the section name table") {
    val image = emit(sample(Arch.AMD64).file)
    assert(image.sections(image.sectionHeaderStringTableIndex).name == ".shstrtab")
  }

  test("content of a stored section is written at its own offset") {
    val file = new ObjectFile(Arch.AMD64)
    file.section(".text", SectionKind.Text, 16).putBytes(Array[Byte](7, 8, 9))

    val image = emit(file)
    assert(image.contentOf(".text").toSeq == Seq[Byte](7, 8, 9))
  }

  test("section content is aligned to the section's own alignment") {
    val file = new ObjectFile(Arch.AMD64)
    file.section(".a", SectionKind.Text, 1).putBytes(Array[Byte](1))
    file.section(".b", SectionKind.Text, 64).putBytes(Array[Byte](2))

    val image = emit(file)
    assert(image.section(".b").offset % 64 == 0)
  }

  test("a BSS section occupies no file space") {
    val file = new ObjectFile(Arch.AMD64)
    file.section(".text", SectionKind.Text, 1).putBytes(Array[Byte](1, 2, 3, 4))
    file.bssSection(".bss", 8).reserve(1 << 16)
    file.section(".data", SectionKind.Data, 1).putBytes(Array[Byte](5, 6, 7, 8))

    val image = emit(file)

    // The bug this guards: reserving file space for NOBITS shifts everything
    // after it, so .data would decode as zeros or garbage instead of 5..8.
    assert(image.contentOf(".data").toSeq == Seq[Byte](5, 6, 7, 8))
    assert(image.section(".data").offset < image.section(".bss").size + 64)
  }

  test("section headers never overlap the section header table") {
    val image = emit(sample(Arch.AMD64).file)

    for (s <- image.sections if s.shType != SHT_NULL && s.shType != 8) {
      assert(s.offset + s.size <= image.sectionHeaderOffset,
        s"section '${s.name}' runs past the section header table")
    }
  }

  test("a relocated section is accompanied by a RELA section") {
    val fixture = sample(Arch.AMD64)
    val target = fixture.file.symbol("target", Binding.Global, SymbolType.Func)
    fixture.text.reloc(0, Amd64Relocation.R_X86_64_PLT32, BySymbol(target))

    val image = emit(fixture.file)
    val rela = image.section(".rela.text")

    assert(rela.shType == SHT_RELA)
    assert(rela.entsize == 24)
    assert(rela.info == image.sectionIndex(".text"))
    assert(rela.link == image.sectionIndex(".symtab"))
    assert(rela.flags == 0x40L, "SHT_RELA for a section carries SHF_INFO_LINK")
  }

  test("an unrelocated section gets no RELA section") {
    val image = emit(sample(Arch.AMD64).file)
    assert(!image.sections.exists(_.name == ".rela.data"))
  }

  test("relocation records carry offset, symbol, type and addend") {
    val fixture = sample(Arch.AMD64)
    val target = fixture.file.symbol("callee", Binding.Global, SymbolType.Func)
    fixture.text.reloc(1, Amd64Relocation.R_X86_64_PLT32, BySymbol(target), -4)

    val image = emit(fixture.file)
    val entry = image.relocationsOf(image.sectionIndex(".text")).head

    assert(entry.offset == 1)
    assert(entry.code == 4)
    assert(entry.addend == -4)
    assert(image.symbols(entry.symbol).name == "callee")
  }

  test("amd64 relocation codes are encoded in full") {
    val fixture = sample(Arch.AMD64)
    val target = fixture.file.symbol("target", Binding.Global, SymbolType.Func)
    val text = fixture.text
    text.reloc(0, Amd64Relocation.R_X86_64_64, BySymbol(target))
    text.reloc(0, Amd64Relocation.R_X86_64_32, BySymbol(target))
    text.reloc(0, Amd64Relocation.R_X86_64_32S, BySymbol(target))
    text.reloc(0, Amd64Relocation.R_X86_64_PC64, BySymbol(target))

    val codes = emit(fixture.file).relocationsOf(1).map(_.code)
    assert(codes == Seq(1, 10, 11, 24))
  }

  test("arm64 relocation codes above 255 survive encoding") {
    val fixture = sample(Arch.ARM64)
    val target = fixture.file.symbol("target", Binding.Global, SymbolType.Func)
    val text = fixture.text
    text.reloc(0, Arm64Relocation.R_AARCH64_ABS64, BySymbol(target))
    text.reloc(4, Arm64Relocation.R_AARCH64_CALL26, BySymbol(target))
    text.reloc(8, Arm64Relocation.R_AARCH64_ADR_PREL_PG_HI21, BySymbol(target))

    // A code masked to a byte would turn 257 into 1 and 283 into 27 here.
    val codes = emit(fixture.file).relocationsOf(1).map(_.code)
    assert(codes == Seq(257, 283, 275))
  }

  test("a relocation whose architecture differs from the file is rejected") {
    val fixture = sample(Arch.AMD64)
    val target = fixture.file.symbol("target", Binding.Global, SymbolType.Func)
    fixture.text.reloc(0, Arm64Relocation.R_AARCH64_CALL26, BySymbol(target))

    val error = intercept[IllegalArgumentException] {
      Elf64Writer.write(fixture.file)
    }
    assert(error.getMessage.contains("arm64"))
    assert(error.getMessage.contains("amd64"))
  }

  test("a relocation against a section names that section") {
    val fixture = sample(Arch.AMD64)
    fixture.text.reloc(0, Amd64Relocation.R_X86_64_64, BySection(fixture.data))

    val image = emit(fixture.file)
    // Section symbols come right after the null entry, in input order.
    val dataIndex = image.sectionIndex(".data")
    val entry = image.relocationsOf(image.sectionIndex(".text")).head

    assert(entry.symbol == dataIndex)
    assert(image.symbols(entry.symbol).symType == STT_SECTION)
  }

  test("a symbol known only through a relocation still reaches the table") {
    val fixture = sample(Arch.AMD64)
    val stray = new Symbol("stray", Binding.Global, SymbolType.Func)
    fixture.text.reloc(0, Amd64Relocation.R_X86_64_64, BySymbol(stray))

    // The bug this guards: encoding a relocation against a symbol that the
    // writer never indexed would silently point at the null entry.
    val image = emit(fixture.file)
    val entry = image.relocationsOf(image.sectionIndex(".text")).head
    assert(image.symbols(entry.symbol).name == "stray")
  }

  test("the symbol table starts with a null entry and section symbols") {
    val image = emit(sample(Arch.AMD64).file)

    assert(image.symbols.head.name == "")
    assert(image.symbols.head.shndx == 0)

    val sectionSymbols = image.symbols.filter(_.symType == STT_SECTION)
    // Every input section gets one, and the only other sections are null,
    // symtab, strtab and shstrtab.
    assert(sectionSymbols.length == image.sectionHeaderCount - 4)
    assert(sectionSymbols.map(_.name).forall(_.isEmpty))
    assert(sectionSymbols.forall(_.binding == STB_LOCAL))
  }

  test("locals precede globals and sh_info marks the boundary") {
    val fixture = sample(Arch.AMD64)
    fixture.file.symbol("local_one", Binding.Local, SymbolType.Func)
    fixture.file.symbol("global_one", Binding.Global, SymbolType.Func)
    fixture.file.symbol("local_two", Binding.Local, SymbolType.Object)

    val image = emit(fixture.file)
    val symtab = image.section(".symtab")

    assert(symtab.shType == SHT_SYMTAB)
    assert(symtab.entsize == 24)
    assert(symtab.link == image.sectionIndex(".strtab"))

    val firstGlobal = symtab.info
    assert(image.symbols(firstGlobal).name == "global_one")
    assert(image.symbols.take(firstGlobal).forall(_.binding == STB_LOCAL))
    assert(image.symbols.drop(firstGlobal).forall(_.binding == STB_GLOBAL))
  }

  test("a defined symbol carries its section index, value and size") {
    val fixture = sample(Arch.AMD64)
    val symbol = new Symbol("entry", Binding.Global, SymbolType.Func, size = 3)
    fixture.text.defineSymbolAt(symbol, 1)

    val image = emit(fixture.file)
    val entry = image.symbol("entry")

    assert(entry.shndx == image.sectionIndex(".text"))
    assert(entry.value == 1)
    assert(entry.size == 3)
    assert(entry.symType == 2)
  }

  test("an undefined symbol has shndx zero and is still named") {
    val fixture = sample(Arch.AMD64)
    fixture.file.symbol("external", Binding.Global, SymbolType.Func)

    val image = emit(fixture.file)
    val external = image.symbol("external")
    assert(external.shndx == 0)
    assert(external.binding == STB_GLOBAL)
  }

  test("symbol names share storage in the string table") {
    val fixture = sample(Arch.AMD64)
    fixture.file.symbol("repeated", Binding.Global, SymbolType.Func)
    fixture.file.symbol("repeated", Binding.Global, SymbolType.Object)

    val image = emit(fixture.file)
    val first = image.symbols.count(_.name == "repeated")
    assert(first == 2)
        // The table starts with a null byte, then the name once.
    assert(image.section(".strtab").size == "repeated".length + 2)
  }

  test("an empty file is still a valid object") {
    val image = emit(new ObjectFile(Arch.AMD64))

    assert(image.eType == ET_REL)
    assert(image.sectionHeaderCount == 4) // null, symtab, strtab, shstrtab
    assert(image.symbols.length == 1) // the null entry
  }

  test("writing is deterministic") {
    val first = Elf64Writer.write(sample(Arch.AMD64).file)
    val second = Elf64Writer.write(sample(Arch.AMD64).file)
    assert(first.toSeq == second.toSeq)
  }
}
