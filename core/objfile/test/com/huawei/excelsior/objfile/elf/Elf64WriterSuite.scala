/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.objfile.elf

import com.huawei.excelsior.common.Arch
import com.huawei.excelsior.objfile.ObjectFile
import com.huawei.excelsior.objfile.ObjectFile.*
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for [[Elf64Writer]].
  *
  * Everything here works on the bytes the writer returns, decoded by
  * [[Elf64Reader]]. No file is written and no external tool is run, so the
  * tests say something about the format itself rather than about the toolchain
  * that happens to be installed.
  *
  * Numbers are spelled out from the System V ABI on purpose: importing them
  * from the writer would let a wrong constant agree with itself.
  */
class Elf64WriterSuite extends AnyFunSuite with Matchers {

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

  private def emit(file: ObjectFile): Elf64Image = Elf64Reader.read(Elf64Writer.write(file))

  private def emit(sample: Sample): Elf64Image = emit(sample.file)

  test("ident carries the ELF magic, 64-bit little-endian encoding") {
    val image = emit(sample(Arch.AMD64).file)

    image.ident.take(4) shouldBe Seq(0x7f, 'E'.toInt, 'L'.toInt, 'F'.toInt)
    withClue("EI_CLASS must be ELFCLASS64") {
      image.ident(4) shouldBe 2
    }
    withClue("EI_DATA must be ELFDATA2LSB") {
      image.ident(5) shouldBe 1
    }
    withClue("EI_VERSION must be EV_CURRENT") {
      image.ident(6) shouldBe 1
    }
    withClue("EI_OSABI must be ELFOSABI_NONE") {
      image.ident(7) shouldBe 0
    }
  }

  test("header describes a relocatable object with no program headers") {
    val image = emit(sample(Arch.AMD64).file)

    image.eType shouldBe ET_REL
    image.entry shouldBe 0L
    image.programHeaderOffset shouldBe 0L
    image.programHeaderCount shouldBe 0
    image.programHeaderEntrySize shouldBe 0
    image.headerSize shouldBe 64
    image.sectionHeaderEntrySize shouldBe 64
  }

  test("e_machine follows the file's architecture") {
    emit(sample(Arch.AMD64).file).machine shouldBe EM_AMD64
    emit(sample(Arch.ARM64).file).machine shouldBe EM_AARCH64
  }

  test("a file for a non-ELF architecture is rejected") {
    val error = intercept[IllegalArgumentException] {
      Elf64Writer.write(new ObjectFile(Arch.CBC))
    }
    error.getMessage should include("cbc")
  }

  test("the section table starts with an empty null section") {
    val image = emit(sample(Arch.AMD64).file)

    val nullSection = image.sections.head
    nullSection.name shouldBe ""
    nullSection.shType shouldBe SHT_NULL
    nullSection.flags shouldBe 0L
    nullSection.offset shouldBe 0L
    nullSection.size shouldBe 0L
    nullSection.link shouldBe 0
    nullSection.info shouldBe 0
    nullSection.alignment shouldBe 0L
    nullSection.entsize shouldBe 0L
  }

  test("the null section names the empty string at offset zero") {
    val image = emit(sample(Arch.AMD64).file)

    // Decoding alone cannot catch this: a spurious second empty string in
    // shstrtab still reads back as "". What matters is the stored offset, since
    // offset zero is the string table's own null entry and must be shared.
    image.sections.head.nameOffset shouldBe 0L
    Elf64Reader.read(Elf64Writer.write(new ObjectFile(Arch.AMD64)))
      .sections.head.nameOffset shouldBe 0L
  }

  test("input sections keep their order, name, flags and type") {
    val image = emit(sample(Arch.AMD64).file)

    val text = image.section(".text")
    text.shType shouldBe SHT_PROGBITS
    text.flags shouldBe (SHF_ALLOC | SHF_EXECINSTR)
    text.alignment shouldBe 16L
    text.size shouldBe 3L

    val data = image.section(".data")
    data.shType shouldBe SHT_PROGBITS
    data.flags shouldBe (SHF_ALLOC | SHF_WRITE)
    data.size shouldBe 8L

    val bss = image.section(".bss")
    withClue("BSS must be SHT_NOBITS") {
      bss.shType shouldBe 8
    }
    bss.flags shouldBe (SHF_ALLOC | SHF_WRITE)
    bss.size shouldBe 16L

    val names = image.sections.map(_.name).filter(_.nonEmpty)
    names.take(3) shouldBe Seq(".text", ".data", ".bss")
  }

  test("read-only sections are allocated but neither writable nor executable") {
    val file = new ObjectFile(Arch.AMD64)
    file.section(".rodata", SectionKind.RData, 4).putZeroes(4)

    emit(file).section(".rodata").flags shouldBe SHF_ALLOC
  }

  test("init array sections are typed so the loader walks them") {
    for (arch <- Seq(Arch.AMD64, Arch.ARM64)) {
      val file = new ObjectFile(arch)
      val initArray = file.section(".init_array", SectionKind.InitArray, 8)
      initArray.putZeroes(arch.addressSize)

      val section = emit(file).section(".init_array")

      // The type is what makes the loader call the entry; the same bytes in a
      // PROGBITS section would be inert, so this assertion is the whole point.
      withClue(s"$arch: init_array must be SHT_INIT_ARRAY") {
        section.shType shouldBe SHT_INIT_ARRAY
      }
      withClue(s"$arch: init_array must be writable") {
        section.flags shouldBe (SHF_ALLOC | SHF_WRITE)
      }
      withClue(s"$arch: an entry is a pointer, so sh_entsize is the address size") {
        section.entsize shouldBe arch.addressSize.toLong
      }
      section.size shouldBe arch.addressSize.toLong
    }
  }

  test("e_shstrndx points at the section name table") {
    val image = emit(sample(Arch.AMD64).file)
    image.sections(image.sectionHeaderStringTableIndex).name shouldBe ".shstrtab"
  }

  test("content of a stored section is written at its own offset") {
    val file = new ObjectFile(Arch.AMD64)
    file.section(".text", SectionKind.Text, 16).putBytes(Array[Byte](7, 8, 9))

    emit(file).contentOf(".text").toSeq shouldBe Seq[Byte](7, 8, 9)
  }

  test("section content is aligned to the section's own alignment") {
    val file = new ObjectFile(Arch.AMD64)
    file.section(".a", SectionKind.Text, 1).putBytes(Array[Byte](1))
    file.section(".b", SectionKind.Text, 64).putBytes(Array[Byte](2))

    emit(file).section(".b").offset % 64 shouldBe 0L
  }

  test("a BSS section occupies no file space") {
    val file = new ObjectFile(Arch.AMD64)
    file.section(".text", SectionKind.Text, 1).putBytes(Array[Byte](1, 2, 3, 4))
    file.bssSection(".bss", 8).reserve(1 << 16)
    file.section(".data", SectionKind.Data, 1).putBytes(Array[Byte](5, 6, 7, 8))

    val image = emit(file)

    // The bug this guards: reserving file space for NOBITS shifts everything
    // after it, so .data would decode as zeros or garbage instead of 5..8.
    image.contentOf(".data").toSeq shouldBe Seq[Byte](5, 6, 7, 8)
    image.section(".data").offset should be < (image.section(".bss").size + 64)
  }

  test("section headers never overlap the section header table") {
    val image = emit(sample(Arch.AMD64).file)

    for (s <- image.sections if s.shType != SHT_NULL && s.shType != 8) {
      withClue(s"section '${s.name}' runs past the section header table") {
        (s.offset + s.size) should be <= image.sectionHeaderOffset
      }
    }
  }

  test("a relocated section is accompanied by a RELA section") {
    val fixture = sample(Arch.AMD64)
    val target = fixture.file.symbol("target", Binding.Global, SymbolType.Func)
    fixture.text.reloc(0, Amd64Relocation.R_X86_64_PLT32, BySymbol(target))

    val image = emit(fixture.file)
    val rela = image.section(".rela.text")

    rela.shType shouldBe SHT_RELA
    rela.entsize shouldBe 24L
    rela.info shouldBe image.sectionIndex(".text")
    rela.link shouldBe image.sectionIndex(".symtab")
    withClue("SHT_RELA for a section carries SHF_INFO_LINK") {
      rela.flags shouldBe 0x40L
    }
  }

  test("an unrelocated section gets no RELA section") {
    val image = emit(sample(Arch.AMD64).file)
    image.sections.map(_.name) should not contain ".rela.data"
  }

  test("relocation records carry offset, symbol, type and addend") {
    val fixture = sample(Arch.AMD64)
    val target = fixture.file.symbol("callee", Binding.Global, SymbolType.Func)
    fixture.text.reloc(1, Amd64Relocation.R_X86_64_PLT32, BySymbol(target), -4)

    val image = emit(fixture.file)
    val entry = image.relocationsOf(image.sectionIndex(".text")).head

    entry.offset shouldBe 1L
    entry.code shouldBe 4
    entry.addend shouldBe -4L
    image.symbols(entry.symbol).name shouldBe "callee"
  }

  test("amd64 relocation codes are encoded in full") {
    val fixture = sample(Arch.AMD64)
    val target = fixture.file.symbol("target", Binding.Global, SymbolType.Func)
    val text = fixture.text
    text.reloc(0, Amd64Relocation.R_X86_64_64, BySymbol(target))
    text.reloc(0, Amd64Relocation.R_X86_64_32, BySymbol(target))
    text.reloc(0, Amd64Relocation.R_X86_64_32S, BySymbol(target))
    text.reloc(0, Amd64Relocation.R_X86_64_PC64, BySymbol(target))

    emit(fixture.file).relocationsOf(1).map(_.code) shouldBe Seq(1, 10, 11, 24)
  }

  test("arm64 relocation codes above 255 survive encoding") {
    val fixture = sample(Arch.ARM64)
    val target = fixture.file.symbol("target", Binding.Global, SymbolType.Func)
    val text = fixture.text
    text.reloc(0, Arm64Relocation.R_AARCH64_ABS64, BySymbol(target))
    text.reloc(4, Arm64Relocation.R_AARCH64_CALL26, BySymbol(target))
    text.reloc(8, Arm64Relocation.R_AARCH64_ADR_PREL_PG_HI21, BySymbol(target))

    // A code masked to a byte would turn 257 into 1 and 283 into 27 here.
    emit(fixture.file).relocationsOf(1).map(_.code) shouldBe Seq(257, 283, 275)
  }

  test("a relocation whose architecture differs from the file is rejected") {
    val fixture = sample(Arch.AMD64)
    val target = fixture.file.symbol("target", Binding.Global, SymbolType.Func)
    fixture.text.reloc(0, Arm64Relocation.R_AARCH64_CALL26, BySymbol(target))

    val error = intercept[IllegalArgumentException] {
      Elf64Writer.write(fixture.file)
    }
    error.getMessage should include("arm64")
    error.getMessage should include("amd64")
  }

  test("a relocation against a section names that section") {
    val fixture = sample(Arch.AMD64)
    fixture.text.reloc(0, Amd64Relocation.R_X86_64_64, BySection(fixture.data))

    val image = emit(fixture.file)
    // Section symbols come right after the null entry, in input order.
    val dataIndex = image.sectionIndex(".data")
    val entry = image.relocationsOf(image.sectionIndex(".text")).head

    entry.symbol shouldBe dataIndex
    image.symbols(entry.symbol).symType shouldBe STT_SECTION
  }

  test("a symbol known only through a relocation still reaches the table") {
    val fixture = sample(Arch.AMD64)
    val stray = new Symbol("stray", Binding.Global, SymbolType.Func)
    fixture.text.reloc(0, Amd64Relocation.R_X86_64_64, BySymbol(stray))

    // The bug this guards: encoding a relocation against a symbol that the
    // writer never indexed would silently point at the null entry.
    val image = emit(fixture.file)
    val entry = image.relocationsOf(image.sectionIndex(".text")).head
    image.symbols(entry.symbol).name shouldBe "stray"
  }

  test("the symbol table starts with a null entry and section symbols") {
    val image = emit(sample(Arch.AMD64).file)

    image.symbols.head.name shouldBe ""
    image.symbols.head.shndx shouldBe 0

    val sectionSymbols = image.symbols.filter(_.symType == STT_SECTION)
    // Every input section gets one, and the only other sections are null,
    // symtab, strtab and shstrtab.
    sectionSymbols.length shouldBe (image.sectionHeaderCount - 4)
    sectionSymbols.map(_.name) should contain only ""
    sectionSymbols.map(_.binding) should contain only STB_LOCAL
  }

  test("locals precede globals and sh_info marks the boundary") {
    val fixture = sample(Arch.AMD64)
    fixture.file.symbol("local_one", Binding.Local, SymbolType.Func)
    fixture.file.symbol("global_one", Binding.Global, SymbolType.Func)
    fixture.file.symbol("local_two", Binding.Local, SymbolType.Object)

    val image = emit(fixture.file)
    val symtab = image.section(".symtab")

    symtab.shType shouldBe SHT_SYMTAB
    symtab.entsize shouldBe 24L
    symtab.link shouldBe image.sectionIndex(".strtab")

    val firstGlobal = symtab.info
    image.symbols(firstGlobal).name shouldBe "global_one"
    image.symbols.take(firstGlobal).map(_.binding) should contain only STB_LOCAL
    image.symbols.drop(firstGlobal).map(_.binding) should contain only STB_GLOBAL
  }

  test("a defined symbol carries its section index, value and size") {
    val fixture = sample(Arch.AMD64)
    val symbol = new Symbol("entry", Binding.Global, SymbolType.Func, size = 3)
    fixture.text.defineSymbolAt(symbol, 1)

    val image = emit(fixture.file)
    val entry = image.symbol("entry")

    entry.shndx shouldBe image.sectionIndex(".text")
    entry.value shouldBe 1L
    entry.size shouldBe 3L
    entry.symType shouldBe 2
  }

  test("an undefined symbol has shndx zero and is still named") {
    val fixture = sample(Arch.AMD64)
    fixture.file.symbol("external", Binding.Global, SymbolType.Func)

    val external = emit(fixture.file).symbol("external")
    external.shndx shouldBe 0
    external.binding shouldBe STB_GLOBAL
  }

  test("symbol names share storage in the string table") {
    val fixture = sample(Arch.AMD64)
    fixture.file.symbol("repeated", Binding.Global, SymbolType.Func)
    fixture.file.symbol("repeated", Binding.Global, SymbolType.Object)

    val image = emit(fixture.file)
    image.symbols.count(_.name == "repeated") shouldBe 2
    // The table starts with a null byte, then the name once.
    image.section(".strtab").size shouldBe ("repeated".length + 2)
  }

  test("an empty file is still a valid object") {
    val image = emit(new ObjectFile(Arch.AMD64))

    image.eType shouldBe ET_REL
    image.sectionHeaderCount shouldBe 4 // null, symtab, strtab, shstrtab
    image.symbols.length shouldBe 1 // the null entry
  }

  test("writing is deterministic") {
    val first = Elf64Writer.write(sample(Arch.AMD64).file)
    val second = Elf64Writer.write(sample(Arch.AMD64).file)
    first.toSeq shouldBe second.toSeq
  }
}