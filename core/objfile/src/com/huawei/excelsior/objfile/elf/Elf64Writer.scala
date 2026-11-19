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
import xscala.io.{ByteBuffer, DataOutput}
import xscala.util.MathUtils.alignUp

import scala.collection.mutable

/** Relocatable ELF64 object writer.
  *
  * The file format is the same for every 64-bit target; only `e_machine` and
  * the numbering of the relocation types differ, so one writer serves
  * [[Arch.AMD64]] and [[Arch.ARM64]] alike. The target is taken from the
  * [[ObjectFile]] itself rather than passed in, so a file whose relocations
  * belong to another machine is rejected instead of silently mis-encoded.
  *
  * Emits a single `ET_REL` file. There are no program headers and no dynamic
  * information: turning an object into an executable is the system linker's
  * job, this writer only describes one unit of its input.
  *
  * Emission order:
  *
  *   1. the `Elf64_Ehdr`;
  *   2. content of every section, each aligned to its own `sh_addralign`,
  *      BSS sections occupying no file space;
  *   3. the section header table.
  *
  * The header table is placed after the content because the header size is
  * fixed, whereas content sizes depend on the input.
  */
object Elf64Writer {

  // System V ABI constants.
  private val EI_NIDENT = 16
  private val ELFCLASS64 = 2
  private val ELFDATA2LSB = 1
  private val EV_CURRENT = 1
  private val ELFOSABI_NONE = 0

  private val ET_REL = 1

  private val SHT_NULL = 0
  private val SHT_PROGBITS = 1
  private val SHT_SYMTAB = 2
  private val SHT_STRTAB = 3
  private val SHT_RELA = 4
  private val SHT_NOBITS = 8
  private val SHT_INIT_ARRAY = 14

  private val SHF_WRITE = 0x1L
  private val SHF_ALLOC = 0x2L
  private val SHF_EXECINSTR = 0x4L
  private val SHF_INFO_LINK = 0x40L

  private val SHN_UNDEF = 0
  private val SHN_ABS = 0xfff1

  private val STB_LOCAL = 0
  private val STB_GLOBAL = 1

  /** Sizes of the ELF64 structures this writer emits. */
  private val EHDR_SIZE = 64
  private val SHDR_SIZE = 64
  private val SYM_SIZE = 24
  private val RELA_SIZE = 24

  private val RELA_PREFIX = ".rela"

  private val SYMTAB_NAME = ".symtab"
  private val STRTAB_NAME = ".strtab"
  private val SHSTRTAB_NAME = ".shstrtab"

  /** Serialises `file` as a relocatable ELF64 object for the file's own
    * architecture.
    */
  def write(file: ObjectFile): Array[Byte] = {
    val out = new ByteBuffer(1024)
    writeTo(file, out)
    out.toByteArray
  }

  /** Serialises `file` as a relocatable ELF64 object for the file's own
    * architecture.
    */
  def writeTo(file: ObjectFile, out: DataOutput): Unit = {
    new Emitter(file).emit(out)
  }

  /** Value of `e_machine` for `arch`, per the System V ABI register of
    * machine identifiers.
    */
  private def machineOf(arch: Arch): Int = arch match {
    case Arch.AMD64 => 62
    case Arch.ARM64 => 183
    case Arch.CBC =>
      throw new IllegalArgumentException(s"$arch is not an ELF machine")
  }

  /** A section as it will appear in the output, independent of where its bytes
    * come from.
    */
  private case class OutSection(name: String,
                                shType: Int,
                                flags: Long,
                                alignment: Int,
                                size: Long,
                                link: Int,
                                info: Int,
                                entsize: Long,
                                emit: DataOutput => Unit) {

    def isNoBits: Boolean = shType == SHT_NOBITS
  }

  private case class SymEntry(nameOffset: Long,
                              binding: Int,
                              symType: Int,
                              shndx: Int,
                              value: Long,
                              size: Long)

  /** String table builder; `offsetOf` is idempotent per string, so repeated
    * names share storage.
    */
  private final class StrTab {
    private val buf = new ByteBuffer
    // The empty name is pre-registered at offset 0: the null section header
    // names nothing, and appending a second empty string would push its
    // sh_name past the end of the table.
    private val offsets = mutable.LinkedHashMap.empty[String, Long] += ("" -> 0L)

    buf.putByte(0)

    def length: Long = buf.length.toLong

    def offsetOf(s: String): Long = {
      offsets.getOrElseUpdate(s, {
        val at = buf.length.toLong
        buf.putBytes(s.getBytes(StrTab.CHARSET))
        buf.putByte(0)
        at
      })
    }

    def bytes: Array[Byte] = buf.toByteArray
  }

  private object StrTab {
    val CHARSET = java.nio.charset.StandardCharsets.UTF_8
  }

  /** Builds the whole file in memory order, then writes it out. */
  private final class Emitter(file: ObjectFile) {

    private val inputSections: IndexedSeq[Section] = file.allSections.toIndexedSeq

    /** Index of each input section in the output section table (0 is NULL). */
    private val sectionIndex: Map[Section, Int] = {
      inputSections.zipWithIndex.map { case (s, i) => s -> (i + 1) }.toMap
    }

    private val strtab = new StrTab

    /** Symbol index of every named symbol, filled while building the table. */
    private val symbolIndices = mutable.LinkedHashMap.empty[Symbol, Int]

    /** Symbols in output order: null entry, section symbols, locals, globals. */
    private val symbols: IndexedSeq[SymEntry] = buildSymbols()

    private val firstGlobalIndex: Int = {
      symbols.indexWhere(e => e.binding != STB_LOCAL) match {
        case -1    => symbols.length
        case index => index
      }
    }

    private val relaSections: IndexedSeq[(Section, Array[Byte])] = {
      for (s <- inputSections if s.hasRelocations) yield {
        (s, encodeRelocations(s))
      }
    }

    private val shstrtab = new StrTab

    private val outSections: IndexedSeq[OutSection] = buildOutSections()

    /** File offset of every out section, plus the section header table. */
    private val sectionOffsets: IndexedSeq[Long] = {
      val result = mutable.ArrayBuffer.empty[Long]
      var offset = EHDR_SIZE.toLong
      for ((s, index) <- outSections.zipWithIndex) {
        // The null section sits at offset 0 and has no alignment to honour.
        if (index == 0) {
          result += 0L
        } else {
          val alignment = s.alignment max 1
          if (s.isNoBits) {
            result += alignUp(offset, alignment)
          } else {
            offset = alignUp(offset, alignment)
            result += offset
            offset += s.size
          }
        }
      }
      result.toIndexedSeq
    }

    private val shoff: Long = {
      var last = EHDR_SIZE.toLong
      for ((s, index) <- outSections.zipWithIndex if index > 0) {
        val end = sectionOffsets(index) + (if (s.isNoBits) 0 else s.size)
        last = last max end
      }
      alignUp(last, 8)
    }

    private val shstrtabIndex: Int = outSections.indexWhere(_.name == SHSTRTAB_NAME)

    def emit(out: DataOutput): Unit = {
      writeHeader(out)
      writeContents(out)
      writeSectionHeaders(out)
    }

    private def writeHeader(out: DataOutput): Unit = {
      out.putByte(0x7f)
      out.putByte('E')
      out.putByte('L')
      out.putByte('F')
      out.putByte(ELFCLASS64)
      out.putByte(ELFDATA2LSB)
      out.putByte(EV_CURRENT)
      out.putByte(ELFOSABI_NONE)
      out.putByte(0) // ABI version
      out.putZeroes(EI_NIDENT - 9) // padding of e_ident

      out.putW16(ET_REL)
      out.putW16(machineOf(file.arch))
      out.putW32(EV_CURRENT)
      out.putW64(0) // e_entry
      out.putW64(0) // e_phoff
      out.putW64(shoff)
      out.putW32(0) // e_flags
      out.putW16(EHDR_SIZE)
      out.putW16(0) // e_phentsize
      out.putW16(0) // e_phnum
      out.putW16(SHDR_SIZE)
      out.putW16(outSections.length)
      out.putW16(shstrtabIndex)
    }

    private def writeContents(out: DataOutput): Unit = {
      var written = EHDR_SIZE.toLong
      for ((s, i) <- outSections.zipWithIndex if !s.isNoBits) {
        val target = sectionOffsets(i)
        while (written < target) {
          out.putByte(0)
          written += 1
        }
        s.emit(out)
        written += s.size
      }
      while (written < shoff) {
        out.putByte(0)
        written += 1
      }
    }

    private def writeSectionHeaders(out: DataOutput): Unit = {
      for ((s, i) <- outSections.zipWithIndex) {
        out.putW32(shstrtab.offsetOf(s.name).toInt)
        out.putW32(s.shType)
        out.putW64(s.flags)
        out.putW64(0) // sh_addr, always zero in ET_REL
        out.putW64(sectionOffsets(i))
        out.putW64(s.size)
        out.putW32(s.link)
        out.putW32(s.info)
        out.putW64(s.alignment.toLong)
        out.putW64(s.entsize)
      }
    }

    /** Every section symbol sits right after the null entry, in input order,
      * so its symbol index is simply its section index.
      */
    private def buildSymbols(): IndexedSeq[SymEntry] = {
      val nullEntry = SymEntry(0, STB_LOCAL, SymbolType.NoType.code, SHN_UNDEF, 0, 0)

      val sectionEntries = {
        for (s <- inputSections) yield {
          SymEntry(0, STB_LOCAL, SymbolType.Section.code, sectionIndex(s), 0, 0)
        }
      }

      val known = file.allSymbols
      val head = nullEntry +: sectionEntries

      // Locals must precede globals: sh_info points at the first non-local.
      val locals = known.filter(_.binding == Binding.Local)
      val globals = known.filter(_.binding == Binding.Global)
      val ordered = locals ++ globals

      var index = head.length
      for (symbol <- ordered) {
        symbolIndices(symbol) = index
        index += 1
      }

      head ++ ordered.map(entryOf)
    }

    private def entryOf(symbol: Symbol): SymEntry = {
      val binding = symbol.binding match {
        case Binding.Local  => STB_LOCAL
        case Binding.Global => STB_GLOBAL
      }

      val shndx = symbol.section match {
        case None      => SHN_UNDEF
        case Some(sec) => sectionIndex.getOrElse(sec, SHN_ABS)
      }

      val nameOffset = if (symbol.name.isEmpty) 0L else strtab.offsetOf(symbol.name)

      SymEntry(nameOffset, binding, symbol.symbolType.code, shndx, symbol.value, symbol.size)
    }

    /** Index of `symbol` in the output symbol table. A relocation against a
      * symbol that never made it into the table is a caller bug, so fail
      * loudly instead of silently pointing at the null entry.
      */
    private def symbolIndex(symbol: Symbol): Int = {
      symbolIndices.getOrElse(symbol, {
        throw new IllegalArgumentException(s"relocation target not in symbol table: $symbol")
      })
    }

    private def encodeRelocations(section: Section): Array[Byte] = {
      val buf = new ByteBuffer(section.relocationsByOffset.length * RELA_SIZE)
      for (relocation <- section.relocationsByOffset) {
        val targetIndex = relocation.target match {
          case BySymbol(symbol) => symbolIndex(symbol)
          case BySection(sec)   => sectionIndex(sec)
        }
        val code = relocation.kind match {
          case elfKind: Elf64Relocation =>
            if (elfKind.arch != file.arch) {
              throw new IllegalArgumentException(
                s"relocation kind ${relocation.kind} belongs to ${elfKind.arch}, " +
                  s"but the file is ${file.arch}")
            }
            elfKind.code
          case other =>
            throw new IllegalArgumentException(
              s"relocation kind $other is not an ELF64 relocation")
        }
        buf.putW64(relocation.offset)
        buf.putW64((targetIndex.toLong << 32) | (code.toLong & 0xffffffffL))
        buf.putW64(relocation.addend)
      }
      buf.toByteArray
    }

    private def buildOutSections(): IndexedSeq[OutSection] = {
      val body = {
        for (s <- inputSections) yield {
          OutSection(
            name = s.name,
            shType = typeOf(s),
            flags = flagsOf(s),
            alignment = s.alignment,
            size = s.length,
            link = 0,
            info = 0,
            entsize = entSizeOf(s),
            emit = out => s.writeContentTo(out)
          )
        }
      }

      val rela = {
        for ((target, bytes) <- relaSections) yield {
          OutSection(
            name = s"$RELA_PREFIX${target.name}",
            shType = SHT_RELA,
            flags = SHF_INFO_LINK,
            alignment = 8,
            size = bytes.length.toLong,
            link = inputSections.length + relaSections.length + 1, // .symtab
            info = sectionIndex(target),
            entsize = RELA_SIZE,
            emit = out => out.putBytes(bytes)
          )
        }
      }

      val symtabBytes = encodeSymbols()
      val symtabIndex = 1 + inputSections.length + relaSections.length
      val strtabIndex = symtabIndex + 1

      val symtab = OutSection(
        name = SYMTAB_NAME,
        shType = SHT_SYMTAB,
        flags = 0,
        alignment = 8,
        size = symbols.length.toLong * SYM_SIZE,
        link = strtabIndex,
        info = firstGlobalIndex,
        entsize = SYM_SIZE,
        emit = out => out.putBytes(symtabBytes)
      )

      val strtabSection = OutSection(
        name = STRTAB_NAME,
        shType = SHT_STRTAB,
        flags = 0,
        alignment = 1,
        size = strtab.length,
        link = 0,
        info = 0,
        entsize = 0,
        emit = out => out.putBytes(strtab.bytes)
      )

      // Section names are collected only now, so the order of the shstrtab
      // matches the order of the section header table.
      for (s <- body ++ rela ++ Seq(symtab, strtabSection)) {
        shstrtab.offsetOf(s.name)
      }
      shstrtab.offsetOf(SHSTRTAB_NAME)

      val shstrtabSection = OutSection(
        name = SHSTRTAB_NAME,
        shType = SHT_STRTAB,
        flags = 0,
        alignment = 1,
        size = shstrtab.length,
        link = 0,
        info = 0,
        entsize = 0,
        emit = out => out.putBytes(shstrtab.bytes)
      )

      val nullSection = OutSection(
        name = "",
        shType = SHT_NULL,
        flags = 0,
        alignment = 0,
        size = 0,
        link = 0,
        info = 0,
        entsize = 0,
        emit = _ => ()
      )

      nullSection +: (body ++ rela ++ Seq(symtab, strtabSection, shstrtabSection))
    }

    private def encodeSymbols(): Array[Byte] = {
      val buf = new ByteBuffer(symbols.length * SYM_SIZE)
      for (entry <- symbols) {
        buf.putW32(entry.nameOffset.toInt)
        buf.putByte((entry.binding << 4) | (entry.symType & 0xf))
        buf.putByte(0) // st_other
        buf.putW16(entry.shndx & 0xffff)
        buf.putW64(entry.value)
        buf.putW64(entry.size)
      }
      buf.toByteArray
    }

    private def flagsOf(s: Section): Long = s.kind match {
      case SectionKind.Text      => SHF_ALLOC | SHF_EXECINSTR
      case SectionKind.Data      => SHF_ALLOC | SHF_WRITE
      case SectionKind.RData     => SHF_ALLOC
      case SectionKind.Bss       => SHF_ALLOC | SHF_WRITE
      case SectionKind.InitArray => SHF_ALLOC | SHF_WRITE
    }

    /** Section type, which for most kinds is just `SHT_PROGBITS`.
      *
      * [[SectionKind.InitArray]] is the exception: the loader finds the table by
      * its type, not by its name, so `SHT_INIT_ARRAY` is what makes it walk the
      * entries. A writable PROGBITS section with the same bytes would be inert.
      */
    private def typeOf(s: Section): Int = s.kind match {
      case SectionKind.Bss       => SHT_NOBITS
      case SectionKind.InitArray => SHT_INIT_ARRAY
      case _                     => SHT_PROGBITS
    }

    /** Entry size for table sections, zero for everything else.
      *
      * `SHT_INIT_ARRAY` entries are pointers, so `sh_entsize` is the target's
      * address size.
      */
    private def entSizeOf(s: Section): Long = s.kind match {
      case SectionKind.InitArray => file.arch.addressSize.toLong
      case _                     => 0L
    }
  }
}
