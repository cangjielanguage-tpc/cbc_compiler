/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.objfile.elf

import java.nio.{ByteBuffer, ByteOrder}

/** A section header as decoded from an object image. */
final case class Elf64Section(name: String,
                              nameOffset: Long,
                              shType: Int,
                              flags: Long,
                              addr: Long,
                              offset: Long,
                              size: Long,
                              link: Int,
                              info: Int,
                              alignment: Long,
                              entsize: Long)

/** A symbol as decoded from an object image. */
final case class Elf64Symbol(name: String,
                             binding: Int,
                             symType: Int,
                             shndx: Int,
                             value: Long,
                             size: Long)

/** A relocation as decoded from an object image. */
final case class Elf64RelocationEntry(offset: Long, symbol: Int, code: Int, addend: Long)

/** A relocatable ELF64 image, decoded by [[Elf64Reader]].
  *
  * The header fields are kept as they appear in `Elf64_Ehdr`, because the point
  * of decoding is to see what was written. Section names are resolved through
  * `e_shstrndx`, symbol names through `sh_link` of the symbol table.
  */
final case class Elf64Image(ident: IndexedSeq[Int],
                            eType: Int,
                            machine: Int,
                            version: Long,
                            entry: Long,
                            programHeaderOffset: Long,
                            sectionHeaderOffset: Long,
                            flags: Long,
                            headerSize: Int,
                            programHeaderEntrySize: Int,
                            programHeaderCount: Int,
                            sectionHeaderEntrySize: Int,
                            sectionHeaderCount: Int,
                            sectionHeaderStringTableIndex: Int,
                            image: Array[Byte],
                            sections: IndexedSeq[Elf64Section],
                            symbols: IndexedSeq[Elf64Symbol],
                            relocations: Map[Int, IndexedSeq[Elf64RelocationEntry]]) {

  /** Section with `name`; fails rather than returning an optional. */
  def section(name: String): Elf64Section = {
    sections.find(_.name == name).getOrElse {
      throw new NoSuchElementException(s"no section '$name' in ${sections.map(_.name)}")
    }
  }

  def sectionIndex(name: String): Int = {
    val index = sections.indexWhere(_.name == name)
    if (index < 0) {
      throw new NoSuchElementException(s"no section '$name' in ${sections.map(_.name)}")
    }
    index
  }

  /** Relocations targeting the section at `index`, in file order. */
  def relocationsOf(index: Int): IndexedSeq[Elf64RelocationEntry] = {
    relocations.getOrElse(index, IndexedSeq.empty)
  }

  def symbol(name: String): Elf64Symbol = {
    symbols.find(_.name == name).getOrElse {
      throw new NoSuchElementException(s"no symbol '$name' in ${symbols.map(_.name)}")
    }
  }

  /** Bytes of a section, empty for a section that occupies no file space. */
  def contentOf(name: String): Array[Byte] = {
    val s = section(name)
    val start = s.offset.toInt
    java.util.Arrays.copyOfRange(image, start, start + s.size.toInt)
  }
}

/** Reader for the relocatable ELF64 images produced by [[Elf64Writer]].
  *
  * Tag values and structure sizes come from [[Elf64Constants]], which the
  * writer uses too. Decoding and encoding therefore cannot disagree about them,
  * so the unit tests spell the numbers out once more from the System V ABI
  * rather than trusting either side.
  */
object Elf64Reader {

  def read(image: Array[Byte]): Elf64Image = {
    val buf = ByteBuffer.wrap(image).order(ByteOrder.LITTLE_ENDIAN)

    val ident = for (i <- 0 until Elf64Constants.EI_NIDENT) yield buf.get(i) & 0xff
    buf.position(Elf64Constants.EI_NIDENT)

    val eType = buf.getShort & 0xffff
    val machine = buf.getShort & 0xffff
    val version = buf.getInt.toLong & 0xffffffffL
    val entry = buf.getLong
    val phoff = buf.getLong
    val shoff = buf.getLong
    val flags = buf.getInt.toLong & 0xffffffffL
    val ehsize = buf.getShort & 0xffff
    val phentsize = buf.getShort & 0xffff
    val phnum = buf.getShort & 0xffff
    val shentsize = buf.getShort & 0xffff
    val shnum = buf.getShort & 0xffff
    val shstrndx = buf.getShort & 0xffff

    val raw = for (i <- 0 until shnum) yield readSectionHeader(buf, shoff, i)

    val shstrtab = if (shstrndx != 0 && shstrndx < raw.length) raw(shstrndx) else null

    def stringAt(table: RawHeader, offset: Long): String = {
      if (table == null || offset == 0) {
        return ""
      }
      val start = (table.offset + offset).toInt
      var end = start
      while (image(end) != 0) {
        end += 1
      }
      new String(image, start, end - start, java.nio.charset.StandardCharsets.UTF_8)
    }

    val sections = raw.map { s =>
      Elf64Section(stringAt(shstrtab, s.nameOffset), s.nameOffset, s.shType, s.flags,
        s.addr, s.offset, s.size, s.link, s.info, s.alignment, s.entsize)
    }

    val symbols = {
      val index = raw.indexWhere(_.shType == Elf64Constants.SHT_SYMTAB)
      if (index < 0) {
        IndexedSeq.empty[Elf64Symbol]
      } else {
        val table = raw(index)
        val strtab = if (table.link != 0 && table.link < raw.length) raw(table.link) else null
        val count = (table.size / Elf64Constants.SYM_SIZE).toInt
        for (i <- 0 until count) yield {
          buf.position((table.offset + i * Elf64Constants.SYM_SIZE).toInt)
          val nameOffset = buf.getInt.toLong & 0xffffffffL
          val info = buf.get & 0xff
          buf.get // st_other
          val shndxValue = buf.getShort & 0xffff
          val value = buf.getLong
          val size = buf.getLong
          Elf64Symbol(stringAt(strtab, nameOffset), info >> 4, info & 0xf,
            shndxValue, value, size)
        }
      }
    }

    val relocations = {
      val result =
        scala.collection.mutable.LinkedHashMap.empty[Int, IndexedSeq[Elf64RelocationEntry]]
      for (s <- raw if s.shType == Elf64Constants.SHT_RELA) {
        val count = (s.size / Elf64Constants.RELA_SIZE).toInt
        val entries = for (i <- 0 until count) yield {
          buf.position((s.offset + i * Elf64Constants.RELA_SIZE).toInt)
          val offset = buf.getLong
          val info = buf.getLong
          val addend = buf.getLong
          Elf64RelocationEntry(offset, (info >>> 32).toInt, (info & 0xffffffffL).toInt, addend)
        }
        result += (s.info -> (result.getOrElse(s.info, IndexedSeq.empty) ++ entries))
      }
      result.toMap
    }

    Elf64Image(ident, eType, machine, version, entry, phoff, shoff, flags,
      ehsize, phentsize, phnum, shentsize, shnum, shstrndx, image, sections, symbols, relocations)
  }

  /** A section header as it appears on disk, before names are resolved. */
  private case class RawHeader(nameOffset: Long,
                               shType: Int,
                               flags: Long,
                               addr: Long,
                               offset: Long,
                               size: Long,
                               link: Int,
                               info: Int,
                               alignment: Long,
                               entsize: Long)

  private def readSectionHeader(buf: ByteBuffer, shoff: Long, index: Int): RawHeader = {
    buf.position((shoff + index * Elf64Constants.SHDR_SIZE).toInt)
    val nameOffset = buf.getInt.toLong & 0xffffffffL
    val shType = buf.getInt
    val flags = buf.getLong
    val addr = buf.getLong
    val offset = buf.getLong
    val size = buf.getLong
    val link = buf.getInt
    val info = buf.getInt
    val alignment = buf.getLong
    val entsize = buf.getLong
    RawHeader(nameOffset, shType, flags, addr, offset, size, link, info, alignment, entsize)
  }
}
