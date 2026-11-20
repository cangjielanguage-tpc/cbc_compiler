/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc.objfile.elf

import java.nio.{ByteBuffer, ByteOrder}

/** A section header as decoded from an object image. */
final case class ElfSection(name: String,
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
final case class ElfSymbol(name: String,
                           binding: Int,
                           symType: Int,
                           shndx: Int,
                           value: Long,
                           size: Long)

/** A relocation as decoded from an object image. */
final case class ElfRelocation(offset: Long, symbol: Int, code: Int, addend: Long)

/** Reader for the ELF64 relocatable images produced by [[Elf64Writer]].
  *
  * Tests decode the writer's output with this instead of inspecting headers by
  * hand, but the decoding deliberately shares no code with the writer: a wrong
  * constant on the writing side must not be matched by the same wrong constant
  * on the reading side, so every number here is written out literally from the
  * System V ABI rather than imported from the writer.
  */
final case class ElfImage(ident: IndexedSeq[Int],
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
                          sections: IndexedSeq[ElfSection],
                          symbols: IndexedSeq[ElfSymbol],
                          relocations: Map[Int, IndexedSeq[ElfRelocation]]) {

  /** Section with `name`; fails the test rather than returning an optional. */
  def section(name: String): ElfSection = {
    sections.find(_.name == name).getOrElse {
      throw new NoSuchElementException(s"no section '$name' in ${sections.map(_.name)}")
    }
  }

  def sectionIndex(name: String): Int = {
    val index = sections.indexWhere(_.name == name)
    assert(index >= 0, s"no section '$name' in ${sections.map(_.name)}")
    index
  }

  /** Relocations targeting the section at `index`, in file order. */
  def relocationsOf(index: Int): IndexedSeq[ElfRelocation] = {
    relocations.getOrElse(index, IndexedSeq.empty)
  }

  def symbol(name: String): ElfSymbol = {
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

object ElfImage {

  private val SYM_SIZE = 24
  private val SHDR_SIZE = 64
  private val RELA_SIZE = 24

  private val SHT_SYMTAB = 2
  private val SHT_RELA = 4

  def parse(image: Array[Byte]): ElfImage = {
    val buf = ByteBuffer.wrap(image).order(ByteOrder.LITTLE_ENDIAN)

    val ident = for (i <- 0 until 16) yield buf.get(i) & 0xff
    buf.position(16)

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
      ElfSection(stringAt(shstrtab, s.nameOffset), s.nameOffset, s.shType, s.flags, s.addr, s.offset,
        s.size, s.link, s.info, s.alignment, s.entsize)
    }

    val symbols = {
      val index = raw.indexWhere(_.shType == SHT_SYMTAB)
      if (index < 0) {
        IndexedSeq.empty[ElfSymbol]
      } else {
        val table = raw(index)
        val strtab = if (table.link != 0 && table.link < raw.length) raw(table.link) else null
        val count = (table.size / SYM_SIZE).toInt
        for (i <- 0 until count) yield {
          buf.position((table.offset + i * SYM_SIZE).toInt)
          val nameOffset = buf.getInt.toLong & 0xffffffffL
          val info = buf.get & 0xff
          buf.get // st_other
          val shndxValue = buf.getShort & 0xffff
          val value = buf.getLong
          val size = buf.getLong
          ElfSymbol(stringAt(strtab, nameOffset), info >> 4, info & 0xf,
            shndxValue, value, size)
        }
      }
    }

    val relocations = {
      val result = scala.collection.mutable.LinkedHashMap.empty[Int, IndexedSeq[ElfRelocation]]
      for (s <- raw if s.shType == SHT_RELA) {
        val count = (s.size / RELA_SIZE).toInt
        val entries = for (i <- 0 until count) yield {
          buf.position((s.offset + i * RELA_SIZE).toInt)
          val offset = buf.getLong
          val info = buf.getLong
          val addend = buf.getLong
          ElfRelocation(offset, (info >>> 32).toInt, (info & 0xffffffffL).toInt, addend)
        }
        result += (s.info -> (result.getOrElse(s.info, IndexedSeq.empty) ++ entries))
      }
      result.toMap
    }

    ElfImage(ident, eType, machine, version, entry, phoff, shoff, flags,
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
    buf.position((shoff + index * SHDR_SIZE).toInt)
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
