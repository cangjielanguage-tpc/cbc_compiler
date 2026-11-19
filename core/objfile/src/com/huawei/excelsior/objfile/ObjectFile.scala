/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.objfile

import com.huawei.excelsior.common.Arch
import xscala.io.{ByteBuffer, DataOutput}
import xscala.util.MathUtils.alignUp

import scala.collection.mutable

/** Relocation kind, opaque to the format-neutral model.
  *
  * Each writer defines its own enumerations (for example
  * [[com.huawei.excelsior.objfile.elf.Amd64Relocation]]) and interprets them
  * when emitting. Arch-specific relocations have no lossless neutral form, so
  * there is deliberately no common enum here.
  */
trait RelocationKind

/** Semantic class of a section. The writer derives per-format names and flags,
  * unless the caller supplied an explicit name through [[Section.name]].
  *
  * [[InitArray]] is a table of pointers the loader walks after mapping the
  * image, each one to a function that performs some part of the unit's
  * initialisation. The section holds no code of its own: the functions it
  * points at live in [[Text]].
  */
enum SectionKind { case Text, Data, RData, Bss, InitArray }

/** ELF-style symbol binding. */
enum Binding { case Local, Global }

/** Symbol type as it appears in the symbol table. */
enum SymbolType(val code: Int) {
  case NoType  extends SymbolType(0)
  case Object  extends SymbolType(1)
  case Func    extends SymbolType(2)
  case Section extends SymbolType(3)
  case File    extends SymbolType(4)
}

/** Target of a relocation: either a symbol or a section base. */
sealed trait RelocationTarget

case class BySymbol(symbol: Symbol) extends RelocationTarget

case class BySection(section: Section) extends RelocationTarget

/** A symbol to be placed in the output symbol table.
  *
  * Instances are identity objects: the writer assigns indices to them, so two
  * distinct `Symbol`s with the same name stay distinct.
  *
  * `value` is the byte offset of the symbol inside `section`. A symbol with
  * `section == None` is undefined (an import).
  */
class Symbol(
  val name: String,
  val binding: Binding = Binding.Local,
  val symbolType: SymbolType = SymbolType.NoType,
  var section: Option[Section] = None,
  var value: Long = 0,
  val size: Long = 0
) {

  def isUndefined = section.isEmpty

  def define(section: Section, value: Long): Unit = {
    this.section = Some(section)
    this.value = value
  }

  override def toString = {
    val where = section.map(s => s"${s.name}+$value").getOrElse("UND")
    s"$name ($where, $binding, $symbolType)"
  }
}

/** A relocation to be emitted against the section that contains it. */
case class Relocation(offset: Long, kind: RelocationKind, target: RelocationTarget, addend: Long)

/** Common state of every section: identity, size, symbols and relocations.
  *
  * Content-bearing and BSS sections differ in how content is populated, and
  * that difference is expressed by the two subclasses rather than by runtime
  * checks: [[ContentSection]] appends bytes, [[BssSection]] can only grow.
  * Emission is polymorphic, so a format writer iterates sections without
  * branching on their kind.
  */
sealed abstract class Section(val name: String, val kind: SectionKind, val alignment: Int) {

  private val relocations = mutable.ArrayBuffer.empty[Relocation]
  private val symbols = mutable.ArrayBuffer.empty[Symbol]
  private var reservedLength = 0L

  def length: Long = reservedLength

  /** True for sections that occupy no space in the file and are zeroed at
    * load time. Format writers map this to their own representation, for
    * example `SHT_NOBITS` in ELF.
    */
  def isBss: Boolean

  /** Writes this section's content, which is empty for a BSS section. */
  def writeContentTo(out: DataOutput): Unit

  protected final def advance(size: Int): Long = {
    val at = reservedLength
    reservedLength += size
    at
  }

  protected final def setLength(value: Long): Unit = reservedLength = value

  def defineSymbol(symbol: Symbol): Symbol = defineSymbolAt(symbol, length)

  /** Defines `symbol` at an explicit offset, for callers that learned the
    * offset before the content was appended (label positions, resolved
    * intra-section fixups).
    */
  def defineSymbolAt(symbol: Symbol, value: Long): Symbol = {
    symbol.define(this, value)
    symbols += symbol
    symbol
  }

  def addSymbol(symbol: Symbol): Unit = symbols += symbol

  /** Symbols defined in this section, in definition order. */
  def definedSymbols: collection.Seq[Symbol] = symbols

  def reloc(offset: Long, kind: RelocationKind, target: RelocationTarget, addend: Long = 0): Unit = {
    relocations += Relocation(offset, kind, target, addend)
  }

  def relocationsByOffset: collection.Seq[Relocation] = relocations.sortBy(_.offset)

  def hasRelocations = relocations.nonEmpty
}

/** A section whose content is stored in the object file. */
final class ContentSection(name: String, kind: SectionKind, alignment: Int)
  extends Section(name, kind, alignment) {

  private val content = new ByteBuffer

  def isBss = false

  /** Appends bytes and returns the offset at which they were placed. */
  def putBytes(bytes: Array[Byte], offset: Int, size: Int): Long = {
    val at = length
    content.putBytes(bytes, offset, size)
    setLength(content.length.toLong)
    at
  }

  def putBytes(bytes: Array[Byte]): Long = putBytes(bytes, 0, bytes.length)

  /** Appends `size` zero bytes and returns the offset of the first one. */
  def putZeroes(size: Int): Long = {
    val at = length
    content.putZeroes(size)
    setLength(content.length.toLong)
    at
  }

  /** Pads with zeroes up to the next multiple of `alignment`. */
  def align(alignment: Int): Unit = {
    val padded = alignUp(length, alignment)
    if (padded > length) {
      putZeroes((padded - length).toInt)
    }
  }

  /** Content bytes, without the trailing unused capacity. */
  def contentBytes: Array[Byte] = content.toByteArray

  def writeContentTo(out: DataOutput): Unit = out.putBytes(contentBytes)
}

/** A section that occupies no space in the object file and is zeroed at load
  * time. Only its size can be described.
  */
final class BssSection(name: String, alignment: Int)
  extends Section(name, SectionKind.Bss, alignment) {

  def isBss = true

  /** Grows the section by `size` bytes and returns the offset of the first
    * one. BSS has no stored content, so nothing is written.
    */
  def reserve(size: Int): Long = {
    assert(size >= 0, s"negative BSS reservation: $size")
    advance(size)
  }

  def writeContentTo(out: DataOutput): Unit = ()
}

/** In-memory description of one relocatable object file.
  *
  * This is the input of every writer. It knows nothing about a concrete file
  * format: names, flags and relocation codes are supplied by the caller or
  * derived by the writer from [[SectionKind]].
  *
  * It does know the architecture it describes, because that property is not a
  * choice of the writer: the bytes, the instruction encoding and the numbering
  * of the relocation kinds are all fixed once the code has been emitted. A
  * file holding [[com.huawei.excelsior.objfile.elf.Amd64Relocation]] cannot be
  * written for [[Arch.ARM64]] whatever the caller asks for, so the writer
  * checks the architecture instead of being told one and trusting it.
  */
class ObjectFile(val arch: Arch) {

  private val sections = mutable.ArrayBuffer.empty[Section]
  private val symbols = mutable.ArrayBuffer.empty[Symbol]

  /** Creates a section that stores content. `kind` must not be
    * [[SectionKind.Bss]]; use [[bssSection]] for that.
    */
  def section(name: String, kind: SectionKind, alignment: Int): ContentSection = {
    assert(kind != SectionKind.Bss, s"section '$name': use bssSection for SectionKind.Bss")
    val result = new ContentSection(name, kind, alignment)
    sections += result
    result
  }

  /** Creates a section that occupies no file space. */
  def bssSection(name: String, alignment: Int): BssSection = {
    val result = new BssSection(name, alignment)
    sections += result
    result
  }

  /** Registers a symbol that is not defined in any section, for example an
    * import or a symbol defined through one of the section's own
    * `defineSymbol` calls.
    */
  def addSymbol(symbol: Symbol): Symbol = {
    symbols += symbol
    symbol
  }

  def symbol(name: String,
             binding: Binding = Binding.Local,
             symbolType: SymbolType = SymbolType.NoType): Symbol = {
    addSymbol(new Symbol(name, binding, symbolType))
  }

  def allSections: collection.Seq[Section] = sections

  /** Every symbol known to the file: registered on the file, defined in a
    * section, or referenced by a relocation.
    */
  def allSymbols: collection.Seq[Symbol] = {
    val seen = mutable.LinkedHashSet.empty[Symbol]
    for (symbol <- symbols) {
      seen += symbol
    }
    for (section <- sections) {
      for (symbol <- section.definedSymbols) {
        seen += symbol
      }
      for (relocation <- section.relocationsByOffset) {
        relocation.target match {
          case BySymbol(symbol) => seen += symbol
          case BySection(_)     => ()
        }
      }
    }
    seen.toSeq
  }
}
