/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.objfile.asm

import com.huawei.excelsior.common.Arch
import com.huawei.excelsior.jet.assembler.fixups.{Relocation as AsmRelocation, RelocationKind}
import com.huawei.excelsior.jet.assembler.{Label, Segment, Symbol as AsmSymbol}
import com.huawei.excelsior.objfile.*
import com.huawei.excelsior.objfile.elf.{Amd64Relocation, Elf64Relocation}

import java.util.IdentityHashMap
import scala.collection.mutable

/** Translates an assembler [[Segment]] into sections of an [[ObjectFile]].
  *
  * The adapter is deliberately narrow. It copies bytes, turns the fixups the
  * assembler resolved into [[Relocation]]s, and resolves relocation targets
  * through the mappings the caller supplies. It does not name sections, does
  * not decide which section kind a segment belongs to, and does not create
  * symbols: a [[Segment]] carries none of that information, and inventing it
  * here would mean guessing at compiler policy.
  *
  * Sections are added in the order they must appear in the file, and
  * relocations are resolved by [[finish]] once every segment has been added.
  * The two orders differ in practice: a section describes data that lives in a
  * section defined later, which is why targets cannot be resolved up front.
  *
  * {{{
  *   val adapter = new SegmentAdapter(Arch.AMD64)
  *   adapter.addContent(file, ".text", SectionKind.Text, codeSegment)
  *   adapter.addContent(file, ".rodata", SectionKind.RData, tableSegment)
  *   adapter.addContent(file, ".data", SectionKind.Data, dataSegment)
  *   adapter.finish()
  * }}}
  *
  * ==Relocation targets==
  *
  * Fixups reach the adapter as one of two things, because the assembler folds
  * a target's position into the bytes on one path but not on the other (see
  * [[com.huawei.excelsior.jet.assembler.fixups.Relocation]] and
  * [[com.huawei.excelsior.jet.assembler.amd64.Fixups.Jump]]):
  *
  *   - a segment's own [[Segment.getSymbol]] - the target position is already
  *     part of the value baked into the bytes;
  *   - a [[Label]] - the target position is not part of that value and is
  *     added on top of it.
  *
  * A target that the caller bound through [[bind]] becomes a symbol
  * relocation, so the reference keeps its name and stays interposable.
  * Otherwise the target degrades to a section relocation against the section
  * that holds it: the arithmetic is exact, but a global function reached this
  * way cannot be interposed, because no symbol name is mentioned. Bare
  * references to segments the adapter has not seen cannot be resolved at all
  * and are rejected.
  *
  * ==Addends==
  *
  * A fixup resolves itself by writing its value into the segment bytes and
  * only then calling `send`, which reports the position, the kind and the
  * target but not the addend. The adapter reads the value back out of the
  * bytes and zeroes them again, because RELA carries the addend out of band.
  *
  * A symbol's own offset is part of what the linker adds, so it is subtracted
  * from the baked value: leaving it in would count the offset twice. For a
  * section relocation the offset is zero by definition, and the baked value is
  * the addend as is.
  */
final class SegmentAdapter(arch: Arch) {

  // Identity semantics: the assembler reports targets by reference, and some
  // of its subclasses define structural equality that must not leak in here.
  private val boundSymbols = new IdentityHashMap[AsmSymbol, Symbol]()
  private val sectionOfSegment = new IdentityHashMap[Segment, Section]()
  private val sectionOfSegmentSymbol = new IdentityHashMap[AsmSymbol, Section]()

  // Relocations wait here until finish(): a segment usually refers to data in
  // a section added after it, so targets cannot be resolved while adding.
  private val pending = mutable.ArrayBuffer.empty[(Section, Resolved)]
  private var finished = false

  /** Makes `symbol` the translation of `asmSymbol` for relocation targets.
    *
    * The caller stays responsible for defining `symbol` in a section and for
    * choosing its name, binding and type. The two must agree: `symbol`'s value
    * is taken as the position the assembler used.
    */
  def bind(asmSymbol: AsmSymbol, symbol: Symbol): Unit = {
    assert(!finished, "bind after finish")
    boundSymbols.put(asmSymbol, symbol)
  }

  /** Appends `segment`'s content to `file` as a new section and records its
    * relocations.
    *
    * `segment` is finished in the process, so it cannot be extended afterwards.
    * Relocation targets are resolved later, by [[finish]].
    */
  def addContent(file: ObjectFile,
                 name: String,
                 kind: SectionKind,
                 segment: Segment): ContentSection = {
    assert(!finished, "addContent after finish")
    assert(kind != SectionKind.Bss, s"section '$name': use addBss for SectionKind.Bss")
    val resolved = capture(segment)
    val section = file.section(name, kind, alignmentOf(segment))
    section.putBytes(segment.getBytesPointer, 0, segment.length)
    register(segment, section)
    defer(section, resolved)
    section
  }

  /** Reserves `segment`'s length as a section that occupies no file space.
    *
    * The segment's bytes are used for nothing but the size, so a segment that
    * was never emitted into is as good as one that was.
    */
  def addBss(file: ObjectFile, name: String, segment: Segment): BssSection = {
    assert(!finished, "addBss after finish")
    val resolved = capture(segment)
    val section = file.bssSection(name, alignmentOf(segment))
    section.reserve(segment.length)
    register(segment, section)
    defer(section, resolved)
    section
  }

  private def register(segment: Segment, section: Section): Unit = {
    sectionOfSegment.put(segment, section)
    if (segment.isBound) {
      sectionOfSegmentSymbol.put(segment.getSymbol, section)
    }
  }

  /** A fixup the assembler resolved inside the segment, read out before it is
    * turned into a [[Relocation]].
    */
  private case class Resolved(position: Int,
                              kind: Elf64Relocation,
                              baked: Long,
                              target: AsmSymbol)

  /** Finishes `segment` and converts its externally visible fixups. */
  private def capture(segment: Segment): IndexedSeq[Resolved] = {
    val sent = mutable.ArrayBuffer.empty[(Int, RelocationKind, AsmSymbol)]

    segment.finish(new AsmRelocation.Converter {
      def send(position: Int, kind: RelocationKind, target: AsmSymbol): Unit = {
        sent += ((position, kind, target))
      }
    })

    val result = for ((position, kind, target) <- sent) yield {
      val mapped = mapKind(kind)
      val baked = segment.getSigned(kind.width, position)
      // RELA keeps the addend out of band, so the field itself must read zero.
      segment.setSigned(kind.width, position, 0)
      Resolved(position, mapped, baked, target)
    }
    result.toIndexedSeq
  }

  private def defer(section: Section, resolved: IndexedSeq[Resolved]): Unit = {
    for (entry <- resolved) {
      pending += ((section, entry))
    }
  }

  /** Resolves every recorded relocation and hands it to `file`.
    *
    * Must be called once, after all segments have been added and all targets
    * bound; the adapter refuses further work afterwards.
    */
  def finish(): Unit = {
    assert(!finished, "finish called twice")
    finished = true
    for ((section, entry) <- pending) {
      val (target, addend) = resolveTarget(entry.target, entry.baked)
      section.reloc(entry.position.toLong, entry.kind, target, addend)
    }
    pending.clear()
  }

  /** Picks the relocation target and converts the baked value into an addend.
    *
    * `positionBias` is the target position the assembler did not fold into the
    * baked value; it is non-zero only for [[Label]] targets.
    */
  private def resolveTarget(target: AsmSymbol, baked: Long): (RelocationTarget, Long) = {
    val positionBias = target match {
      case label: Label => label.position.toLong
      case _            => 0L
    }

    val bound = boundSymbols.get(target)
    if (bound != null) {
      // The symbol contributes its own value on top of the section base.
      return (BySymbol(bound), baked + positionBias - bound.value)
    }

    val holder = target match {
      case label: Label => sectionOfSegment.get(label.segment)
      case _            => sectionOfSegmentSymbol.get(target)
    }
    if (holder == null) {
      throw new IllegalArgumentException(
        s"relocation target is neither bound to a symbol nor held by an added segment: $target; " +
          "add the target's segment first, or bind the target with bind()")
    }
    // A section contributes no value of its own, so the baked value stays in
    // the addend.
    (BySection(holder), baked + positionBias)
  }

  private def alignmentOf(segment: Segment): Int = {
    val declared = segment.getAlignment
    if (declared > 0) declared else 1
  }

  private def mapKind(kind: RelocationKind): Elf64Relocation = {
    arch match {
      case Arch.AMD64 => amd64Kind(kind)
      case other =>
        throw new IllegalArgumentException(
          s"the adapter does not translate fixups for $other yet; only AMD64 is implemented")
    }
  }

  private def amd64Kind(kind: RelocationKind): Amd64Relocation = {
    import RelocationKind.*

    kind match {
      case ADDR64      => Amd64Relocation.R_X86_64_64
      case ADDR32      => Amd64Relocation.R_X86_64_32
      case CODE_OFFS32 => Amd64Relocation.R_X86_64_PLT32
      case OFFS32      => Amd64Relocation.R_X86_64_PC32
      case other =>
        throw new IllegalArgumentException(s"unsupported relocation kind for amd64: $other")
    }
  }
}
