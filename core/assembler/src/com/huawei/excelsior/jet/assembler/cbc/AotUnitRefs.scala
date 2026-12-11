/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.common.CodeHelpers.shouldNotReachHere
import com.huawei.excelsior.jet.assembler.Symbol
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.{BytecodeReferenceSymbol, CbcFile, Method, MethodReference}
import com.huawei.excelsior.jet.assembler.fixups.FuhSlot

import scala.collection.mutable

/** The native side of a unit's reference tables, and the numbering behind it.
  *
  * A machine-code method names its callees by `slot_table` index, but the
  * indices are minted here rather than at parse time: which references exist is
  * only known once the whole file is built. This pass therefore runs between
  * `build()` and the writing of either artifact, assigns every [[FuhSlot]] its
  * index as a side effect, and reports the resulting lists to both writers.
  *
  * The numbering is per table, per unit, and is independent of the `.cbc`
  * reference pools: an index is minted on a reference's first use, walking
  * methods in definition order and fixups in position order. The `.cbc` keeps
  * its own numbering, so the two sides are bridged by the lists carried here,
  * never by position.
  *
  * `slot_table` and `tramp_table` share the index, so a single count describes
  * both and the call site and the stub can never disagree on which slot they
  * mean.
  */
object AotUnitRefs {

  /** A unit that has no machine-code methods, so nothing to number. It is the
    * refs of a `.cbc`-only unit, which is never written as an object, so its
    * names are never used.
    */
  val empty: AotUnitRefs =
    new AotUnitRefs("", new TableSymbol("slot_table"), new TableSymbol("tramp_table"), IndexedSeq.empty, 0)

  /** A reference and the table index it was given on first use. */
  final case class Entry(reference: MethodReference, index: Int)

  /** The reference lists of one machine-code method. */
  final case class MethodTable(defIndex: Int, method: Method, funcs: IndexedSeq[Entry])

  def collect(file: CbcFile): AotUnitRefs = {
    // The symbols the machine code reaches the tables through. Their identity
    // is all the assembler sees; the writer binds them to the object-file
    // symbols.
    val slotTable = new TableSymbol("slot_table")
    val trampTable = new TableSymbol("tramp_table")
    // The slot fixups hold a symbol; the `.cbc` side numbers method references,
    // so the reference is recovered from the wrapper the parser puts around it.
    val funcs = mutable.LinkedHashMap.empty[Symbol, Int]

    val methods = aotMethods(file).zipWithIndex.map { (method, defIndex) =>
      val slots = method.aotCode.get.segment.getFixups.collect { case slot: FuhSlot => slot }
      val entries = slots.map { slot =>
        val index = funcs.getOrElseUpdate(slot.target, funcs.size)
        slot.assign(slotTable, index)
        Entry(asMethodReference(slot.target), index)
      }
      MethodTable(defIndex, method, entries.distinct.toIndexedSeq)
    }

    new AotUnitRefs(file.fingerprint.getOrElse(""), slotTable, trampTable, methods, funcs.size)
  }

  private def asMethodReference(symbol: Symbol): MethodReference = symbol match {
    case BytecodeReferenceSymbol(reference: MethodReference) => reference
    case other => shouldNotReachHere(other)
  }

  /** Every machine-code method of the unit, in definition order.
    *
    * Types come before extensions because that is the order the `.cbc`
    * serialises them, so `def_table` stays cross-checkable against that file.
    */
  private def aotMethods(file: CbcFile): IndexedSeq[Method] = {
    val fromTypes = file.types.flatMap(_.methods)
    val fromExtensions = file.extensions.flatMap(_.methods)
    (fromTypes ++ fromExtensions).filter(_.aotCode.isDefined).toIndexedSeq
  }

  /** A name-only assembler symbol. The assembler has no symbol table of its
    * own, so a table is referred to by an object whose identity is the name.
    */
  private final class TableSymbol(name: String) extends Symbol {
    override def toString = name
  }
}

/** The tables of one unit, in `def_table` order.
  *
  * `funcCount` is also the size of `slot_table` and of `tramp_table`, which run
  * parallel to each other entry by entry.
  *
  * `fingerprint` is the name the unit declares for itself in the `.cbc`
  * header. The object repeats it in the descriptor, so it is taken from the
  * `.cbc` rather than passed in separately: the two files have to agree on it,
  * and this way they cannot disagree.
  */
final class AotUnitRefs private (val fingerprint: String,
                                val slotTable: Symbol,
                                val trampTable: Symbol,
                                val methods: IndexedSeq[AotUnitRefs.MethodTable],
                                val funcCount: Int) {

  private val byMethod = methods.map(m => m.method -> m).toMap

  def of(method: Method): Option[AotUnitRefs.MethodTable] = byMethod.get(method)
}
