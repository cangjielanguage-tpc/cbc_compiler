/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.jet.assembler.Symbol
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.{CbcFile, Method, MethodReference}

import scala.collection.mutable

/** The native side of a unit's reference tables, and the numbering behind it.
  *
  * A machine-code method names its callees by `func_table` slot, but the slots
  * are minted here rather than at parse time: which references exist is only
  * known once the whole file is built. This pass therefore runs between
  * `build()` and the writing of either artifact, assigns every [[AotSlot]] its
  * index as a side effect, and reports the resulting lists to both writers.
  *
  * The numbering is per table, per unit, and is independent of the `.cbc`
  * reference pools: an index is minted on a reference's first use, walking
  * methods in definition order and fixups in position order. The `.cbc` keeps
  * its own numbering, so the two sides are bridged by the lists carried here,
  * never by position.
  */
object AotCodeTable {

  /** A unit that has no machine-code methods, so nothing to number. It is the
    * table of a `.cbc`-only unit, which is never written as an object, so its
    * name is never used.
    */
  val empty: AotCodeTable = new AotCodeTable("", new TableSymbol("func_table"), IndexedSeq.empty, 0)

  /** A reference and the table index it was given on first use. */
  final case class Entry(reference: MethodReference, index: Int)

  /** The reference lists of one machine-code method. */
  final case class MethodTable(defIndex: Int, method: Method, funcs: IndexedSeq[Entry])

  def collect(file: CbcFile): AotCodeTable = {
    // The symbol the machine code reaches the table through. Its identity is
    // all the assembler sees; the writer binds it to the object-file symbol.
    val funcTable = new TableSymbol("func_table")
    val funcs = mutable.LinkedHashMap.empty[MethodReference, Int]

    val methods = aotMethods(file).zipWithIndex.map { (method, defIndex) =>
      val slots = method.aotCode.get.segment.getFixups.collect { case slot: AotSlot => slot }
      val entries = slots.map { slot =>
        val index = funcs.getOrElseUpdate(slot.target, funcs.size)
        slot.assign(funcTable, index)
        Entry(slot.target, index)
      }
      MethodTable(defIndex, method, entries.distinct.toIndexedSeq)
    }

    new AotCodeTable(file.fingerprint.getOrElse(""), funcTable, methods, funcs.size)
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
  * `funcCount` is also the size of `fuh_table`, which runs parallel to
  * `func_table` entry by entry.
  *
  * `fingerprint` is the name the unit declares for itself in the `.cbc`
  * header. The object repeats it in the descriptor, so it is taken from the
  * `.cbc` rather than passed in separately: the two files have to agree on it,
  * and this way they cannot disagree.
  */
final class AotCodeTable private (val fingerprint: String,
                                  val funcTable: Symbol,
                                  val methods: IndexedSeq[AotCodeTable.MethodTable],
                                  val funcCount: Int) {

  private val byMethod = methods.map(m => m.method -> m).toMap

  def of(method: Method): Option[AotCodeTable.MethodTable] = byMethod.get(method)
}
