/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.objfile

import com.huawei.excelsior.jet.assembler.{Segment, Symbol}

/** The reference tables of one unit's machine code, in `def_table` order.
  *
  * This is the extract of a unit that the object writer needs and nothing else:
  * symbols and indices, no bytecode types. The `.cbc` side numbers its own
  * reference pools, so the two are bridged by these lists, never by position.
  *
  * `funcCount` is also the size of `slot_table` and of `tramp_table`, which run
  * parallel to each other entry by entry.
  *
  * `fingerprint` is the name the unit declares for itself in the `.cbc`. The
  * object repeats it in the descriptor, so it is taken from the `.cbc` rather
  * than passed in separately: the two files have to agree on it, and this way
  * they cannot disagree.
  */
final class AotUnitRefs private (val fingerprint: String,
                                 val slotTable: Symbol,
                                 val trampTable: Symbol,
                                 val methods: IndexedSeq[AotUnitRefs.MethodRefs],
                                 val funcCount: Int) {

  private val byCode = methods.map(m => m.code -> m).toMap

  /** The reference lists of the method whose body is `code`. */
  def of(code: Segment): Option[AotUnitRefs.MethodRefs] = byCode.get(code)
}

object AotUnitRefs {

  /** A unit that has no machine-code methods, so nothing to number. It is the
    * refs of a `.cbc`-only unit, which is never written as an object, so its
    * names are never used.
    */
  val empty: AotUnitRefs =
    new AotUnitRefs("", new TableSymbol("slot_table"), new TableSymbol("tramp_table"), IndexedSeq.empty, 0)

  def apply(fingerprint: String,
            slotTable: Symbol,
            trampTable: Symbol,
            methods: IndexedSeq[MethodRefs],
            funcCount: Int): AotUnitRefs =
    new AotUnitRefs(fingerprint, slotTable, trampTable, methods, funcCount)

  /** A reference and the table index it was given on first use. */
  final case class Entry(reference: Symbol, index: Int)

  /** The reference lists of one machine-code method, and its body. */
  final case class MethodRefs(defIndex: Int, code: Segment, funcs: IndexedSeq[Entry])
}

/** A name-only assembler symbol. The assembler has no symbol table of its own,
  * so a table is referred to by an object whose identity is the name.
  */
private[assembler] final class TableSymbol(name: String) extends Symbol {
  override def toString = name
}
