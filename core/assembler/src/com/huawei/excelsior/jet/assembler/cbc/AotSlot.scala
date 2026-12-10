/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.jet.assembler.Symbol
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.MethodReference
import com.huawei.excelsior.jet.assembler.fixups.FixedSizeFixup

/** A call through a `slot_table` entry.
  *
  * Machine code reaches another method by calling through the unit's slot
  * table, so the instruction needs the slot index of the callee. That index
  * does not exist while the body is being parsed: it is minted by
  * [[AotUnitRefs]] once the whole file is known, from the order in which
  * references first appear. Hence the two-phase protocol -- the fixup is
  * emitted with no slot and [[assign]] fills it in before resolution.
  *
  * The instruction sequence itself is arch-specific and lives in the arch
  * package; this class holds only what both arches need.
  */
abstract class AotSlot(_size: Int, val target: MethodReference) extends FixedSizeFixup(_size) {
  private var slotIndex = -1
  private var slotTable: Symbol = null

  /** Points this slot at `slot` of `table`. Called once, by [[AotUnitRefs]]. */
  def assign(table: Symbol, slot: Int): Unit = {
    assert(slotIndex < 0, "AOT slot assigned twice")
    slotIndex = slot
    slotTable = table
  }

  protected final def isAssigned: Boolean = slotIndex >= 0

  protected final def slot: Int = {
    assert(isAssigned, "AOT slot resolved before assignment")
    slotIndex
  }

  protected final def table: Symbol = {
    assert(isAssigned, "AOT slot resolved before assignment")
    slotTable
  }
}
