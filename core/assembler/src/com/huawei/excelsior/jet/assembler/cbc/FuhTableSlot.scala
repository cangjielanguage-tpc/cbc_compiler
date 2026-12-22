/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.jet.assembler.{Symbol, TableSlot}

/** Function handle table slot target with deferred calculation of table symbol and slot index.
  *
  * {{{
  *   table[index].target
  * }}}
  *
  * The size and target offset map to following slot structure:
  *
  * {{{
  *   struct Slot {
  *       FunctionHandle* fuh;
  *       void* target;
  *   }
  * }}}
  *
  * @author liontiger
  */
private[cbc] final class FuhTableSlot(val target: Symbol) extends TableSlot {
  private var _table: Symbol = null
  private var _index: Int = -1

  def table = _table
  def index = _index

  /** Slot size */
  def size = 16

  /** Target offset inside of slot */
  def offset = 8

  def bind(table: Symbol, index: Int): Unit = {
    assert(table != null)
    assert(_table == null)
    _table = table
    _index = index
  }
}
