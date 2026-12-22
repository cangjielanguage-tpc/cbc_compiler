/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler

/** Symbol encapsulating table access of the following form
  *
  * {{{
  *   [table + index * size + offset]
  * }}}
  *
  * @author liontiger
  */
abstract class TableSlot extends Symbol {
  def table: Symbol
  def index: Int
  def size: Int
  def offset: Int
}

object TableSlot {
  def unapply(slot: TableSlot) = Some((slot.table, slot.index, slot.size, slot.offset))
}
