/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.objfile

import com.huawei.excelsior.jet.assembler.Symbol

/** A callee outside the unit, named by its linkage name.
  *
  * A foreign call has no CBC reference and no table slot -- the linker
  * resolves the name -- so the only thing to carry is the name itself. Every
  * call site gets its own instance: two calls to the same function are two
  * references that the object writer collapses into one symbol.
  */
final class ForeignSymbol(val linkageName: String) extends Symbol {
  override def toString = linkageName
}
