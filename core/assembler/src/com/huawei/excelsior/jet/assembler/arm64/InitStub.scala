/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.arm64

import com.huawei.excelsior.jet.assembler.arm64.IRegister.X.{X0, X1}
import com.huawei.excelsior.jet.assembler.Symbol

/** The `.init_array` entry of an AOT unit, emitted through [[Assembler]].
  *
  * The loader calls it with the arguments of an init function and ignores what
  * it returns, so the stub only hands the descriptor and the registry node to
  * the registrar and leaves: the arguments are already in place and nothing
  * has to be saved.
  */
object InitStub {

  /** `adr x0, descriptor`, `adr x1, link`, `b registrar`. */
  def emit(asm: Assembler, descriptor: Symbol, link: Symbol, registrar: Symbol): Unit = {
    asm.adr(X0, descriptor)
    asm.adr(X1, link)
    asm.b(registrar)
  }
}
