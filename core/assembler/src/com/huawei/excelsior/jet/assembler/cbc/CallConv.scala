/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

/** The C ABI the emitted machine code obeys.
  *
  * Machine code interops with C, so it follows the platform C ABI rather than
  * the interpreter's own calling sequence. Only the integer part is covered:
  * machine code has no floating-point values yet.
  */
private[cbc] enum ABI {
  case SysV
  case Aapcs64
}

/** The integer part of one C ABI.
  *
  * `R` is the architecture's physical register type, so the two architectures
  * do not have to share a register hierarchy they do not have.
  */
private[cbc] trait CallConv[R] {
  def abi: ABI

  /** Registers an integer argument travels in, in order. */
  def intArgs: IndexedSeq[R]

  /** Registers an integer result returns in, in order. */
  def intReturns: IndexedSeq[R]

  /** A register the emitter may clobber, e.g. to break a move cycle. */
  def scratch: R
}