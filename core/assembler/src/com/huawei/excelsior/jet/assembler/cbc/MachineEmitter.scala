/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.common.Arch
import com.huawei.excelsior.jet.assembler.{AsmEmitter, Label, Segment, Symbol}

/** The machine-code subset of the arch-specific assemblers, as a common type.
  *
  * `amd64.Assembler` and `arm64.Assembler` share no supertype that exposes the
  * instruction methods, so neither the instruction parser nor the object
  * writer can name them directly. This seam exposes exactly what they use,
  * which keeps every arch difference in one place: adding an instruction means
  * adding one method here and one implementation per arch.
  *
  * The emitter is bound to a [[Segment]] through [[setUp]] for its lifetime,
  * and appending to that segment is how code is accumulated.
  */
private[cbc] trait MachineEmitter {
  def arch: Arch

  /** The concrete assembler, so that arch-specific methods stay in reach of
    * the implementation without a cast.
    */
  protected type Gen <: AsmEmitter

  protected def gen: Gen

  final def setUp(seg: Segment): Unit = gen.setUp(seg)
  final def tearDown(): Segment = gen.tearDown()
  final def freeze(): Unit = gen.freeze()
  final def newBoundLabel: Label = gen.newBoundLabel
  final def alignStart(alignment: Int): Unit = gen.alignStart(alignment)
  final def alignCode(alignment: Int): Unit = gen.alignCode(alignment)
  final def appendCode(code: Segment): Unit = gen.appendCode(code)
  final def emitData(e: Segment => Unit): Unit = gen.emitData(e)

  /** Load the address of `symbol` into argument register `index`, counted in
    * the platform's integer ABI order (0 is CBC `IR1`, the first argument).
    */
  def leaArg(symbol: Symbol, index: Int): Unit

  /** Point argument register `index` at `descriptor` + the 32-bit value stored
    * at `descriptor + offset`.
    *
    * This is how the stub reaches the package name, which the descriptor
    * stores as an offset rather than a pointer.
    */
  def leaArgPlusField(index: Int, descriptor: Symbol, offset: Int): Unit

  /** Call `symbol` through the platform's inter-module call sequence. */
  def call(symbol: Symbol): Unit

  /** Realign the stack around a call, as the platform ABI requires.
    *
    * A method is entered with the stack pointer 8 mod 16, while a call
    * instruction expects 0 mod 16; leaving it unaligned crashes any callee
    * that uses `movaps` or an aligned vector spill.
    */
  def alignStackAroundCall(): Unit

  /** Return from the method, leaving the value in `IR1`. */
  def ret(): Unit
}

object MachineEmitter {
  def apply(arch: Arch): MachineEmitter = arch match {
    case Arch.AMD64 => new Amd64MachineEmitter
    case Arch.ARM64 => new Arm64MachineEmitter
    case other => throw new IllegalArgumentException(s"unsupported arch for machine code: $other")
  }
}
