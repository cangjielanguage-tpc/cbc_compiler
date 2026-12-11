/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.common.Arch
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.{BytecodeReferenceSymbol, MethodReference}
import com.huawei.excelsior.jet.assembler.cbc.Register.IR
import com.huawei.excelsior.jet.assembler.{AsmEmitter, Label, Segment, Symbol}

import scala.collection.mutable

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

  /** The architecture's physical integer register. */
  protected type Reg

  /** The integer registers of the C ABI the emitted code obeys. */
  protected def conv: CallConv[Reg]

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

  /** Call `symbol` through the platform's inter-module call sequence. */
  def call(symbol: Symbol): Unit

  /** Size of one trampoline stub, in bytes. */
  def trampolineStubSize: Int

  /** Emit one trampoline stub, so that a slot starts out pointing at it.
    *
    * The stub hands `index` to the unit's universal trampoline in a scratch
    * register and branches to it; `toTrampoline` is the distance from the start
    * of the stub to the trampoline, which directly follows the last stub. Both
    * instructions are emitted as fixed-size bytes rather than through a fixup,
    * because a slot's trampoline is a fixed stride away and a relaxation or a
    * relocation would break that stride.
    */
  def trampolineStub(index: Int, toTrampoline: Int): Unit

  /** Emit the trampoline every stub of a unit branches to.
    *
    * It reads `slot_table[index]` and jumps to the code address of the handle
    * it finds; the index arrives in the scratch register the stub used.
    */
  def universalTrampoline(slotTable: Symbol): Unit

  /** Enter the method's frame.
    *
    * A method is entered with the stack pointer 8 mod 16, while a call
    * instruction expects 0 mod 16; leaving it unaligned crashes any callee
    * that uses `movaps` or an aligned vector spill. Establishing the frame once
    * here keeps every call site free of per-call fixups.
    *
    * The frame is the same for every method: arguments stay in registers, so
    * nothing here depends on their count.
    */
  def prologue(): Unit

  /** Return from the method, leaving the value in `IR1`. */
  def ret(): Unit

  /** Load the 64-bit immediate `imm` into `dst`. */
  def movi64(dst: IR, imm: Long): Unit

  /** Copy `src` to `dst`. */
  final def mov64(dst: IR, src: IR): Unit = move(home(dst), home(src))

  /** Copy the reference in `src` to `dst`. */
  final def movRef(dst: IR, src: IR): Unit = move(home(dst), home(src))

  /** Return from the method with `value` as its result. */
  final def ret(value: IR): Unit = {
    moveIfNeeded(conv.intReturns.head, home(value))
    ret()
  }

  /** Call the method `target` names through its `slot_table` entry.
    *
    * `args` holds the CBC register of each argument, in order.
    */
  final def callDirect(target: MethodReference, args: Seq[IR]): Unit = {
    moveArgs(args)
    callSlot(BytecodeReferenceSymbol(target))
    takeResults()
  }

  /** Call the foreign function `linkageName` names.
    *
    * Foreign functions are the one thing machine code reaches by name: there is
    * no CBC reference for them and no table slot to route through, so the
    * linker resolves the symbol and the call goes straight to it.
    */
  final def callForeign(linkageName: String, args: Seq[IR]): Unit = {
    moveArgs(args)
    call(foreignSymbol(linkageName))
    takeResults()
  }

  /** Every foreign function the emitted code calls, in emission order.
    *
    * The object writer needs them to bind each reference to a named global
    * symbol; the assembler only sees their identity.
    */
  final def foreignSymbols: IndexedSeq[ForeignSymbol] = foreignRefs.toIndexedSeq

  /** Call through the `slot_table` entry of `target`. */
  protected def callSlot(target: Symbol): Unit

  /** Move the value of physical register `src` to `dst`. */
  protected def move(dst: Reg, src: Reg): Unit

  private val foreignRefs = mutable.ArrayBuffer.empty[ForeignSymbol]

  private def foreignSymbol(linkageName: String): ForeignSymbol = {
    val symbol = new ForeignSymbol(linkageName)
    foreignRefs += symbol
    symbol
  }

  /** The physical home of a CBC register.
    *
    * Every CBC integer register has exactly one -- its ABI argument register --
    * so where a value lives never depends on the context it is used in, and
    * crossing into the ABI is always an explicit move. Registers without a home
    * cannot be named by machine code: accepting them would mean inventing a
    * location.
    */
  protected final def home(reg: IR): Reg = {
    val index = reg match {
      case IR.IR1 => 0
      case IR.IR2 => 1
      case IR.IR3 => 2
      case IR.IR4 => 3
      case other => throw new IllegalArgumentException(s"$other has no home in machine code")
    }
    conv.intArgs(index)
  }

  private def moveIfNeeded(dst: Reg, src: Reg): Unit = {
    if (dst != src) {
      move(dst, src)
    }
  }

  /** Moves every argument into its ABI register at once.
    *
    * The moves are a parallel assignment, not a sequence: writing one argument
    * where another still has to be read from would destroy it. The order is
    * therefore derived from the assignment -- a move is emitted only once its
    * target is needed by nobody else -- and a cycle is broken through the
    * scratch register, which lets the value it displaces reach its own target
    * afterwards.
    */
  private def moveArgs(args: Seq[IR]): Unit = {
    assert(args.length <= conv.intArgs.length, s"too many arguments: ${args.length}")

    val pending = mutable.ArrayBuffer.empty[(Reg, Reg)]
    for ((arg, i) <- args.zipWithIndex) {
      val (dst, src) = (conv.intArgs(i), home(arg))
      if (dst != src) {
        pending += ((dst, src))
      }
    }

    while (pending.nonEmpty) {
      // A move is safe once no other move still has to read its destination.
      pending.indexWhere(p => !pending.exists(q => q._2 == p._1)) match {
        case -1 =>
          // Everything left is a cycle: park the first destination in the
          // scratch register and read it from there instead.
          val (dst, _) = pending.head
          move(conv.scratch, dst)
          for (i <- pending.indices) {
            val (d, s) = pending(i)
            if (s == dst) {
              pending(i) = (d, conv.scratch)
            }
          }
        case i =>
          val (dst, src) = pending.remove(i)
          move(dst, src)
      }
    }
  }

  /** Brings the result of a call back to the CBC register that owns it. */
  private def takeResults(): Unit = {
    for ((reg, ir) <- conv.intReturns.zip(Seq(IR.IR1, IR.IR2))) {
      moveIfNeeded(home(ir), reg)
    }
  }
}

object MachineEmitter {
  def apply(arch: Arch): MachineEmitter = arch match {
    case Arch.AMD64 => new Amd64MachineEmitter
    case Arch.ARM64 => new Arm64MachineEmitter
    case other => throw new IllegalArgumentException(s"unsupported arch for machine code: $other")
  }
}
