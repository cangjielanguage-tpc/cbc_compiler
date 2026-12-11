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
import com.huawei.excelsior.jet.assembler.objfile.ForeignSymbol
import com.huawei.excelsior.jet.assembler.{amd64, arm64, AsmEmitter, Label, Segment, Symbol}

import scala.collection.mutable

/** The machine-code subset of the arch-specific assemblers, as a common type.
  *
  * `amd64.Assembler` and `arm64.Assembler` share no supertype that exposes the
  * instruction methods, so the instruction parser cannot name them directly.
  * This seam exposes exactly what it uses, which keeps every arch difference in
  * one place: adding an instruction means adding one method here and one
  * implementation per arch.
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

  /** Registers an integer argument travels in, in order. */
  protected def intArgs: IndexedSeq[Reg]

  /** Registers an integer result returns in, in order. */
  protected def intReturns: IndexedSeq[Reg]

  /** A register the emitter may clobber, e.g. to break a move cycle. */
  protected def scratch: Reg

  final def setUp(seg: Segment): Unit = gen.setUp(seg)
  final def tearDown(): Segment = gen.tearDown()
  final def freeze(): Unit = gen.freeze()
  final def newBoundLabel: Label = gen.newBoundLabel
  final def newLabel: Label = gen.newLabel
  final def bind(label: Label): Unit = gen.bind(label)
  final def alignStart(alignment: Int): Unit = gen.alignStart(alignment)
  final def alignCode(alignment: Int): Unit = gen.alignCode(alignment)
  final def appendCode(code: Segment): Unit = gen.appendCode(code)
  final def emitData(e: Segment => Unit): Unit = gen.emitData(e)

  /** Call `symbol` through the platform's inter-module call sequence. */
  def call(symbol: Symbol): Unit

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
    moveIfNeeded(intReturns.head, home(value))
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
    intArgs(index)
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
    assert(args.length <= intArgs.length, s"too many arguments: ${args.length}")

    val pending = mutable.ArrayBuffer.empty[(Reg, Reg)]
    for ((arg, i) <- args.zipWithIndex) {
      val (dst, src) = (intArgs(i), home(arg))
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
          move(scratch, dst)
          for (i <- pending.indices) {
            val (d, s) = pending(i)
            if (s == dst) {
              pending(i) = (d, scratch)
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
    for ((reg, ir) <- intReturns.zip(Seq(IR.IR1, IR.IR2))) {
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

/** amd64 implementation of [[MachineEmitter]].
  *
  * The integer argument registers start at `RDI`, and `RAX` is where an
  * integer is returned, so the value CBC leaves in `IR1` needs no move at all.
  */
private final class Amd64MachineEmitter extends MachineEmitter {
  import amd64.GPR
  import amd64.GPR.{R11, RAX, RBP, RCX, RDI, RDX, RSI, RSP}

  override protected type Gen = amd64.Assembler
  override protected val gen = new amd64.Assembler

  override protected type Reg = GPR
  override protected def intArgs: IndexedSeq[GPR] = IndexedSeq(RDI, RSI, RDX, RCX)

  /** The second return register is unused so far, but the ABI defines it. */
  override protected def intReturns: IndexedSeq[GPR] = IndexedSeq(RAX, RDX)

  /** `R11` is caller-saved and holds nothing machine code cares about. */
  override protected def scratch: GPR = R11

  override def arch: Arch = Arch.AMD64

  override def call(symbol: Symbol): Unit = gen.call(symbol)

  /** `RBP` is callee-saved, so it is the one register the frame must preserve;
    * pushing it also moves the stack pointer from 8 mod 16 to 0 mod 16.
    */
  override def prologue(): Unit = {
    gen.push(RBP)
    gen.mov(RBP, RSP)
  }

  override def ret(): Unit = {
    gen.mov(RSP, RBP)
    gen.pop(RBP)
    gen.ret()
  }

  override def movi64(dst: IR, imm: Long): Unit = gen.mov(home(dst), imm)

  /** The slot load and the call are one instruction: the call reads
    * `slot_table[s].target` and calls it directly.
    */
  override protected def callSlot(target: Symbol): Unit = gen.fuhSlot(target)

  override protected def move(dst: GPR, src: GPR): Unit = gen.mov(dst, src)
}

/** arm64 implementation of [[MachineEmitter]].
  *
  * The integer argument registers start at `x0`, which is also where an
  * integer is returned, so the value CBC leaves in `IR1` needs no move.
  */
private final class Arm64MachineEmitter extends MachineEmitter {
  import arm64.Arg.M
  import arm64.IRegister.X
  import arm64.IRegister.X.{IP0, IP1, LR, SP, X0, X1, X2, X3, X29}
  import arm64.MemAddrMode.{POST_IDX, PRE_IDX}

  override protected type Gen = arm64.Assembler
  override protected val gen = new arm64.Assembler

  override protected type Reg = X
  override protected def intArgs: IndexedSeq[X] = IndexedSeq(X0, X1, X2, X3)

  override protected def intReturns: IndexedSeq[X] = IndexedSeq(X0, X1)

  /** `IP0` is the intra-procedure-call scratch register, which any callee may
    * clobber, so it is free to use when a move cycle has to be broken.
    */
  override protected def scratch: X = IP0

  override def arch: Arch = Arch.ARM64

  override def call(symbol: Symbol): Unit = gen.bl(symbol)

  /** The stub calls the registrar, and `bl` overwrites the link register, so
    * the return address has to be spilled. The pair of 64-bit registers keeps
    * the stack pointer 0 mod 16, which is what a call instruction expects.
    */
  override def prologue(): Unit = gen.stp(X29, LR, M(PRE_IDX, SP, -16))

  override def ret(): Unit = {
    gen.ldp(X29, LR, M(POST_IDX, SP, 16))
    gen.ret(LR)
  }

  /** `movz`/`movn`/`orr` cover the common immediates in one instruction; any
    * other 64-bit value is built from its 16-bit chunks, `movz` setting the
    * lowest one and `movk` inserting the rest without disturbing it.
    */
  override def movi64(dst: IR, imm: Long): Unit = {
    val reg = home(dst)
    if (!gen.tryMovImm(reg, imm)) {
      gen.movz(reg, (imm & 0xffff).toInt, 0)
      for (shift <- Seq(16, 32, 48)) {
        val chunk = ((imm >>> shift) & 0xffff).toInt
        if (chunk != 0) {
          gen.movk(reg, chunk, shift)
        }
      }
    }
  }

  /** The slot load leaves the callee in `ip1`, which `blr` then reaches;
    * aarch64 has no indirect call through memory.
    */
  override protected def callSlot(target: Symbol): Unit = {
    gen.fuhSlot(target)
    gen.blr(IP1)
  }

  override protected def move(dst: X, src: X): Unit = gen.mov(dst, src)
}
