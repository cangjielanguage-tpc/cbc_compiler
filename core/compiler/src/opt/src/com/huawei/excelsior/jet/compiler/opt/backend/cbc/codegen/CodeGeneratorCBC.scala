/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.compiler.opt.backend.cbc.codegen

import com.huawei.excelsior.common.CodeHelpers.{notImplemented, shouldNotReachHere}
import com.huawei.excelsior.jet.assembler.AsmType.*
import com.huawei.excelsior.jet.assembler.Width.{W32, W64}
import com.huawei.excelsior.jet.assembler.cbc.{CbcFileFormat, *}
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.{ConstIndexFieldReference, DirectCallAotData, FieldReferenceWithType, MultiFieldReference, NoneFieldReference, SingleFieldReference}
import com.huawei.excelsior.jet.assembler.cbc.Local.*
import com.huawei.excelsior.jet.assembler.cbc.Register.*
import com.huawei.excelsior.jet.assembler.cbc.Register.IR.{IR1, IR2}
import com.huawei.excelsior.jet.assembler.cbc.isa12.LivenessInfoCollector
import com.huawei.excelsior.jet.assembler.cbc.isa12.Assembler.{LoadAccessKind, Saturating, StoreAccessKind}
import com.huawei.excelsior.jet.assembler.cbc.isa12.forked.Assembler.FloatMathOperaions.*
import com.huawei.excelsior.jet.assembler.cbc.isa12.forked.Assembler as ForkedISA12Assembler
import com.huawei.excelsior.jet.assembler.{AsmEmitter, AsmType, Label, Location, Segment, Symbol, Width}
import com.huawei.excelsior.jet.compiler.NotImplementedFeature.CBC
import com.huawei.excelsior.jet.compiler.bytecode.{ArithOp, BytecodePosition}
import com.huawei.excelsior.jet.compiler.bytecode.ArithOp.*
import com.huawei.excelsior.jet.compiler.cbc.CbcSignatureAdapter.toCbc
import com.huawei.excelsior.jet.compiler.cbc.{CbcSymbolAdapter, CodeSigSymbol}
import com.huawei.excelsior.jet.compiler.ir.XInfo
import com.huawei.excelsior.jet.compiler.opt.backend.cbc.FrameComponentCBC.*
import com.huawei.excelsior.jet.compiler.opt.backend.cbc.codegen.LocalLivenessAnalyzerCBC.LocalType
import com.huawei.excelsior.jet.compiler.opt.backend.cbc.{BackEndCBC, FrameComponentCBC}
import com.huawei.excelsior.jet.compiler.opt.backend.codegen.{Code, CodeCBC, CodeGenerator}
import com.huawei.excelsior.jet.compiler.opt.frontend.cangjie.CHIRIntrinsics
import com.huawei.excelsior.jet.compiler.opt.frontend.cangjie.CHIRIntrinsics.CJIntrinsicType
import com.huawei.excelsior.jet.compiler.opt.ir.{Resources, Universe}
import com.huawei.excelsior.jet.compiler.options.BoolOption
import com.huawei.excelsior.jet.compiler.options.BoolOption.*
import com.huawei.excelsior.jet.compiler.symlevel.*
import com.huawei.excelsior.jet.compiler.symlevel.SignatureType.{OptionLikeEnum, TypeVariable, fromSymType}
import com.huawei.excelsior.jet.compiler.types.ReferenceTypes.ReferenceType
import xscala.io.ByteBuffer

import scala.PartialFunction.condOpt
import scala.annotation.{nowarn, tailrec}

@nowarn("msg=match may not be exhaustive")
trait CodeGeneratorCBC
  extends CodeGenerator
     with XSitesToolboxCBC
     with DebugGeneratorCBC
     with LocalLivenessAnalyzerCBC
     with CHIRIntrinsics { self: Universe with BackEndCBC =>

  override protected lazy val asm: AsmEmitter = new ForkedISA12Assembler with CbcSymbolAdapter
  lazy val cbc: ForkedISA12Assembler = asm.asInstanceOf[ForkedISA12Assembler]

  override protected lazy val emit = null // TODO-CBC: CodeEmitterCBC

  class CodeGeneratorImplCBC extends CodeGeneratorImpl with DebugGeneratorImplCBC with XSitesGeneratorCBC {

    private def asm = cbc

    private lazy val livenessCollector = LivenessInfoCollector()

    var mayHaveNativeCalls = false

    private object Reg  { def unapply(n: Node): Option[Register] = condOpt(n) { case RegNode(r) => r.asInstanceOf[Register] } }
    private object IReg { def unapply(n: Node): Option[IR]       = condOpt(n) { case Reg(r) if r.isIReg => r.asInstanceOf[IR] } }
    private object FReg { def unapply(n: Node): Option[FR]       = condOpt(n) { case Reg(r) if r.isFReg => r.asInstanceOf[FR] } }

    private object UntypedSlot {
      def unapply(n: Node): Option[(StackSlot.Untyped, LocX)] = NodeWithResource.unapply(n).flatMap {
        case fs: FrameSlotCBC if fs.untypedSlot != null => Some(fs.untypedSlot, fs.local)
        case _ => None
      }
    }

    override protected def widthOf(tpe: Type): Width = tpe match {
      case ConditionType => Width.W32
      case _ => super.widthOf(tpe)
    }

    def normalizeRes(node: Node): IREG | StackSlot.Untyped = node.resource match {
      case ireg: IREG => ireg
      case fs: FrameComponentCBC.FrameSlotCBC => fs.untypedSlot
      case _ if node.isInstanceOf[StackAlloc] =>
        node.asInstanceOf[StackAlloc].slot.asInstanceOf[FrameSlotCBC].untypedSlot
    }

    /** Save gc maps state gathered using [[GCMapsGenerator]] */
    def saveGCState(node: Node): Unit = if (needGCMap(node)) {
      val aliveResources = gcMaps(node).toSeq.map(normalizeRes)
      val idxPairs = mutPairsData(node).toSeq.map((base, derived) => (normalizeRes(base), normalizeRes(derived)))
      livenessCollector.saveResources(segment, aliveResources, idxPairs)
    }

    def saveStateForStackChecks(node: Node): Unit = if (needStackPtrsInfo(node)) {
      livenessCollector.saveStackPtrs(segment, stackPtrsData(node).toSeq.map(normalizeRes))
    }

    private def usesImplicitExceptionDispatch(node: Node): Boolean = node match {
      case _: CanThrowImplicit | WithImplicitCheck(_: CanThrowImplicit) => true
      case _ => false
    }

    private def registerImplicitException(node: Node): Unit = {
      assert(usesImplicitExceptionDispatch(node))
      addXSite(node)
      saveGCState(node)
    }

    private def genCmp(cmp: Cmp): Unit = {
      val cv = cmp.singleValueUse.asInstanceOf[CondVal]
      val op = branchOp(flagProducerProperties(cv.condition, cv.negated)._1, cmp.keyType)

      val width = widthOf(cmp.l)
      (cv, cmp.l, cmp.r) match {
        case (IReg(d), IReg(l), r: AnyNull) =>
          if (Isa12Mode) {
            asm.scc(op, d, l, IR.IRZ, width)
          } else {
            asm.scc(op, d, l, 0, width)
          }

        case (IReg(d), IReg(l), IntegralConst(r)) => asm.scc(op, d, l, r, width)
        case (IReg(d), IReg(l), IReg(r))          => asm.scc(op, d, l, r, width)
        case (IReg(d), FReg(l), FReg(r))          => asm.scc(op, d, l, r, width)
      }
    }

    private def genSub(sub: Sub): Unit = {
      (widthOf(sub), sub.isFP, sub, sub.l, sub.r) match {
        case (w, false, IReg(d), IReg(l), IReg(r))          => asm.sub(w, d, l, r)
        case (w, false, IReg(d), IReg(l), IntegralConst(r)) => asm.subi(w, d, l, r)
        case (w, true,  FReg(d), FReg(l), FReg(r))          => asm.fsub(w, d, l, r)
        case (w, fp, _, l, r) => shouldNotReachHere(s"unexpected Sub: $w, $fp, ${l.resource}, ${r.resource}")
      }
    }

    private def genPow(pow: Pow): Unit = {
      (widthOf(pow), pow.isFP, pow, pow.l, pow.r) match {
        case (w, false, IReg(d), IReg(l), IReg(r)) => asm.pow(w, d, l, r)
        case (w, false, IReg(d), IReg(l), IntegralConst(c)) => asm.powi(w, d, l, c)
      }
    }

    private def genDivisorCheck(x: DivisorCheck): Unit = {
      val IReg(r) = x.divisor
      asm.divisorCheck(r)
      registerImplicitException(x)
    }

    private def genIDivRemOp(div: IDivRemOp): Unit = {
      ((div, div.l, div.r): @unchecked) match {
        case (IReg(d), IReg(l), IReg(r)) =>
          val w = widthOf(div)
          (div.isDiv, div.isUnsigned) match {
            case (true,  false) => asm.div(w, d, l, r)
            case (false, false) => asm.rem(w, d, l, r)
            case (true,  true)  => asm.udiv(w, d, l, r)
            case (false, true)  => asm.urem(w, d, l, r)
          }
        case (IReg(d), IReg(l), IntegralConst(c)) =>
          val w = widthOf(div)
          (div.isDiv, div.isUnsigned) match {
            case (true,  false) => asm.divi(w, d, l, c)
            case (false, false) => asm.remi(w, d, l, c)
            case (true,  true)  => asm.udivi(w, d, l, c)
            case (false, true)  => asm.uremi(w, d, l, c)
          }
      }
      if (div.hasImplicitCheck) {
        registerImplicitException(div)
      }
    }

    private def genFDiv(div: FDiv): Unit = {
      val FReg(l) = div.l
      div.r match {
        case FReg(r) => asm.fdiv(widthOf(div), fReg(div), l, r)
      }
    }

    private def genLogical(op: LogicalBinaryOp): Unit = (widthOf(op), op, op.l, op.r) match {
      case (w, IReg(d), IReg(l), IReg(r)) => op match {
        case _: And => asm.and(w, d, l, r)
        case _: Or  => asm.or(w, d, l, r)
        case _: Xor => asm.xor(w, d, l, r)
      }

      case (w, IReg(d), IReg(l), IntegralConst(c)) => op match {
        case _: And => asm.andi(w, d, l, c)
        case _: Or  => asm.ori(w, d, l, c)
        case _: Xor => asm.xori(w, d, l, c)
      }
    }

    private def genArithCommutativeOp(op: ArithCommutativeOp): Unit = (widthOf(op), op.isFP, op, op.l, op.r) match {
      case (w, false, IReg(d), IReg(l), IReg(r)) => op match {
        case _: Add => asm.add(w, d, l, r)
        case _: Mul => asm.mul(w, d, l, r)
        case _: MulH => asm.mulh(w, d, l, r)
        case _: UMulH => asm.umulh(w, d, l, r)
      }

      case (w, false, IReg(d), IReg(l), IntegralConst(c)) => op match {
        case _: Add => asm.addi(w, d, l, c)
        case _: Mul => asm.muli(w, d, l, c)
        case _: MulH => asm.mulhi(w, d, l, c)
        case _: UMulH => asm.umulhi(w, d, l, c)
      }

      case (w, true, FReg(d), FReg(l), FReg(r)) => op match {
        case _: Add => asm.fadd(w, d, l, r)
        case _: Mul => asm.fmul(w, d, l, r)
      }
    }

    private def genShift(n: Shift): Unit = (n.op, n, n.value, n.num) match {
      case (LSL, IReg(d), IReg(l), IReg(r)) => asm.lsl(widthOf(n), d, l, r)
      case (LSL, IReg(d), IReg(l), Imm8(r)) => asm.lsli(widthOf(n), d, l, r)

      case (LSR, IReg(d), IReg(l), IReg(r)) => asm.lsr(widthOf(n), d, l, r)
      case (LSR, IReg(d), IReg(l), Imm8(r)) => asm.lsri(widthOf(n), d, l, r)

      case (ASR, IReg(d), IReg(l), IReg(r)) => asm.asr(widthOf(n), d, l, r)
      case (ASR, IReg(d), IReg(l), Imm8(r)) => asm.asri(widthOf(n), d, l, r)
    }

    private def genCheckedUnary(op: CheckedUnary): Unit = {
      val IReg(src) = op.value
      val IReg(dst) = op
      val width = op.asmType.width
      op.kind match {
        case CheckedUnary.Kind.Neg => if (op.signed) asm.cneg(dst, src, width) else asm.cuneg(dst, src, width)
      }
      registerImplicitException(op)
    }

    private def genCheckedOp(op: CheckedOp): Unit = {
      (op, op.l, op.r) match {
        case (IReg(d), IReg(l), IntegralConst(r)) =>
          (op.kind: @unchecked) match {
            case CheckedOp.Kind.ADD => if (op.signed) asm.caddi(d, l, r, op.width) else asm.cuaddi(d, l, r, op.width)
            case CheckedOp.Kind.SUB => if (op.signed) asm.csubi(d, l, r, op.width) else asm.cusubi(d, l, r, op.width)
            case CheckedOp.Kind.MUL => if (op.signed) asm.cmuli(d, l, r, op.width) else asm.cumuli(d, l, r, op.width)
            case CheckedOp.Kind.POW => assert(op.signed); asm.cpowi(d, l, r, op.width)
          }

        case (IReg(d), IReg(l), IReg(r)) =>
          op.kind match {
            // swap args of commutative ops to simplify instruction semantics to `mov d, l; d op= r`
            case CheckedOp.Kind.ADD if d == r && d != l => if (op.signed) asm.cadd(d, r, l, op.width) else asm.cuadd(d, r, l, op.width)
            case CheckedOp.Kind.MUL if d == r && d != l => if (op.signed) asm.cmul(d, r, l, op.width) else asm.cumul(d, r, l, op.width)
            case CheckedOp.Kind.ADD => if (op.signed) asm.cadd(d, l, r, op.width) else asm.cuadd(d, l, r, op.width)
            case CheckedOp.Kind.MUL => if (op.signed) asm.cmul(d, l, r, op.width) else asm.cumul(d, l, r, op.width)
            case CheckedOp.Kind.SUB => if (op.signed) asm.csub(d, l, r, op.width) else asm.cusub(d, l, r, op.width)
            case CheckedOp.Kind.DIV => assert(op.signed); asm.cdiv(d, l, r, op.width)
            case CheckedOp.Kind.POW => assert(op.signed); asm.cpow(d, l, r, op.width)
          }
      }
      registerImplicitException(op)
    }

    private def genCheckedShift(n: CheckedShift): Unit = {
      (n, n.value, n.count) match {
        case (IReg(d), IReg(l), IntegralConst(c)) => n.op match {
          case LSL => asm.clsli(d, l, c, n.asmType.width)
          case LSR => asm.clsri(d, l, c, n.asmType.width)
          case ASR => asm.casri(d, l, c, n.asmType.width)
        }

        case (IReg(d), IReg(l), IReg(r)) => n.op match {
          case LSL => asm.clsl(d, l, r, n.asmType.width)
          case LSR => asm.clsr(d, l, r, n.asmType.width)
          case ASR => asm.casr(d, l, r, n.asmType.width)
        }
      }
      registerImplicitException(n)
    }

    private def genSaturatingOp(op: SaturatingOp): Unit = {
      val opcode = (op.kind, op.signed) match {
        case (SaturatingOp.Kind.ADD, true)  => Saturating.Add
        case (SaturatingOp.Kind.ADD, false) => Saturating.UAdd
        case (SaturatingOp.Kind.SUB, true)  => Saturating.Sub
        case (SaturatingOp.Kind.SUB, false) => Saturating.USub
        case (SaturatingOp.Kind.MUL, true)  => Saturating.Mul
        case (SaturatingOp.Kind.MUL, false) => Saturating.UMul
        case (SaturatingOp.Kind.DIV, true)  => Saturating.Div
        case (SaturatingOp.Kind.DIV, false) => Saturating.UDiv
        case (SaturatingOp.Kind.MOD, true)  => Saturating.Mod
        case (SaturatingOp.Kind.MOD, false) => Saturating.UMod
        case (SaturatingOp.Kind.POW, true)  => Saturating.Pow
      }

      (op, op.l, op.r) match {
        case (IReg(d), IReg(l), IntegralConst(r)) =>
          op.kind match {
            case SaturatingOp.Kind.ADD => asm.satBinaryImm(opcode, op.width, d, l, r)
            case SaturatingOp.Kind.MUL => asm.satBinaryImm(opcode, op.width, d, l, r)
            case SaturatingOp.Kind.SUB => asm.satBinaryImm(opcode, op.width, d, l, r)
            case _ => shouldNotReachHere(s"no immediate encoding for saturating ${op.kind}")
          }

        case (IReg(d), IReg(l), IReg(r)) =>
          op.kind match {
            // swap args of commutative ops to simplify instruction semantics to `mov d, l; d op= r`
            case SaturatingOp.Kind.ADD if d == r && d != l => asm.satBinary(opcode, op.width, d, r, l)
            case SaturatingOp.Kind.MUL if d == r && d != l => asm.satBinary(opcode, op.width, d, r, l)
            case SaturatingOp.Kind.ADD => asm.satBinary(opcode, op.width, d, l, r)
            case SaturatingOp.Kind.MUL => asm.satBinary(opcode, op.width, d, l, r)
            case SaturatingOp.Kind.SUB => asm.satBinary(opcode, op.width, d, l, r)
            case SaturatingOp.Kind.DIV => asm.satBinary(opcode, op.width, d, l, r)
            case SaturatingOp.Kind.MOD => asm.satBinary(opcode, op.width, d, l, r)
            case SaturatingOp.Kind.POW => assert(op.signed); asm.satBinary(opcode, op.width, d, l, r)
          }
      }
    }

    private def genTypeSize(x: TypeSize): Unit = {
      val IReg(dst) = x
      asm.typeSize(dst, x.target.toCbc)
    }

    private def genTypeAlign(x: TypeAlign): Unit = {
      val IReg(dst) = x
      asm.typeAlign(dst, x.target.toCbc)
    }

    private def genTypeSizeGeneric(x: TypeSizeGeneric): Unit = {
      val IReg(dst) = x
      val IReg(ti) = x.typeInfo
      asm.typeSize(dst, ti)
    }

    private def genTypeAlignGeneric(x: TypeAlignGeneric): Unit = {
      val IReg(dst) = x
      val IReg(ti) = x.typeInfo
      asm.typeAlign(dst, ti)
    }

    private def genCast(cast: Cast): Unit = {
      cast match {
        case ReinterpretCast(_, _, arg) =>
          (cast, arg) match {
            case (Reg(to), Reg(from)) =>
              assert(cast.isFP != arg.isFP)
              asm.mov(to, from, reference = cast.tpe.isTraceableRefType.ensuring(!_))

            case _ => shouldNotReachHere(s"source or dest resource wasn't matched to any reg: (${cast.resource}, ${arg.resource})")
          }

        case ValueConvert(fromType, toType, arg) =>
          (cast, arg) match {
            case (Reg(to), Reg(from)) =>
              asm.convert(toType, fromType, to, from)

            case _ => shouldNotReachHere(s"source or dest resource wasn't matched to any reg: (${cast.resource}, ${cast.arg.resource})")
          }
      }
    }
    private def genCheckedValueConvert(convert: CheckedValueConvert): Unit = {
      (convert, convert.value) match {
        case (Reg(to), Reg(from)) =>
          asm.checkedConvert(convert.toAsm, convert.fromAsm, to, from)
        case _ => shouldNotReachHere(s"source or dest resource wasn't matched to any reg: (${convert.resource}, ${convert.arg.resource})")
      }
      registerImplicitException(convert)
    }

    private def genNew(n: New): Unit = genNewImpl(n, n.allocType)

    private def genNewImpl(n: Node, allocType: SignatureType): Unit = {
      assert(iReg(n) == IR1)

      val t = allocType match {
        case SignatureType.Box(t) => t
        case t => t
      }
      if (t.isCangjieLambda) {
        asm.newClosure(IR1, t.toCbc)
      } else {
        asm.newobj(t.toCbc)
      }

      addXSite(n)
      saveGCState(n)
    }

    private def genLoadAtFieldAddress(n: LoadAtFieldAddress): Unit = {
      val Reg(dst) = n
      val field = constrFieldRef(n.address.fields)
      n.address match {
        case _: StaticFieldAddress => asm.ld(dst, field)
        case a: DirectFieldAddress =>
          val IReg(base) = a.base
          asm.ld(dst, base, field)
        case a: DerivedFieldAddress =>
          val IReg(baseRef) = a.baseRef
          val IReg(base) = a.base
          asm.ld(dst, baseRef, base, field, gcBaseIsReference = true)
      }
    }

    private def genStoreAtFieldAddress(n: StoreAtFieldAddress): Unit = {
      val Reg(src) = n.inValue
      val field = constrFieldRef(n.address.fields)
      n.address match {
        case _: StaticFieldAddress => asm.st(src, field)
        case a: DirectFieldAddress =>
          val IReg(base) = a.base
          asm.st(src, base, field)
        case a: DerivedFieldAddress =>
          val IReg(baseRef) = a.baseRef
          val IReg(base) = a.base
          asm.st(src, baseRef, base, field, gcBaseIsReference = true)
      }
    }

    private def constrFieldRef(frs: Seq[Node]): CbcFileFormat.FieldReference = {
      def indexReference(idx: Long, refType: SignatureType, fieldType: SignatureType): CangjieIndexReference = {
        def adjustRefType(t: SignatureType): SignatureType = t match {
          case t: SignatureType.Box => SignatureType.Box(adjustRefType(t.base))
          case t: SignatureType.OptionLikeEnum =>
            require(!t.isNullableOption)
            SignatureType.Tuple(Seq(SignatureType.Boolean, t.someType))
          case t => t
        }
        CangjieIndexReference(idx, adjustRefType(refType), fieldType)
      }

      val adaptedRefs = frs.map {
        case fr: FieldReferenceNode        => fr.field
        case fr: FieldReferenceNodeGeneric => fr.field
        case fr: ConstIndexFieldReference  => indexReference(fr.idx, fr.refType, fr.fieldType)
        case fr: ConstIndexGeneric         => indexReference(fr.idx, fr.refType, fr.fieldType)
        case _                            => shouldNotReachHere("not const field")
      }.map(asm.adapter.field)

      adaptedRefs match {
        case Seq(field) => field
        case refs       => MultiFieldReference(refs.map(_.asInstanceOf[CbcFileFormat.FieldReferenceWithType]))
      }
    }

    private def genFieldSeqOperation(n: FieldSeqOperation): Unit = {
      val fieldRefs = n.refs

      def getBaseLocation(n: Node): IR | StackSlot.Typed = n match {
        case IReg(r) => r
        case n: HasFrameSlot => n.slot.asInstanceOf[TypedFrameSlotCBC].typedSlot
      }

      def maybeImmValue(value: Node): Option[Long] = value match {
        case _: AnyNull => Some(0L)
        case IntegralConst(c) => Some(c)
        case HConst(bits) => Some(bits.toLong)
        case FConst(c) => Some(java.lang.Float.floatToRawIntBits(c))
        case DConst(c) => Some(java.lang.Double.doubleToRawLongBits(c))
        case Reg(r) => None
      }

      @tailrec
      def genLeaChain(scratch: IR, base: IR, fields: Seq[CangjieReferenceNode]): Unit = {
        if (fields.isEmpty) return

        val (plain, rest) = fields.span(_.isPlain)
        if (plain.nonEmpty) {
          asm.lea(scratch, base, constrFieldRef(plain))
          genLeaChain(scratch, scratch, rest)
        } else {
          fields.head match {
            case fr: IndexFieldReference =>
              val IReg(idx) = fr.idx
              asm.index(scratch, base, idx, fr.refType.toCbc)
            case fr: IndexFieldReferenceGeneric =>
              val IReg(idx) = fr.idx
              val IReg(ti) = fr.refTypeInfo
              asm.index(scratch, base, idx, ti)
            case fr: ConstIndexGeneric if fr.refType.isCangjieArray =>
              val IReg(ti) = fr.refTypeInfo
              asm.index(scratch, base, fr.idx, ti)
            case fr: CangjieReferenceNodeGeneric =>
              val IReg(ti) = fr.refTypeInfo
              asm.leaGeneric(scratch, base, ti, constrFieldRef(Seq(fr)))
            case fr => shouldNotReachHere(s"Unexpected field reference: $fr")
          }
          genLeaChain(scratch, scratch, fields.tail)
        }
      }

      val baseLocation: Option[IR | StackSlot.Typed] = n match {
        case op: InstanceFieldSeqOperation => Some(getBaseLocation(op.base))
        case _ =>
          require(fieldRefs.size == 1 || !n.initialRef.fieldType.isTraceableReference)
          None
      }

      def noneFieldAddress: IR = baseLocation match {
        case Some(base: IR) => base
        case Some(_: StackSlot.Typed) => notImplemented("none field reference for typed slots")
        case None => shouldNotReachHere("none field reference without a base")
      }

      def genAddress(dst: IR, fields: Seq[CangjieReferenceNode]): Unit = {
        assert(fields.forall {
          case f: (FieldReferenceNode | FieldReferenceNodeGeneric) => !f.maybeField.isEmpty
          case _ => true
        }, "none field reference must be handled before lea generation")

        baseLocation match {
          case Some(base: IR) => genLeaChain(dst, base, fields)
          case Some(_: StackSlot.Typed) => notImplemented("lea for typed slots")
          case None =>
            val (plain, rest) = fields.span(_.isPlain)
            require(plain.nonEmpty, "A static chain must start with a fixed-layout static field")
            val IReg(baseRef) = n.baseRef
            asm.leaStatic(dst, baseRef, constrFieldRef(plain))
            genLeaChain(dst, dst, rest)
        }
      }

      def genAccessAddress(prefix: Seq[CangjieReferenceNode]): IR = prefix match {
        case Seq(f: (FieldReferenceNode | FieldReferenceNodeGeneric)) if f.maybeField.isEmpty => noneFieldAddress
        case _ =>
          genAddress(IR1, prefix)
          IR1
      }

      def accessReg(store: Boolean, value: Node) = {
        if (store) {
          maybeImmValue(value).foreach { x =>
            shouldNotReachHere(s"Field seq stores with imm are not supported: $x")
          }
        }
        val Reg(reg) = value
        reg
      }

      def genFixedSizeAccess(store: Boolean, value: Node): Unit = {
        require(!n.resType.isVariableSizeType)
        val reg = accessReg(store, value)
        val (prefix, suffix) = n.splitFields
        val field = if (suffix.nonEmpty) {
          constrFieldRef(suffix)
        } else {
          NoneFieldReference(n.resType.toCbc)
        }

        if (prefix.isEmpty) {
          baseLocation match {
            case Some(base: IR) =>
              if (store) {
                asm.st(reg, base, field)
              } else {
                asm.ld(reg, base, field)
              }
            case Some(slot: StackSlot.Typed) =>
              if (store) {
                asm.st(reg, slot, field)
              } else {
                asm.ld(reg, slot, field)
              }
            case None =>
              if (store) {
                asm.st(reg, field)
              } else {
                asm.ld(reg, field)
              }
          }
        } else {
          val address = genAccessAddress(prefix)
          val IReg(baseRef) = n.baseRef
          if (store) {
            asm.st(reg, baseRef, address, field)
          } else {
            asm.ld(reg, baseRef, address, field)
          }
        }
      }

      def genVariableSizeAccess(store: Boolean, value: Node, typeInfo: Node): Unit = {
        require(n.resType.isVariableSizeType)
        val reg = accessReg(store, value)
        val address = genAccessAddress(fieldRefs)
        val IReg(baseRef) = n.baseRef
        val IReg(ti) = typeInfo
        if (store) {
          asm.st(reg, baseRef, address, ti, NoneFieldReference())
        } else {
          asm.ld(reg, baseRef, address, ti, NoneFieldReference())
          addXSite(n)
          saveGCState(n)
        }
      }

      n match {
        case _: GetFieldSeqRef | _: GetStaticFieldSeqRef =>
          val IReg(dst) = n
          genAddress(dst, fieldRefs)
        case op: LoadFieldSeqVST =>
          genVariableSizeAccess(store = false, op, op.typeInfo)
        case op: StoreFieldSeqVST =>
          genVariableSizeAccess(store = true, op.inValue, op.typeInfo)
        case _: LoadFieldSeqFST | _: LoadStaticFieldSeq =>
          genFixedSizeAccess(store = false, n)
        case op: StoreFieldSeqFST =>
          genFixedSizeAccess(store = true, op.inValue)
        case op: StoreStaticFieldSeq =>
          genFixedSizeAccess(store = true, op.inValue)
      }
    }

    private def genBFX(bfx: BitFieldExtract): Unit = if (!Isa12Mode) {
      import BitFieldExtract.*

      val from = iReg(bfx.arg)
      val to = iReg(bfx)

      def regIf(condition: Boolean)(action: (IR, IR) => Unit)(res: IR, arg: IR): IR = {
        if (condition) {
          action(res, arg)
          res
        } else {
          arg
        }
      }

      def intBFX(action: IR => IR): Unit = {
        val arg = regIf(bfx.argType == LongType)((dst: IR, src: IR) => asm.convert(I32, I64, dst, src))(to, from) // L -> I || L -> UI
        val res = action(arg)
        if (bfx.tpe == LongType) { // I/L -> UL || I/L -> L
          if (bfx.signExtension) {
            asm.convert(I64, I32, to, res)
          } else {
            asm.convert(I64, U32, to, res)
          }
        }
      }

      bfx match {
        case BFX(0,  8, false, _) => intBFX { arg => asm.convert(U8, U32, to, arg);  to }
        case BFX(0,  8, true,  _) => intBFX { arg => asm.convert(I8, I32, to, arg);  to }
        case BFX(0, 16, false, _) => intBFX { arg => asm.convert(U16, U32, to, arg); to }
        case BFX(0, 16, true,  _) => intBFX { arg => asm.convert(I16, I32, to, arg); to }
        case BFX(0, 32, _,     _) => intBFX { arg => arg }

        case BFX(offset, size, sx, _) if bfx.argType == IntType => intBFX { arg =>
          val leftBits = W32.nbits - (offset + size)
          assert(leftBits >= 0)
          val shifted = regIf(leftBits > 0)(asm.lsli(W32, _, _, leftBits))(to, arg)
          if (!sx) {
            asm.lsri(W32, to, shifted, leftBits + offset)
          } else {
            asm.asri(W32, to, shifted, leftBits + offset)
          }
          to
        }

        case BFX(offset, size, sx, _) if bfx.argType == LongType =>
          val leftBits = W64.nbits - (offset + size)
          assert(leftBits >= 0)
          val shifted = regIf(leftBits > 0)(asm.lsli(W64, _, _, leftBits))(to, from)
          if (!sx) {
            asm.lsri(W64, to, shifted, leftBits + offset)
          } else {
            asm.asri(W64, to, shifted, leftBits + offset)
          }

          if (bfx.tpe == IntType) {
            asm.convert(I32, I64, to, to)
          }
      }

    } else {
      val BitFieldExtract.BFX(offset, size, signExtend, arg) = bfx
      val IReg(dst) = bfx
      val IReg(src) = arg
      val resW = widthOf(bfx.tpe)
      val argW = widthOf(arg.tpe)
      asm.bfx(dst, src, resW, argW, bfx.signExtension, bfx.offset, bfx.size)
    }

    private def genNeg(x: Neg): Unit = {
      val width = widthOf(x)
      (x, x.arg) match {
        case (IReg(ird), IReg(irs)) => assert(!x.isFP); asm.neg(ird, irs, width)
        case (FReg(frd), FReg(frs)) => assert(x.isFP); asm.fneg(frd, frs, width)
      }
    }

    private def genMathIntrinsic(x: MathIntrinsic): Unit = {
      import Java.Lang.MathIntrinsic.*
      val width = widthOf(x)
      (x.kind, x, x.argsSeq) match {
        case (F_ABS   | D_ABS   | H_ABS,     FReg(dst), Seq(FReg(src)))        => asm.fabs(dst, src, width)
        case (F_SQRT  | D_SQRT  | H_SQRT,    FReg(dst), Seq(FReg(src)))        => asm.fsqrt(dst, src, width)
        case (F_SIN   | D_SIN   | H_SIN,     FReg(dst), Seq(FReg(src)))        => asm.fmathunary(SIN, width, dst, src)
        case (F_COS   | D_COS   | H_COS,     FReg(dst), Seq(FReg(src)))        => asm.fmathunary(COS, width, dst, src)
        case (F_LOG   | D_LOG   | H_LOG,     FReg(dst), Seq(FReg(src)))        => asm.fmathunary(LOG, width, dst, src)
        case (F_CEIL  | D_CEIL  | H_CEIL,    FReg(dst), Seq(FReg(src)))        => asm.fmathunary(CEIL, width, dst, src)
        case (F_FLOOR | D_FLOOR | H_FLOOR,   FReg(dst), Seq(FReg(src)))        => asm.fmathunary(FLOOR, width, dst, src)
        case (F_LOG10 | D_LOG10 | H_LOG10,   FReg(dst), Seq(FReg(src)))        => asm.fmathunary(LOG10, width, dst, src)
        case (F_LOG2  | D_LOG2  | H_LOG2,    FReg(dst), Seq(FReg(src)))        => asm.fmathunary(LOG2, width, dst, src)
        case (F_EXP   | D_EXP   | H_EXP,     FReg(dst), Seq(FReg(src)))        => asm.fmathunary(EXP, width, dst, src)
        case (F_EXP2  | D_EXP2  | H_EXP2,    FReg(dst), Seq(FReg(src)))        => asm.fmathunary(EXP2, width, dst, src)
        case (F_TRUNC | D_TRUNC | H_TRUNC,   FReg(dst), Seq(FReg(src)))        => asm.fmathunary(TRUNC, width, dst, src)
        case (F_POW   | D_POW,               FReg(dst), Seq(FReg(l), FReg(r))) => asm.fpow(width, dst, l, r)
      }
    }

    private def genPowI(x: PowI): Unit = {
      val width = widthOf(x)
      (x, x.base, x.exp) match {
        case (FReg(dst), FReg(b), IReg(e)) => asm.fpowi(width, dst, b, e)
      }
    }

    private def genArrLen(arrLen: ArrayLength): Unit = {
      val (IReg(len), IReg(arr)) = (arrLen, arrLen.array)
      arrLen match {
        case _: CangjieArrayLength => asm.lenarr(len, arr)
      }
      if (arrLen.hasImplicitCheck) {
        registerImplicitException(arrLen)
      }
    }

    private def genArrayFill(arrayFill: ArrayFill): Unit = {
      val IReg(arr) = arrayFill.array
      asm.arrFill(arr, getConstBytes(arrayFill.totalBytes, arrayFill.elemType, arrayFill.inValues0))
    }

    private def genNewArr(newArr: NewArray): Unit =
      genNewArrImpl(newArr, newArr.allocType, newArr.lengths, newArr.uninitialized)

    private def genNewArrGeneric(newArr: NewArrayGeneric): Unit = {
      assert(iReg(newArr.length) == IR2)
      assert(iReg(newArr) == IR1)
      val IReg(ti) = newArr.allocTypeInfo
      asm.newarrGeneric(ti)
      addXSite(newArr)
      saveGCState(newArr)
    }

    private def genNewArrImpl(newArr: Node, allocType: SignatureType, lengths: Seq[Node], zeroValue: Boolean): Unit = {
      assert(lengths.size == 1)
      assert(iReg(lengths.head) == IR2)
      assert(iReg(newArr) == IR1)

      val ftcSigIdx = CodeSigSymbol(allocType)
      assert(allocType.isCangjieArray)
      if (zeroValue) {
        asm.newarrzv(ftcSigIdx)
      } else {
        asm.newarr(ftcSigIdx)
      }

      addXSite(newArr)
      saveGCState(newArr)
    }

    private def genNewArrFill(newArrFill: NewArrayFill): Unit = {
      newArrFill.length match {
        case IReg(len) =>
          newArrFill.value match {
            case NumericalConst(v) =>
              asm.newarrfillconst(iReg(newArrFill), len, v.longValue, CodeSigSymbol(newArrFill.allocType))
            case IReg(fillValue) =>
              asm.newarrfillnonconst(iReg(newArrFill), len, fillValue, CodeSigSymbol(newArrFill.allocType))
          }
      }
      addXSite(newArrFill)
      saveGCState(newArrFill)
    }

    private def genArrayIndexCheck(aic: ArrayIndexCheck): Unit = {
      (aic.array, aic.idx, aic.length) match {
        case (Null(), IReg(idx), IReg(len)) =>
          val arrayType = aic.arrayType
          assert(arrayType.isCangjieArray)
          asm.arrIC(idx, len)
      }
      registerImplicitException(aic)
    }

    // TODO: use or remove
    private def genPackageInitCheck(init: PackageInitCheck): Unit = ()

    private def genAJString(dst: IR, s: AJString): Unit = {
      val buf = new ByteBuffer()
      val alignment = if (s.bstr) {
        for (ch <- s.str) {
          buf.putW8(ch & 0xff)
        }
        buf.putW8(0)
        1
      } else {
        for (ch <- s.str.unicodeIterator) {
          buf.putW16(ch & 0xffff)
        }
        buf.putW16(0)
        2
      }
      asm.loadConstDataAddr(dst, buf.toByteArray, alignment)
    }

    private def genLoadStackAlloc(dst: IR, sa: HasFrameSlot): Unit = {
      sa.slot match {
        case slot: TypedFrameSlotCBC =>
          slot.tpe match {
            case sig: SignatureType.TypeVariable =>
              val refType = SignatureType.Tuple(Seq(ReferenceType.cangjieStdCoreObjectSig)).toCbc
              val fieldType = ReferenceType.cangjieStdCoreObjectSig.toCbc
              asm.ld(dst, slot.typedSlot, CbcFileFormat.ConstIndexFieldReference(refType, 0, fieldType))
            case sig =>
              if (sig.isRecord) {
                asm.ldstackrec(dst, slot.typedSlot)
              } else {
                notImplemented("Stack alloc")
              }
          }
        case slot: FrameSlotCBC =>
          asm.lea_us(dst, slot.untypedSlot)
      }
    }

    private def isLocalCopyBase(baseRef: Node): Boolean =
      valueOf(baseRef).producer.isInstanceOf[DerivedPtr.Local]

    private def copyBaseReg(baseRef: Node): IR = if (isLocalCopyBase(baseRef)) {
      IR.IRZ
    } else {
      val IReg(reg) = baseRef
      reg
    }

    private def typedSlot(node: Node, structureType: SignatureType): Option[StackSlot.Typed] = valueOf(node).producer match {
      case sa: HasFrameSlot => sa.slot match {
        case slot: TypedFrameSlotCBC if slot.tpe == structureType => Some(slot.typedSlot)
        case _ => None
      }
      case _ => None
    }

    private def copyTypedSlots(c: CopyStructureOperation): (Option[StackSlot.Typed], Option[StackSlot.Typed]) =
      (typedSlot(c.dst, c.structureType), typedSlot(c.src, c.structureType))

    private def genCopyStructure(c: CopyStructure): Unit = {
      val sig = asm.adapter.sigType(CodeSigSymbol(c.structureType))
      val dstLocal = isLocalCopyBase(c.dstBaseRef)
      val srcLocal = isLocalCopyBase(c.srcBaseRef)

      copyTypedSlots(c) match {
        case (Some(dst), Some(src)) => asm.copyTypeSlot(dst, src)
        case (Some(dst), None) =>
          val srcBase = copyBaseReg(c.srcBaseRef)
          val IReg(src) = c.src
          asm.copyToTypeSlot(dst, srcBase, src)
        case (None, Some(src)) =>
          val dstBase = copyBaseReg(c.dstBaseRef)
          val IReg(dst) = c.dst
          asm.copyFromTypeSlot(dstBase, dst, src)
          if (dstLocal) {
            mark(dst, LocalType.CLEARED)
          }
        case (None, None) =>
          val IReg(dst) = c.dst
          val IReg(src) = c.src
          (dstLocal, srcLocal) match {
            case (true, true) => asm.copyLocal(dst, src, sig)
            case (false, true) =>
              val IReg(dstBase) = c.dstBaseRef
              asm.copyFromLocal(dstBase, dst, src, sig)
            case (true, false) =>
              val IReg(srcBase) = c.srcBaseRef
              asm.copyToLocal(dst, srcBase, src, sig)
            case (false, false) =>
              val IReg(dstBase) = c.dstBaseRef
              val IReg(srcBase) = c.srcBaseRef
              asm.copy(dstBase, dst, srcBase, src, sig)
          }

          if (dstLocal) {
            mark(dst, LocalType.CLEARED)
          }
      }
    }

    private def genInitObj(obj: InitObj): Unit = obj.slot match {
        case slot: TypedFrameSlotCBC =>
          assert(!slot.tpe.isRecord)
          asm.initobj(slot.typedSlot)
    }

    private def genEndLocalUnmovable(endLocalUnmovable: EndLocalUnmovable): Unit = {
      val IReg(obj) = endLocalUnmovable.obj
      assert(check(obj, LocalType.UNMOVABLE_REFERENCE))
      asm.endLocalUnmovable(obj)
      mark(obj, LocalType.REFERENCE)
    }

    private def genInstanceOf(iof: Node): Unit = {
      val AnyInstanceOf(tpe, obj) = iof
      val IReg(dstReg) = iof
      val IReg(objReg) = obj

      val realTpe = tpe match {
        case SignatureType.Box(t) => t
        case t => t
      }
      asm.isInstanceOf(dstReg, objReg, realTpe.toCbc)
    }

    private def genCheckCast(checkCast: CheckCast): Unit = shouldNotReachHere("Unsupported")

    /** Obtains stack slot accessed by [[LoadStoreMemoryAccess]] operation and its type kind. */
    private def getSlotForStackAllocLoadStore(access: LoadStoreMemoryAccess): (StackSlot.Untyped, CbcTypeKind) = {
      val (slot, slotSigType) = access.addr match {
        case sa @ StackAlloc.Local(t) => (sa.slot, t)
        case sa @ StackAlloc.OffHeapMemory(t) => (sa.slot, t)
        case sa @ StackAlloc.DebugVar(t, _) => (sa.slot, t)
      }
      assert(!slot.isInstanceOf[TypedFrameSlotCBC])

      val asmType = access.accessType
      // We need to refine type kind to `REF` for cases when stack alloc slot holds traceable reference, e.g. `DebugVar`
      val slotTypeKind = if slotSigType.symType.isTraceableReference then CbcTypeKind.REF else CbcTypeKind(asmType)

      if (!env.enabled(StackAllocSlotsAccessTypeMayDifferFromSlotType)) {
        val slotType = slotSigType.toAsm
        // Otherwise we should enable optimization combining LoadMemory & BFX.
        assert(asmType == slotType ||
          (asmType != PTR && slotType != PTR && asmType.width == slotType.width))
      }

      (slot.asInstanceOf[FrameSlotCBC].untypedSlot, slotTypeKind)
    }

    private def genLoadMemory(load: LoadMemory): Unit = {
      val Reg(dst) = load

      load.addr match {
        case IReg(src) =>
          val refType = SignatureType.Tuple(Seq(load.signature)).toCbc
          val fieldType = load.signature.toCbc
          asm.ld(dst, src, CbcFileFormat.ConstIndexFieldReference(refType, 0, fieldType))
        case sa @ StackAlloc.Local(t) =>
          sa.slot match {
            case slot: TypedFrameSlotCBC =>
              val refType = SignatureType.Tuple(Seq(ReferenceType.cangjieStdCoreObjectSig)).toCbc
              val fieldType = ReferenceType.cangjieStdCoreObjectSig.toCbc
              asm.ld(dst, slot.typedSlot, CbcFileFormat.ConstIndexFieldReference(refType, 0, fieldType))
            case slot: FrameSlotCBC =>
              assert(t.isTraceableReference || t.isPrimitive)
              asm.loadUntyped(dst, LoadAccessKind.from(cbcTypeKind(load.tpe)), slot.untypedSlot)
          }
      }
    }

    private def genCopyStructureGeneric(c: CopyStructureGeneric): Unit = {
      val IReg(ti) = c.typeInfo
      val dstLocal = isLocalCopyBase(c.dstBaseRef)
      val srcLocal = isLocalCopyBase(c.srcBaseRef)

      copyTypedSlots(c) match {
        case (Some(dst), Some(src)) => asm.copyTypeSlot(dst, src, ti)
        case (Some(dst), None) =>
          val srcBase = copyBaseReg(c.srcBaseRef)
          val IReg(src) = c.src
          asm.copyToTypeSlot(dst, srcBase, src, ti)
        case (None, Some(src)) =>
          val dstBase = copyBaseReg(c.dstBaseRef)
          val IReg(dst) = c.dst
          asm.copyFromTypeSlot(dstBase, dst, src, ti)
          if (dstLocal) {
            mark(dst, LocalType.CLEARED)
          }
        case (None, None) =>
          val IReg(dst) = c.dst
          val IReg(src) = c.src
          (dstLocal, srcLocal) match {
            case (true, true) => asm.copyLocal(dst, src, ti)
            case (false, true) =>
              val IReg(dstBase) = c.dstBaseRef
              asm.copyFromLocal(dstBase, dst, src, ti)
            case (true, false) =>
              val IReg(srcBase) = c.srcBaseRef
              asm.copyToLocal(dst, srcBase, src, ti)
            case (false, false) =>
              val IReg(dstBase) = c.dstBaseRef
              val IReg(srcBase) = c.srcBaseRef
              asm.copy(dstBase, dst, srcBase, src, ti)
          }

          if (dstLocal) {
            mark(dst, LocalType.CLEARED)
          }
      }
    }

    override protected def genLoadTailParam(ltp: LoadTailParam): Unit = (ltp, ltp.tpe) match {
      case (LoadTailParam(IReg(tailReg), offset), tpe) =>
        val Reg(dst) = ltp
        val ldk = LoadAccessKind.from(cbcTypeKind(tpe))
        asm.loadTailParam(dst, tailReg, ldk, offset / Width.W64.nbytes) // TODO: store number in LoadTailParam node
    }

    private def genStoreMemory(store: StoreMemory): Unit = {
      (store.addr, store.inValue0) match {
        case (IReg(dst), Reg(src)) =>
          val (fieldType, refType) = (store.signature, src) match {
            case (_: SignatureType.Box, _) =>
              assert(!src.isIReg || check(src.asIReg, localTypeOf(store.inValue0)))
              val fieldSigType = ReferenceType.cangjieStdCoreObjectSig
              (fieldSigType.toCbc, SignatureType.Tuple(Seq(fieldSigType)).toCbc)
            case (_, src: (IR | FR)) =>
              val fieldSigType = store.signature
              (fieldSigType.toCbc, SignatureType.Tuple(Seq(fieldSigType)).toCbc)
          }
          asm.st(src, dst, CbcFileFormat.ConstIndexFieldReference(refType, 0, fieldType))
        case (sa: StackAlloc, Reg(src)) =>
          assert(!src.isIReg || check(src.asIReg, localTypeOf(store.inValue0)))
          val (dst, typeKind) = getSlotForStackAllocLoadStore(store)
          asm.storeUntyped(src, typeKind, dst)
          mark(sa.slot.asInstanceOf[FrameSlotCBC].local, if (store.signature.isTraceableReference) LocalType.REFERENCE else LocalType.CLEARED)
      }
    }

    private def genInitStringRecord(x: InitStringRecord): Unit = {
      val stringSymbol = new ConstStringSymbol(x.str.value)
      val sa = valueOf(x.obj).producer.asInstanceOf[StackAlloc]

      asm.initConstString(sa.slot.asInstanceOf[TypedFrameSlotCBC].typedSlot, stringSymbol)
    }

    // TODO: fix hierarchy
    override protected def genDeprive(dst: IREG, src: IREG): Unit = notImplemented(CBC)

    // TODO: fix hierarchy
    override protected def mergeRichPointer(dst: IREG, imt: IREG, ptr: IREG): Unit = notImplemented(CBC)

    override protected def genThrow(throwNode: Throw): Unit = throwNode.inValue match {
      case IReg(ex) =>
        ensureFullFrame()
        asm.throwEx(ex)

      case _ => shouldNotReachHere()
    }

    private def genCatch(catchNode: CatchCBC): Unit =
      val IReg(dst) = catchNode
      asm.catchEx(dst)

    override protected def genNullCheckImpl(nullCheck: AbstractNullCheck): Unit = {
      val IReg(obj) = nullCheck.obj
      asm.nullcheck(obj)
      registerImplicitException(nullCheck)
    }

    override protected def beforeCallActions(call: Call): Unit = {
      for (mut <- call.attachedByReason(Group.AttachReason.MUT_FUNC_ARG)) {
        val mutRecordReg = call.abi.paramLocations(call.methodType.getMutRecordArgIdx).asInstanceOf[IR]
        val mutObjectReg = call.abi.paramLocations(call.methodType.getMutObjectArgIdx).asInstanceOf[IR]
        mark(mutObjectReg, LocalType.REFERENCE)
        mark(mutRecordReg, LocalType.CLEARED)
      }
    }

    // TODO: fix hierarchy
    override protected def initTailRegister(call: Call): Unit = ()

    override protected def genCallImpl(call: Call): Unit = {
      if (call.methodType.isCJForeign || call.methodType.isCFunc) {
        mayHaveNativeCalls = true
      }

      def callArgLocations: Seq[ForkedISA12Assembler.CallParameter] = {
        import ForkedISA12Assembler.*
        assert(env.enabled(ImplicitCallRegAllocInCBC))
        call.invokeArgs.map {
          case _: Void => ParamIReg(IR.IRZ) // any resource ok for Void
          case IReg(r) => ParamIReg(r)
          case FReg(r) => ParamFReg(r)
          case UntypedSlot(s, _) => ParamUntyped(s)
        }
      }

      if (call.methodType.isCJForeign) {
        mayHaveNativeCalls = true
      }

      val targetRef = call.targetRef

      addLivenessHints(call)

      call.target match {
        case InvokeInterfaceTarget(LightInterfCastCBC(rcvType)) =>
          assert(Isa12Mode)
          asm.callInterf(CodeSigSymbol(rcvType), targetRef.getPermanent, callArgLocations)
        case _ =>
          assert(!targetRef.isInterfCall)
      }

      val realICallGenerated = Isa12Mode && targetRef.isInterfCall

      def genericCall(mr: InstantiatedMethodReference): Unit = {
        assert(mr.method.hasUniversalGenericContext)
        val m = mr.getPermanent
        if (mr.methodType.hasReceiverParameter) {
          asm.callDirect(m, callArgLocations)
        } else {
          shouldNotReachHere(s"Incorrect method type: ${mr.methodType}")
        }
      }

      def indirectCall(): Unit = {
        val IReg(targetReg) = call.target
        val mr = asm.adapter.method(targetRef)
        asm.callIndirect(targetReg, mr, callArgLocations)
      }

      def directCall(): Unit = {
        val permanent = targetRef.getPermanent
        asm.callDirect(permanent, callArgLocations)
      }

      def virtualStaticCall(): Unit = {
        val permanent = targetRef.getPermanent
        if (targetRef.refType.sigType.containsTypeVariables) {
          val outerTI = call.invokeArgs(targetRef.methodType.getOuterTypeInfoArgIdx)
          val loc: (IR | StackSlot.Untyped) = outerTI match {
            case IReg(reg) => reg
            case UntypedSlot(slot, _) => slot
          }
          asm.callInterfGeneric(loc, asm.adapter.method(permanent), callArgLocations)
        } else {
          asm.callInterf(permanent, callArgLocations)
        }
      }

      def directCCall(method: Method): Unit = {
        val permanent = new MethodReference(method, targetRef.accessKind).getPermanent
        asm.callDirect(permanent, callArgLocations)
      }

      def virtualCall(): Unit = {
        assert(check(call.abi.paramLocations(0).asIReg, LocalType.REFERENCE))
        val permanent = targetRef.getPermanent

        if (targetRef.refType.sigType.isCangjieClosure) {
          if (targetRef.method.getName == "$GenericVirtualFunc") {
            asm.callClosureGeneric(targetRef.refType.sigType.toCbc, callArgLocations)
          } else {
            asm.callClosure(targetRef.refType.sigType.toCbc, callArgLocations)
          }
        } else {
          val outerTI = call.invokeArgs(targetRef.methodType.getOuterTypeInfoArgIdx)
          val loc = outerTI match {
            case IReg(reg) => reg
            case UntypedSlot(slot, _) => slot
          }
          asm.callInterfGeneric(loc, asm.adapter.method(permanent), callArgLocations)
        }
      }

      def intrinsicCall(tp: CJIntrinsicType): Unit = {
        val intrinsicRef = asm.adapter.asInstanceOf[CbcSymbolAdapter].adaptIntrinsic(targetRef, tp.name)
        asm.callDirect(intrinsicRef, callArgLocations)
      }

      if (!realICallGenerated) {
        call match {
          case UniversalGeneric.InvokeMethodWithGenericContext(mr) => genericCall(mr)
          case VirtualStaticCall() => virtualStaticCall()
          case AnyDirectCall(_) => directCall()
          case DirectCall(method) if call.methodType.isCFunc && method.isCangjieCFFIWrapper => indirectCall()
          case DirectCall(method) if !targetRef.hasMethod => directCCall(method)
          case AnyVirtualCall() => virtualCall()
          case CJIntrinsic(intrinsicType) => intrinsicCall(intrinsicType)
          case _ if call.methodType.isCFunc => indirectCall()
        }
      }
    }

    override protected def afterCallActions(call: Call): Unit = {
      if (!call.tpe.isFloatingPointType && call.tpe != VoidType && call.abi.resultLocation.isIReg) {
        mark(call.abi.resultLocation.asIReg, localTypeOf(call))
      }
      saveGCState(call)
      saveStateForStackChecks(call)
    }

    // TODO: remove this ugly workaround
    //       this mov should be done right before call without extra transfer node!
    private def genSaveCallRefTypeInfo(node: SaveCallRefTypeInfo): Unit = node.transferArg match {
      case IReg(src) => asm.movAcc(src)
      case sa @ StackAlloc.Local(_) =>
        asm.loadUntypedAcc(LoadAccessKind.SPECIAL, sa.slot.asInstanceOf[FrameSlotCBC].untypedSlot)
      case _ => shouldNotReachHere(s"Unexpected call reference TypeInfo source: ${node.transferArg}")
    }

    override protected def genTransferImpl(node: Transfer): Unit = {
      val arg = node.transferArg

      (node, arg) match {
        case (dst, src) if dst.resource == src.resource => // nop

        case (IReg(dst), IReg(src)) if arg.tpe.isHolderType => arg.tpe.asInstanceOf[HolderType].instantiatedSig match {
          case _: TypeVariable => asm.mov(dst, src, reference = true)
        }

        case (Reg(dst), Reg(src)) =>
          asm.mov(dst, src, reference = node.tpe.isTraceableRefType)

        case (IReg(dst), IConst(c)) =>
          asm.movi32(dst, c)

        case (IReg(dst), LConst(c)) =>
          asm.movi64(dst, c)

        case (IReg(dst), AddrConst(_, m: Method, 0)) if m.isCangjieForeign || m.isCangjieCFFIWrapper =>
          val mr = asm.adapter.method(new MethodReference(m, MethodReferenceAccessKind.STATIC).getPermanent)
          asm.lea_cfunc(dst, mr)

        case (FReg(dst), HConst(bits)) =>
          asm.fmovi16Bits(dst, bits)

        case (FReg(dst), FConst(c)) =>
          asm.fmovi(dst, c, W32)

        case (FReg(dst), DConst(c)) =>
          asm.fmovi(dst, c, W64)

        case (IReg(dst), _: AnyNull) =>
          asm.mov(dst, IR.IRZ, reference = true)

        case (IReg(dst), as: AJString) =>
          genAJString(dst, as)

        case (IReg(dst), sa @ StackAlloc.Local(t)) =>
          sa.slot match {
            case slot: TypedFrameSlotCBC =>
              slot.tpe match {
                case sig: SignatureType.TypeVariable =>
                  val refType = SignatureType.Tuple(Seq(ReferenceType.cangjieStdCoreObjectSig)).toCbc
                  val fieldType = ReferenceType.cangjieStdCoreObjectSig.toCbc
                  asm.ld(dst, slot.typedSlot, CbcFileFormat.ConstIndexFieldReference(refType, 0, fieldType))
                case sig =>
                  assert(sig.isRecord)
                  asm.ldstackrec(dst, slot.typedSlot)
              }
            case slot: FrameSlotCBC =>
              assert(t.isTraceableReference || t.isPrimitive)
              asm.loadUntyped(dst, LoadAccessKind.SPECIAL, slot.untypedSlot)
          }

        case (IReg(dst), sa: HasFrameSlot) =>
          genLoadStackAlloc(dst, sa)

        case (IReg(dst), x: DerivedPtr.Local) =>
          asm.movbp(dst, local = true)

        case (IReg(dst), x: DerivedPtr.Global) =>
          asm.movbp(dst, local = false)

        case (Reg(dst), UntypedSlot(src, _)) => arg.tpe match {
          case tpe => asm.loadUntyped(dst, cbcTypeKind(tpe), src)
        }
        case (UntypedSlot(dst, _), src) => (node.tpe, src) match {
          case (tpe, Reg(src)) =>
            asm.storeUntyped(src, cbcTypeKind(tpe), dst)
          case (_, _: AnyNull) =>
            asm.storeUntypedImm(0, dst)
          case (_, IConst(c)) =>
            asm.storeUntypedImm(c, dst)
          case (_, LConst(c)) =>
            asm.storeUntypedImm(c, dst)
          case (_, HConst(bits)) =>
            asm.storeUntypedImm(bits, dst)
          case (_, FConst(c)) =>
            asm.storeUntypedImm(java.lang.Float.floatToRawIntBits(c), dst)
          case (_, DConst(c)) =>
            asm.storeUntypedImm(java.lang.Double.doubleToRawLongBits(c), dst)
        }
      }
    }

    private def addLivenessHints(node: Node): Unit = {
      if (needGCMap(node)) {
        gatherGCMapCBC(node)
      }
    }

    override protected def genNop(): Unit = asm.nop()

    private def genGCPoint(gcPoint: GCPoint): Unit = {
      addXSite(gcPoint)
      asm.gcpoint()
      saveGCState(gcPoint)
    }

    private def genBox(n: Box): Unit = {
      val IReg(dst) = n
      n.value match {
        case sa: HasFrameSlot =>
          val slot = sa.slot.asInstanceOf[TypedFrameSlotCBC].typedSlot
          if (n.base.containsTypeVariables) {
            val IReg(ti) = n.baseTypeInfo
            asm.boxGeneric(slot, dst, ti)
          } else {
            asm.box(slot, dst)
          }
        case IReg(src) if (n.base.containsTypeVariables) =>
          val IReg(ti) = n.baseTypeInfo
          asm.boxGeneric(src, dst, ti)
        case Reg(src) => asm.box(src, dst, n.base.toCbc)
        case _: Void  =>
          if (n.base.containsTypeVariables) {
            val IReg(ti) = n.baseTypeInfo
            asm.boxGeneric(IR.IRZ, dst, ti)
          } else {
            asm.box(IR.IRZ, dst, n.base.toCbc)
          }
      }
      addXSite(n)
      saveGCState(n)
    }

    private def genUnbox(n: Unbox): Unit = {
      val IReg(src) = n.value
      n match {
        case Reg(dst) => asm.unbox(dst, src, n.base.toCbc)
      }
    }

    private def genUnboxRec(n: UnboxRec): Unit = {
      val IReg(src) = n.value
      asm.unbox(n.slot.asInstanceOf[TypedFrameSlotCBC].typedSlot, src)
    }

    private def genUnboxLea(n: UnboxLea): Unit = {
      val IReg(dst) = n
      val IReg(src) = n.value
      asm.leaBox(dst, src)
    }

    private def genSpawnFuture(n: SpawnFuture): Unit = {
      val IReg(futureReg) = n.future
      asm.spawnFuture(futureReg, n.retType.toCbc)
      addXSite(n)
      saveGCState(n)
    }

    private def genSpawnClosure(n: SpawnClosure): Unit = {
      val IReg(closureReg) = n.closure
      asm.spawn(closureReg, n.closureType.toCbc)
      addXSite(n)
      saveGCState(n)
    }

    private def genOptionTagGeneric(n: OptionTagGeneric): Unit = {
      val IReg(dst) = n
      val IReg(src) = n.value
      val IReg(bti) = n.baseTypeInfo
      asm.tagGeneric(dst, src, bti, n.optionType.toCbc)
    }

    private def genOptionPayloadGeneric(n: OptionPayloadGeneric): Unit = {
      val IReg(dst) = n
      val IReg(src) = n.value
      val IReg(bti) = n.baseTypeInfo
      val IReg(oti) = n.optionTypeInfo
      asm.payloadGeneric(dst, src, bti, oti, n.optionType.toCbc)

      addXSite(n)
      saveGCState(n)
    }

    private def genNewNoneOptionGeneric(n: NewNoneOptionGeneric): Unit = {
      val IReg(dst) = n
      val IReg(bti) = n.baseTypeInfo
      val IReg(oti) = n.optionTypeInfo
      asm.newNoneGeneric(dst, bti, oti, n.optionType.toCbc)

      addXSite(n)
      saveGCState(n)
    }

    private def genNewSomeOptionGeneric(n: NewSomeOptionGeneric): Unit = {
      val IReg(dst) = n
      val IReg(src) = n.value
      val IReg(bti) = n.baseTypeInfo
      val IReg(oti) = n.optionTypeInfo
      asm.newSomeGeneric(dst, src, bti, oti, n.optionType.toCbc)

      addXSite(n)
      saveGCState(n)
    }

    private def genAssignGeneric(n: AssignGeneric): Unit = {
      val IReg(dst) = n.dst
      val IReg(src) = n.src
      val IReg(bti) = n.baseTypeInfo
      asm.assignGeneric(dst, src, bti)

      addXSite(n)
      saveGCState(n)
    }

    private def genInstanceOfGeneric(n: InstanceOfGeneric): Unit = {
      val IReg(dst) = n
      val IReg(obj) = n.obj
      val IReg(bti) = n.targetTypeInfo
      asm.instanceOfGeneric(dst, obj, bti)
    }

    private def genNewGeneric(n: NewGeneric): Unit = {
      assert(iReg(n) == IR1)
      val IReg(ti) = n.allocTypeInfo
      // TODO: do we need it here?
      val t = n.allocType match {
        case SignatureType.Box(t) => t
        case t => t
      }
      val fasm = asm.asInstanceOf[ForkedISA12Assembler]
      if (t.isCangjieLambda) {
        fasm.newClosureGeneric(ti, t.toCbc)
      } else {
        fasm.newobjGeneric(ti, t.toCbc)
      }
      addXSite(n)
      saveGCState(n)
    }

    private def genAtomic(n: AtomicOps.AtomicNode): Unit = {
      val adapter = asm.adapter
      n match {
        case x: AtomicOps.Load =>
          val IReg(dst) = x
          val IReg(obj) = x.obj
          val field = adapter.field(x.field)
          asm.atomicLoad(dst, obj, field)

        case x: AtomicOps.Store =>
          val IReg(src) = x.value
          val IReg(obj) = x.obj
          val field = adapter.field(x.field)
          asm.atomicStore(src, obj, field)

        case x: AtomicOps.CAS =>
          val IReg(dst) = x
          val IReg(obj) = x.obj
          val IReg(src1) = x.compareValue
          val IReg(src2) = x.swapValue
          val field = adapter.field(x.field)
          asm.cas(dst, obj, src1, src2, field)

        case x: AtomicOps.Simple =>
          import AtomicOps.Simple.Kind as Kind
          val gen = x.kind match {
            case Kind.SWAP       => asm.atomicSwap
            case Kind.FETCH_ADD  => asm.atomicFetchAdd
            case Kind.FETCH_SUB  => asm.atomicFetchSub
            case Kind.FETCH_AND  => asm.atomicFetchAnd
            case Kind.FETCH_OR   => asm.atomicFetchOr
            case Kind.FETCH_XOR  => asm.atomicFetchXor
          }

          val IReg(dst) = x
          val IReg(src) = x.value
          val IReg(obj) = x.obj
          val field = adapter.field(x.field)

          gen(dst, obj, src, field)
      }
    }

    private def genZeroValue(node: Node): Unit = {
      val zv  = node.asInstanceOf[ZeroValueGeneric]
      val Reg(dst) = zv
      val IReg(ti) = zv.ti
      asm.zeroval(dst, ti)
    }

    /** Generates assembler pattern for given `node`. */
    @nowarn("cat=deprecation")
    override protected def genNodeImpl(node: Node): Unit = {
      if (!trackLivenessDuringCodegen(node)) {
        addLivenessHints(node)
      }
      node match {
        case x: SaveCallRefTypeInfo        => genSaveCallRefTypeInfo(x)  // The actual destination is IR_ACC, even when the allocated resources are equal.
        case x: Cmp                        => genCmp(x)
        case x: Sub                        => genSub(x)
        case x: Pow                        => genPow(x)
        case x: IDivRemOp                  => genIDivRemOp(x)
        case x: FDiv                       => genFDiv(x)
        case x: LogicalBinaryOp            => genLogical(x)
        case x: CheckedUnary               => genCheckedUnary(x)
        case x: CheckedOp                  => genCheckedOp(x)
        case x: CheckedShift               => genCheckedShift(x)
        case x: SaturatingOp               => genSaturatingOp(x)
        case x: ArithCommutativeOp         => genArithCommutativeOp(x)
        case x: TypeSize                   => genTypeSize(x)
        case x: TypeAlign                  => genTypeAlign(x)
        case x: TypeSizeGeneric            => genTypeSizeGeneric(x)
        case x: TypeAlignGeneric           => genTypeAlignGeneric(x)
        case x: BinaryOp                   => shouldNotReachHere(s"unexpected BinaryOp: $x")
        case x: Shift                      => genShift(x)
        case x: Cast                       => genCast(x)
        case x: CheckedValueConvert        => genCheckedValueConvert(x)
        case x: New                        => genNew(x)
        case x: BitFieldExtract            => genBFX(x)
        case x: Neg                        => genNeg(x)
        case x: ArrayLength                => genArrLen(x)
        case x: ArrayGet                   => shouldNotReachHere(s"ArrayGet must be represented as FieldSeqOperation: $x")
        case x: ArrayPut                   => shouldNotReachHere(s"ArrayPut must be represented as FieldSeqOperation: $x")
        case x: ArrayFill                  => genArrayFill(x)
        case x: ArrayIndexCheck            => genArrayIndexCheck(x)
        case x: NewArray                   => genNewArr(x)
        case x: NewArrayGeneric            => genNewArrGeneric(x)
        case x: NewArrayFill               => genNewArrFill(x)
        case x: PackageInitCheck           => genPackageInitCheck(x)
        case x: InstanceOf                 => genInstanceOf(x)
        case x: ControlledInstanceOf       => genInstanceOf(x)
        case x: CheckCast                  => genCheckCast(x)
        case x: DivisorCheck               => genDivisorCheck(x)
        case x: GCPoint                    => genGCPoint(x)
        case x: MathIntrinsic              => genMathIntrinsic(x)
        case x: PowI                       => genPowI(x)
        case x: LoadMemory                 => genLoadMemory(x)
        case x: StoreMemory                => genStoreMemory(x)
        case x: CopyStructure              => genCopyStructure(x)
        case x: CopyStructureGeneric       => genCopyStructureGeneric(x)
        case x: InitObj                    => genInitObj(x)
        case x: EndLocalUnmovable          => genEndLocalUnmovable(x)
        case x: CatchCBC                   => genCatch(x)

        case x: Box => genBox(x)
        case x: Unbox => genUnbox(x)
        case x: UnboxRec => genUnboxRec(x)
        case x: UnboxLea => genUnboxLea(x)

        case x: SpawnFuture => genSpawnFuture(x)
        case x: SpawnClosure => genSpawnClosure(x)

        case x: OptionTagGeneric => genOptionTagGeneric(x)
        case x: OptionPayloadGeneric => genOptionPayloadGeneric(x)
        case x: NewNoneOptionGeneric => genNewNoneOptionGeneric(x)
        case x: NewSomeOptionGeneric => genNewSomeOptionGeneric(x)
        case x: AssignGeneric => genAssignGeneric(x)
        case x: InstanceOfGeneric => genInstanceOfGeneric(x)
        case x: NewGeneric => genNewGeneric(x)

        case x: LoadAtFieldAddress => genLoadAtFieldAddress(x)
        case x: StoreAtFieldAddress => genStoreAtFieldAddress(x)
        case x: FieldSeqOperation => genFieldSeqOperation(x)

        case x: InitStringRecord => genInitStringRecord(x)

        case _: MemBarrier => // nop
          // TODO: make proper support for barriers in CBC: JET-14017
          // TODO: overrides common code generator, remove it when CodeEmitterCBC appear

        case x: ZeroRefs =>
          asm.zerorefs(x.sa.slot.asInstanceOf[TypedFrameSlotCBC].typedSlot)

        case x: LoadTypeInfo =>
          val IReg(dst) = x
          asm.loadTypeInfoSig(dst, x.target.toCbc)

        case x: LoadTypeInfoGeneric =>
          val IReg(dst) = x
          asm.loadTypeInfoGeneric(dst, x.target.uninstantiated.toCbc)

        case x: GenericTypeArg =>
          val IReg(dst) = x
          val IReg(ti) = x.typeInfo
          asm.typeArg(ti, x.idx, dst)

        case x: ThisTypeInfoByCBC =>
          val IReg(dst) = x
          val IReg(obj) = x.obj
          asm.loadTypeInfoObj(dst, obj)

        case x: AtomicOps.AtomicNode =>
          genAtomic(x)

        case x: ZeroValueGeneric => genZeroValue(x)

        case _ => super.genNodeImpl(node)
      }
      updateLiveness(node)
    }

    // TODO: its time to introduce CodeEmitterCBC
    override protected def genJump(target: Label): Unit = asm.jmp(target)

    override protected def genJump(target: Block, isNext: Block => Boolean): Unit =
      if (!isNext(target)) genJump(startOf(target))

    // TODO: fix hierarchy
    override protected def genReturn(): Unit = notImplemented(CBC)

    private def genReturnIsa12(ret: Return): Unit = {
      val retType = rootMethod.getReturnType
      if (retType.isZST) {
        asm.ret(IR.IR1, W64) // TODO: mark as primitive when ret.ref is separated from ret.64
        return
      }

      val width = if (retType.width < W64) W32 else W64

      ret.inValue match {
        case IReg(v) if retType.isReference =>
          asm.retRef(v)
          transferMark(v, IR.IR1)

        case IReg(v) =>
          asm.ret(v, width)
          transferMark(v, IR.IR1)

        case FReg(v) =>
          asm.fret(v, width)
      }
    }

    private def conditionCode(condition: Condition): CC = {
      condition match {
        case Condition.GE_OR_UNORDERED => CC.GE
        case Condition.GT_OR_UNORDERED => CC.GT
        case Condition.LT_OR_UNORDERED => CC.LT
        case Condition.LE_OR_UNORDERED => CC.LE
        case Condition.EQ => CC.EQ
        case Condition.NE => CC.NE
        case Condition.LT => CC.LT
        case Condition.LE => CC.LE
        case Condition.GT => CC.GT
        case Condition.GE => CC.GE
        case Condition.UGE => CC.GE
        case Condition.UGT => CC.GT
        case Condition.ULT => CC.LT
        case Condition.ULE => CC.LE
      }
    }

    /** Generates assembler pattern for end of given `block`. */
    override protected def genBlockEnd(block: Block, isNext: Block => Boolean): Unit = {
      genBlockEnd0(block, isNext)
      updateLiveness(block.blockEnd)
    }

    override def genCode0(segment: Segment, layout: Layout, xInfo: XInfo, methodStart: Label, slowPathStubStart: Label): Code = {
      CodeCBC(segment, xInfo, exTable.build, sourceCodeInfo.build, livenessInfo)
    }

    override def doFreeze(): Unit = {}

    private lazy val sourceCodeInfo = SourceCodeInfo.Builder()
    private lazy val exTable = ExceptionTable.Builder()

    override protected def genSourceCodeInfo(n: Node): Unit = {
      (n, n.pos) match {
        case (n: SpinalNode, p: BytecodePosition) if n.hasXSite && p.lineNumber > 0 =>
          sourceCodeInfo.add(segment.newBoundLabel, p.lineNumber)
        case _ => // do nothing  
      }
    }

    override def genXHandlerInfo(b: Block): Unit = {
      b.singleXHandlerOption.foreach(xb => exTable.addRegionRef(startOf(b), endOf(b), startOf(xb)));
    }

    private def genBlockEnd0(block: Block, isNext: Block => Boolean): Unit = block.blockEnd match {
      case branch: If =>
        val (condition, _, directJmpBlock, condJmpBlock) = prepareGenBranch(branch, isNext)
        val condJmpLabel = startOf(condJmpBlock)
        val selector = branch.singleAttachedByReason(Group.AttachReason.COND_BRANCH_ARG).get

        selector match {
          case Cmp(_, l, r) if l.tpe.isFloatingPointType =>
            asm.bcc(branchOp(condition, l.tpe), fReg(l), fReg(r), widthOf(l), condJmpLabel)

          case CmpOrTest(_, l, n: AnyNull) =>
            assert(l.tpe.isTraceableRefType, s"$l")
            asm.bcc(branchOp(condition, l.tpe), iReg(l), IR.IRZ, W64, condJmpLabel)

          case CmpOrTest(_, l, r @ IntegralConst(c)) =>
            assert(r.tpe.isIntegralType, s"${r.tpe}")
            // Performing normalization later is hard, because before bcc we also probably generate fext.ld.# operation.
            // And we need to normalize imm before this happens.
            asm.bcc(branchOp(condition, l.tpe), iReg(l), c, widthOf(l), condJmpLabel)

          case CmpOrTest(_, l, r) =>
            assert(l.tpe.isIntegralType || l.tpe.isTraceableRefType, s"${l.tpe}")
            asm.bcc(branchOp(condition, l.tpe), iReg(l), iReg(r), widthOf(l), condJmpLabel)
        }

        genJump(directJmpBlock, isNext)

      case Goto(_, target) =>
        genJump(target, isNext)

      case ret: Return if Isa12Mode =>
        genReturnIsa12(ret)

      case _ =>
        super.genBlockEnd(block, isNext)
    }

    def livenessInfo: LivenessInfoCollector.AllStates = livenessCollector.collect
  }

  private def cbcTypeKind(`type`: Type): CbcTypeKind = `type` match {
    case _: EopType | _: FragileReferenceType => CbcTypeKind.REF
    case _: RecordAddrType                    => CbcTypeKind.REC
    case ThinType | _: FragilePointerType     => CbcTypeKind.U64
    case IntType                              => CbcTypeKind.I32
    case LongType                             => CbcTypeKind.I64
    case HalfType                             => CbcTypeKind.F16
    case FloatType                            => CbcTypeKind.F32
    case DoubleType                           => CbcTypeKind.F64
    case HolderType(sig)                      =>
      assert(!sig.isTypeVariable, "unexpected to have holder type instantiated by type variable")
      cbcTypeKind(ValueType.fromSig(sig))
    case _                                    => CbcTypeKind.I32
  }
}
