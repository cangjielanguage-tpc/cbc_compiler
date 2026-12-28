/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.compiler.opt.lowering.cbc

import com.huawei.excelsior.common.CodeHelpers.shouldNotCallThis
import com.huawei.excelsior.jet.compiler.opt.ir.Resources.FrameSlot
import com.huawei.excelsior.jet.compiler.opt.ir.Universe
import com.huawei.excelsior.jet.compiler.opt.lowering.arch64.LoweringArch64
import com.huawei.excelsior.jet.compiler.opt.middle.Optimize
import com.huawei.excelsior.jet.compiler.opt.middle.devirtualization.TauInfo
import com.huawei.excelsior.jet.compiler.symlevel.{SignatureType, Type as SymType}
import com.huawei.excelsior.jet.compiler.types.Guards.*
import com.huawei.excelsior.jet.compiler.{RTSProc, symlevel}

trait LoweringCBC extends LoweringArch64 with PreLoweringCBC { self: Universe with Optimize =>

  override protected def MaxArrayFillSizeForSplitting = 10

  override private[lowering] def lowerAJArrayFill(arrayFill: AJArrayFill): Unit = {
    val array = arrayFill.array
    val arrayType = arrayFill.arrayType
    val elementType = arrayType.getArrayElemType

    // Start new block to guarantee valid creation of loop index in header with exactly one forward edge.
    // Backward edge will be added later, when Proxy is replaced by Phi function.
    val header = continue(Goto())
    val index = Proxy(LongType)(header)

    // TODO: JET-17408
    val whileCheck = If(Cmp(index.tpe, Condition.ULT)(index, CangjieArrayLength(array)))

    continue(whileCheck.trueExit)

    val field = IndexFieldReference(arrayType, elementType)(index)
    if (elementType.isRecord) {
      val address = GetFieldSeqRef(array, array, field)
      CopyStructure(elementType)(array, address, arrayFill.valueBaseRef, arrayFill.value)
    } else {
      StoreFieldSeqFixedSize(array, array, arrayFill.value, field)
    }

    // Add backward edge and replace Proxy with proper Phi function.
    val backEdge = Goto()
    header.addArg(backEdge)
    assert(header.args.size == 2)
    index.replaceBy(Phi(index.tpe)(header, LConst(0), Add(index, LConst(1))))

    continue(whileCheck.falseExit)
  }

  import LoweringKind.*
  override protected def shouldBeLoweredCases(node: Node) = node match {
    case x: PureCheck if x.trusted => super.shouldBeLoweredCases(x)
    case x: MathIntrinsic if procForMathIntrinsic(x).isDefined => super.shouldBeLoweredCases(node)
    case _: AcquireRawData | _: ReleaseRawData => super.shouldBeLoweredCases(node)
    case _: GetElementPtr => super.shouldBeLoweredCases(node)
    case _: ArrayFill => super.shouldBeLoweredCases(node)
    case _: SymbolAddress | _: InstanceDescriptorBy | _: ThisTypeInfo | _: ThisTypeInfoBy => super.shouldBeLoweredCases(node)
    case _: NewStackAllocated => SPINAL

    case pf: PutJavaFieldOperation if pf.field.isAJFlat => SPINAL

    case _: NewArrayCopy => super.shouldBeLoweredCases(node)
    case _: NewArrayMimic | _: AJArrayFill | _: VArrayFill | _: VArrayFillByLambda | _: CangjieArrayFillGeneric => COMPLEX
    case _: AbstractNullCheck => super.shouldBeLoweredCases(node)

    case _: ErrorRTSCall | _: PreparationCheck => super.shouldBeLoweredCases(node)

    case d: Deprive if d.isLoweredWithWeakCast => COMPLEX
    case _: WeakCast => COMPLEX

    case _: TauSwitch => COMPLEX

    case e: Evacuate => COMPLEX

    case _: WriteBarrier | _: VerificationWriteBarrier => super.shouldBeLoweredCases(node)

    case _: Switch => COMPLEX

    case node @ IDivRemByConstOp(_) if !node.isDiv => FLOATING

    case _ => NONE // no lowering for CBC
  }

  override private [lowering] def procForMathIntrinsic(node: MathIntrinsic): Option[symlevel.Method] = {
    import Java.Lang.MathIntrinsic.*
    node.kind match {
      case D_SQRT | F_SQRT | H_SQRT => None
      case D_ABS | F_ABS | H_ABS => None
      case D_POW | F_POW => None
      case D_SIN | D_COS | D_LOG | F_SIN | F_COS | F_LOG | H_SIN | H_COS | H_LOG => None
      case D_CEIL | D_FLOOR | F_CEIL | F_FLOOR | H_CEIL | H_FLOOR => None
      case D_EXP | D_LOG10 | D_LOG2 | D_EXP2 | D_TRUNC
           | F_EXP | F_LOG10 | F_LOG2 | F_EXP2 | F_TRUNC
           | H_EXP | H_LOG10 | H_LOG2 | H_EXP2 | H_TRUNC => None
      case _ => super.procForMathIntrinsic(node)
    }
  }

  override def copyRecord(t: SignatureType, dst: Node, src: Node): Unit = copyRecordByFields(t, dst, src)

  override def decomposeNode(node: Node): Node = node match {
    case x: PutJavaFieldOperation => lowerPutFlatField(x); null
    case e: Evacuate => lowerEvacuate(e)
    case node @ IDivRemByConstOp(_) => lowerIntegralRem(node)
    case _ => super.decomposeNode(node)
  }

  private def lowerPutFlatField(pf: PutJavaFieldOperation): Unit = {
    assert(pf.field.isAJFlat)
    val fieldType = pf.field.getType
    val recordAddr = pf match {
      case _: PutStatic => GetStatic(pf.field)
      case pf: PutField => GetField(pf.field)(pf.obj)
    }
    copyRecord(fieldType, recordAddr, pf.inValue0)
  }

  override private[lowering] def lowerAcquireRawData(n: AcquireRawData) = {
    RTSCall(RTSProc.CJ_AcquireRawData)(n.array)
  }

  override private[lowering] def lowerReleaseRawData(n: ReleaseRawData) = {
    RTSCall(RTSProc.CJ_ReleaseRawData)(n.array, n.pointer)
  }

  private def lowerIntegralRem(op: IDivRemOp): Node = {
    assert(!op.isDiv)
    val quotient = if (op.isUnsigned) {
      UDiv(op.tpe)(op.l, op.r)
    } else {
      IDiv(op.tpe)(op.l, op.r)
    }
    Sub(op.l, Mul(op.r, quotient))
  }

  override protected def useCacheForBackupWeakCast = true

  override def genWeakCast(obj: Node, itype: symlevel.Type): Node = InterfaceCastCBC(itype)(obj) // Unlike other platforms, CBC interpreter/jit should choose cache locations by themselves

  override def genWeakCastNoCache(obj: Node, itype: symlevel.Type): Node = shouldNotCallThis()

  override protected def genCheckRich(n: Node): (If, Node, Node) = {
    val enrichment = ExtractEnrichment(n)
    val checkRich = If(Cmp(AddrType, Condition.NE)(enrichment, addrNull))
    (checkRich, null, enrichment)
  }

  override def genExtractObject(rich: Node, bits: Node, enrichment: Node): Node = {
    // `MiscOps.lowerRawDeprive` uses `genExtractObject` itself,
    // but in case of CBC it won't lead to uncontrollable recursion,
    // since `RawDeprive` nodes aren't lowered.
    RawDeprive(rich)
  }

  override def genMakeCIAO(itype: symlevel.Type, plain: Node, enrichment: Node): Node = enrichment

  private def rewriteInterfaceChecks(typeCheck: AbstractTypeCheck): Node = {
    assert(typeCheck.targetType.isInterface)

    val itableOffset = genWeakCast(typeCheck.obj, typeCheck.targetType.symType)

    adjustDependingWeakCasts(typeCheck, itableOffset)

    itableOffset
  }

  override protected def lowerInterfaceCheckCast(checkCast: CheckCast): Unit = {
    val itableOffset = rewriteInterfaceChecks(checkCast)

    val itableBranch = ifAddrEq(itableOffset, IntegralConst(AddrIntType)(0))
    val castSucceed = itableBranch.falseExit
    val throwEdge = itableBranch.trueExit

    val (rtsProc, args) = checkCast.throwInfo
    coldBlockWithErrorRTSCallAndHalt(throwEdge)(checkCast, rtsProc, args*)
    continue(castSucceed)
  }

  override protected def lowerInterfaceInstanceOf(instanceOf: InstanceOf): Node = {
    val itableOffset = rewriteInterfaceChecks(instanceOf)

    CondVal(Cmp(AddrIntType, Condition.GE)(itableOffset, IntegralConst(AddrIntType)(0)))
  }

  override protected[lowering] def genTypeGuardTest(guard: TypeGuard, obj: Node) =
    TypeTest(guard, TauInfo.Unknown)(obj)

  override private[lowering] def lowerGetElementPtr(n: GetElementPtr) =
    Add(ReinterpretCast(n.base.tpe, AddrType)(n.base), IntegralConst(AddrType)(n.field.getInstanceFieldOffset))

  override private[lowering] def lowerNewStackAllocated(newOp: NewStackAllocated) = {
    val tpe = newOp.allocType
    assert(tpe.isClass)

    val sa = StackAlloc(FrameSlot.NewOnStack(tpe))

    InitObj(sa)
    PublishRef(sa)
  }

  override private[lowering] def lowerEvacuate(e: Evacuate): Node = {
    val objSrc = e.obj

    val nullBranch = makeNullTest(objSrc)
    val evacuateUnderNullTest = safeLoweredNodeClone(e)

    join(objSrc at nullBranch, evacuateUnderNullTest at Goto())
  }

  override private[lowering] def lowerThisTypeInfo(n: ThisTypeInfo): Node = ThisTypeInfoCBC(n.target)

  override private[lowering] def lowerThisTypeInfoBy(n: ThisTypeInfoBy): Node = ThisTypeInfoByCBC(n.obj)

  protected def clearHigh16Bits(node: Node): Node = node
}
