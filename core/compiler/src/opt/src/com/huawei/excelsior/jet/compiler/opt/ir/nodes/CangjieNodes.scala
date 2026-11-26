/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.compiler.opt.ir.nodes

import com.huawei.excelsior.common.CodeHelpers.shouldNotReachHere
import com.huawei.excelsior.jet.assembler.AsmType
import com.huawei.excelsior.jet.compiler.opt.ir.Resources.FrameSlot
import com.huawei.excelsior.jet.compiler.opt.ir.Universe

import PartialFunction.condOpt
import com.huawei.excelsior.jet.compiler.abi.ABI
import com.huawei.excelsior.jet.compiler.chir.CHIR
import com.huawei.excelsior.jet.compiler.symlevel.MethodReferenceAccessKind.STATIC
import com.huawei.excelsior.jet.compiler.symlevel.{CangjieFieldReference, Field, MethodReference, MethodSignature, MethodType, SignatureType}
import com.huawei.excelsior.jet.util.Closure
import com.huawei.excelsior.jet.util.ScalaCollections.mapWith

import java.lang.Double.doubleToRawLongBits
import java.lang.Float.floatToRawIntBits
import scala.annotation.tailrec

trait CangjieNodes { self: Universe =>

  sealed trait FieldSeqOperation extends Node {
    def fields: Seq[Node]
    def refs: Seq[CangjieReferenceNode] = FieldSeqOperation.refs(fields)
    def initialRef: CangjieReferenceNode = FieldSeqOperation.initialRef(fields)
    def lastRef: CangjieReferenceNode = FieldSeqOperation.lastRef(fields)
    def resultTypeInfo: Option[Node] = FieldSeqOperation.resultTypeInfo(fields)
    def refType: SignatureType = FieldSeqOperation.refType(fields)
    def resType: SignatureType = FieldSeqOperation.resType(fields)

    // Object reference of derived pointer or Global/Local base handle
    // (see DerivedPtr.BaseHandle).
    def baseRef: Node
    
    def splitFields: (Seq[CangjieReferenceNode], Seq[CangjieReferenceNode]) = {
      val suffixSize = if (resType.isVariableSizeType) 0 else refs.reverseIterator.takeWhile(_.isPlain).size
      refs.splitAt(refs.size - suffixSize)
    }
  }

  object FieldSeqOperation {
    def refs(fields: Seq[Node]): Seq[CangjieReferenceNode] = {
      require(fields.nonEmpty)
      val references = fields.last match {
        case _: CangjieReferenceNode => fields
        case _ => fields.init
      }
      require(references.nonEmpty)
      references.map {
        case node: CangjieReferenceNode => node
        case node => shouldNotReachHere(s"Unexpected node inside field sequence: $node")
      }
    }

    def initialRef(fields: Seq[Node]): CangjieReferenceNode = refs(fields).head
    def lastRef(fields: Seq[Node]): CangjieReferenceNode = refs(fields).last
    def resultTypeInfo(fields: Seq[Node]): Option[Node] = fields.drop(refs(fields).size).headOption

    def refType(fields: Seq[Node]): SignatureType = initialRef(fields).refType
    def resType(fields: Seq[Node]): SignatureType = lastRef(fields).fieldType

    def refTpe(fields: Seq[Node]): Type = ValueType.fromSig(refType(fields))
    def resTpe(fields: Seq[Node]): Type = {
      val res = resType(fields)
      res match {
        case res: SignatureType.OptionLikeEnum if res.someType.isTypeVariable => TRefType
        case _ => if (res.isVariableSizeType) TRefType else ValueType.fromSig(res)
      }
    }
    def resAddrTpe(fields: Seq[Node]): Type = {
      val res = resType(fields)
      res match {
        case res: SignatureType.OptionLikeEnum if res.someType.isTypeVariable => TRefType
        case _ => if (res.isRecord) ValueType.fromSig(res) else AddrType
      }
    }
    def hasGeneric(fields: Seq[Node]): Boolean = resultTypeInfo(fields).nonEmpty || refs(fields).exists(_.isInstanceOf[CangjieReferenceNodeGeneric])

    def isConstOffset(fields: Seq[Node]): Boolean = !hasGeneric(fields) && !refs(fields).exists(_.isInstanceOf[IndexFieldReference])
  }

  sealed trait InstanceFieldSeqOperation extends FieldSeqOperation {
    // Potentially derived pointer inside of baseRef.
    // Field sequence is traversed starting from this pointer.
    def base: Node
  }

  class GetFieldSeqRef private(proto: GetFieldSeqRef.Proto)
    extends FloatingNodeWithVarArgs(proto) with InstanceFieldSeqOperation with ControlledNode {

    override def fields: Seq[Node] = argsTail(3)

    def baseRef = arg(1)
    def base = arg(2)
  }

  object GetFieldSeqRef {
    case class Proto private[GetFieldSeqRef](refType: Type, resType: Type)
      extends VarArgs[GetFieldSeqRef](ControlType, TRefType, refType)(AddrType)(resType) {

      def newInstance() = new GetFieldSeqRef(this)
    }

    def proto(refType: Type, resType: Type) = {
      Prototype.intern(Proto(refType, resType))
    }

    def apply(baseRef: Node, base: Node, fields: Node*): Node = {
      require(FieldSeqOperation.initialRef(fields).maybeField.forall(!_.isStatic))
      proto(FieldSeqOperation.refTpe(fields), FieldSeqOperation.resAddrTpe(fields))(baseRef +: base +: fields*)
    }

    def unapply(x: GetFieldSeqRef) = Some(x.fields, x.baseRef, x.base)
  }

  class GetStaticFieldSeqRef private(proto: GetStaticFieldSeqRef.Proto)
    extends FloatingNodeWithVarArgs(proto) with FieldSeqOperation with ControlledNode {

    override def fields: Seq[Node] = argsTail(2)

    def baseRef = arg(1)
  }

  object GetStaticFieldSeqRef {
    case class Proto private[GetStaticFieldSeqRef](resType: Type)
      extends VarArgs[GetStaticFieldSeqRef](ControlType, TRefType)(AddrType)(resType) {

      def newInstance() = new GetStaticFieldSeqRef(this)
    }

    def proto(resType: Type) = {
      Prototype.intern(Proto(resType))
    }

    def apply(base: Node, fields: Node*): Node = {
      require(FieldSeqOperation.initialRef(fields).maybeField.exists(_.isStatic))
      require(fields.size == 1 || !FieldSeqOperation.initialRef(fields).fieldType.isTraceableReference, fields)
      proto(FieldSeqOperation.resAddrTpe(fields))(base +: fields*)
    }

    def unapply(x: GetStaticFieldSeqRef) = Some(x.fields)
  }

  class LoadFieldSeq private(proto: LoadFieldSeq.Proto)
    extends NodeWithVarArgs(proto) with InstanceFieldSeqOperation with SpinalMemoryNode with ProducesValue with CanThrow {

    override def fields: Seq[Node] = argsTail(4)

    def baseRef = arg(2)
    def base = arg(3)

    override def canThrow = resType.isVariableSizeType
  }

  object LoadFieldSeq {
    case class Proto private[LoadFieldSeq](refType: Type, resType: Type)
      extends VarArgs[LoadFieldSeq](ControlType, MemoryType, TRefType, refType)(AddrType)(resType)
      with ControlMemoryValueTagged[LoadFieldSeq] {

      def newInstance() = new LoadFieldSeq(this)
    }

    def proto(refType: Type, resType: Type) = {
      Prototype.intern(Proto(refType, resType))
    }

    def apply(baseRef: Node, base: Node, fields: Node*): Node = {
      require(FieldSeqOperation.initialRef(fields).maybeField.forall(!_.isStatic))
      require(!FieldSeqOperation.resType(fields).isRecord || FieldSeqOperation.resType(fields).isVariableSizeType)
      require(!FieldSeqOperation.resType(fields).isZST)
      proto(FieldSeqOperation.refTpe(fields), FieldSeqOperation.resTpe(fields))(baseRef +: base +: fields*)
    }

    def unapply(x: LoadFieldSeq) = Some(x.fields, x.baseRef, x.base)
  }

  class LoadStaticFieldSeq private(proto: LoadStaticFieldSeq.Proto)
    extends FloatingNodeWithVarArgs(proto) with FieldSeqOperation with ControlledNode with HasInMemory {

    override def fields: Seq[Node] = argsTail(3)

    def baseRef = arg(2)
  }

  object LoadStaticFieldSeq {
    case class Proto private[LoadStaticFieldSeq](resType: Type)
      extends VarArgs[LoadStaticFieldSeq](ControlType, MemoryType, TRefType)(AddrType)(resType) {

      def newInstance() = new LoadStaticFieldSeq(this)
    }

    def proto(resType: Type) = {
      Prototype.intern(Proto(resType))
    }

    def apply(base: Node, fields: Node*): Node = {
      require(FieldSeqOperation.initialRef(fields).maybeField.exists(_.isStatic))
      require(!FieldSeqOperation.resType(fields).isRecord || FieldSeqOperation.resType(fields).isVariableSizeType)
      require(!FieldSeqOperation.resType(fields).isZST)
      require(fields.size == 1 || !FieldSeqOperation.initialRef(fields).fieldType.isTraceableReference, fields)
      proto(FieldSeqOperation.resTpe(fields))(base +: fields*)
    }

    def unapply(x: LoadStaticFieldSeq) = Some(x.fields, x.baseRef)
  }

  class StoreFieldSeq private(proto: StoreFieldSeq.Proto)
    extends NodeWithVarArgs(proto) with InstanceFieldSeqOperation with SpinalMemoryNode with NotProducesValue {

    override def fields: Seq[Node] = argsTail(5)

    def baseRef = arg(2)
    def base = arg(3)
    def inValue = arg(4)
  }

  object StoreFieldSeq {
    case class Proto private[StoreFieldSeq](refType: Type, resType: Type)
      extends VarArgs[StoreFieldSeq](ControlType, MemoryType, TRefType, refType, resType)(AddrType)(VoidType)
      with ControlMemoryTagged[StoreFieldSeq] {

      def newInstance() = new StoreFieldSeq(this)
    }

    def proto(refType: Type, resType: Type) = {
      Prototype.intern(Proto(refType, resType))
    }

    def apply(baseRef: Node, base: Node, value: Node, fields: Node*): Node = {
      require(FieldSeqOperation.initialRef(fields).maybeField.forall(!_.isStatic))
      require(!FieldSeqOperation.resType(fields).isRecord || FieldSeqOperation.resType(fields).isVariableSizeType)
      require(!FieldSeqOperation.resType(fields).isZST)
      proto(FieldSeqOperation.refTpe(fields), FieldSeqOperation.resTpe(fields))(baseRef +: base +: value +: fields*)
    }

    def unapply(x: StoreFieldSeq) = Some(x.fields, x.baseRef, x.base, x.inValue)
  }

  /** Fills a fixed-size Cangjie VArray with a single value. */
  class VArrayFill private(proto: VArrayFill.Proto) extends NodeWithFixedArgs(proto) with SpinalMemoryNode
    with CompositeNode with NotProducesValue {

    def arrayType: SignatureType.VArray = proto.arrayType.asInstanceOf[SignatureType.VArray]
    def baseRef = arg(2)
    def array = arg(3)
    def valueBaseRef = arg(4)
    def value = arg(5)
  }

  object VArrayFill {
    case class Proto private[VArrayFill](arrayType: SignatureType)
      extends FixedArgs[VArrayFill](ControlType, MemoryType, TRefType, ValueType.fromSig(arrayType),
        TRefType, ValueType.fromSig(arrayType.getArrayElemType))(ControlType)
        with ControlMemoryTagged[VArrayFill] {

      assert(arrayType.isVArray)
      assert(!arrayType.containsTypeVariables, arrayType)
      def newInstance() = new VArrayFill(this)
    }

    def apply(arrayType: SignatureType): Proto = Prototype.intern(Proto(arrayType))
  }

  /** Initializes a fixed-size Cangjie VArray by invoking a lambda for every index. */
  class VArrayFillByLambda private(proto: VArrayFillByLambda.Proto) extends NodeWithFixedArgs(proto) with SpinalMemoryNode
    with CanThrow with CompositeNode with NotProducesValue {

    def arrayType: SignatureType.VArray = proto.arrayType.asInstanceOf[SignatureType.VArray]
    def target: MethodReference = proto.target
    def lambdaType: SignatureType = target.refType.sigType
    def baseRef = arg(2)
    def array = arg(3)
    def initializer = arg(4)
  }

  object VArrayFillByLambda {
    case class Proto private[VArrayFillByLambda](arrayType: SignatureType, target: MethodReference)
      extends FixedArgs[VArrayFillByLambda](ControlType, MemoryType, TRefType, ValueType.fromSig(arrayType),
        ValueType.fromSig(target.refType.sigType))(ControlType) with ControlMemoryTagged[VArrayFillByLambda] {

      assert(arrayType.isVArray)
      assert(!arrayType.containsTypeVariables, arrayType)
      def newInstance() = new VArrayFillByLambda(this)
    }

    def apply(arrayType: SignatureType, target: MethodReference): Proto = Prototype.intern(Proto(arrayType, target))
  }

  class StoreStaticFieldSeq private(proto: StoreStaticFieldSeq.Proto)
    extends NodeWithVarArgs(proto) with FieldSeqOperation with SpinalMemoryNode with NotProducesValue {

    override def fields: Seq[Node] = argsTail(4)

    def baseRef = arg(2)
    def inValue = arg(3)
  }

  object StoreStaticFieldSeq {
    case class Proto private[StoreStaticFieldSeq](resType: Type)
      extends VarArgs[StoreStaticFieldSeq](ControlType, MemoryType, TRefType, resType)(AddrType)(VoidType)
      with ControlMemoryTagged[StoreStaticFieldSeq] {

      def newInstance() = new StoreStaticFieldSeq(this)
    }

    def proto(resType: Type) = {
      Prototype.intern(Proto(resType))
    }

    def apply(base: Node, value: Node, fields: Node*): Node = {
      require(FieldSeqOperation.initialRef(fields).maybeField.exists(_.isStatic))
      require(!FieldSeqOperation.resType(fields).isRecord || FieldSeqOperation.resType(fields).isVariableSizeType)
      require(!FieldSeqOperation.resType(fields).isZST)
      require(fields.size == 1 || !FieldSeqOperation.initialRef(fields).fieldType.isTraceableReference, fields)
      proto(FieldSeqOperation.resTpe(fields))(base +: value +: fields*)
    }

    def unapply(x: StoreStaticFieldSeq) = Some(x.fields, x.baseRef, x.inValue)
  }

  object DerivedPtr {
    // Base pointers

    sealed trait BaseHandle extends FloatingNode with Constant

    class Local private extends LeafNode[Local](TRefType) with BaseHandle

    object Local {
      private lazy val instance = new Local
      def apply() = instance()
    }

    class Global private extends LeafNode[Global](TRefType) with BaseHandle

    object Global {
      private lazy val instance = new Global
      def apply() = instance()
    }

    class Proxy private(proto: Proxy.Proto) extends FloatingNodeWithFixedArgs(proto) {
      def rec = arg(0)
    }

    object Proxy {
      class Proto private[Proxy] extends FixedArgs[Proxy](AddrType)(TRefType) {
        def newInstance() = new Proxy(this)
      }

      def proto() = Prototype.intern(Proto())

      def apply(rec: Node): Node = proto()(rec)

      def unapply(n: Proxy) = Some(n.rec)

      def resolve(rec: Node): Node = ReinterpretCast.skip(rec) match {
        case x if x.tpe.isTraceableRefType => rec
        case x: Param if rootMethod.hasMutRecordParameter && x.num == rootMethod.getMutRecordArgIdx =>
          rootMethodParam(rootMethod.getMutObjectArgIdx)
        case x: ArrayGet if x.arrayType.isRecordArray => x.array
        case x: FieldSeqOperation => x.baseRef
        case x: UnboxLea => x.value
        case x: UnboxRec => x.value
        case x: Phi =>
          // Support for arbitrary complex phi webs
          val web = mapWith[Node, Node](Closure[Node](x) {
            case p: Phi => p.args.map(ReinterpretCast.skip)
            case _ => Iterator.empty
          }) {
            case p: Phi => self.Proxy(TRefType)(p.block)
            case p => resolve(p)
          }
          for ((phi: Phi, proxy: self.Proxy) <- web) {
            val phiArgs = phi.argsSeq.map(a => web(ReinterpretCast.skip(a)).deref)
            proxy.replaceBy(Phi(TRefType)(phi.block +: phiArgs: _*))
          }
          web(x).deref
        case x: NoValue => x
        case x: self.Proxy => DerivedPtr.Proxy(x)
        case x => DerivedPtr.Local()
      }
    }
  }

  class InoutParam private(proto: InoutParam.Proto) extends NodeWithFixedArgs(proto) with SpinalMemoryNode with ProducesValue {
    def chirArg: InoutParam.CHIRType = proto.chirArg
    def value: Node = arg(2)
  }

  object InoutParam {
    type CHIRType = CHIR.LocalVar | CHIR.Parameter

    case class Proto private[InoutParam](chirArg: CHIRType, valueType: Type)
      extends FixedArgs[InoutParam](ControlType, MemoryType, valueType)(AddrType) with ControlMemoryValueTagged[InoutParam] {
      def newInstance() = new InoutParam(this)
    }

    def apply(chirArg: CHIRType)(value: Node): Node = Prototype.intern(Proto(chirArg, value.tpe))(value)
  }

  class ZeroValueGeneric private(proto: ZeroValueGeneric.Proto) extends FloatingNodeWithFixedArgs(proto) {
    def ti = arg(0)
  }

  object ZeroValueGeneric {
    case class Proto private[ZeroValueGeneric]() extends FixedArgs[ZeroValueGeneric](AddrType)(TRefType) {
      def newInstance() = new ZeroValueGeneric(this)
    }

    def proto() = Prototype.intern(Proto())

    def apply(arg: Node): Node = proto()(arg)
  }

  object ZeroValueNode {
    /** Return constant zero value node for given `tpe`. */
    def apply(tpe: Type): Node = tpe match {
      case _: StructureType => AnyNull(tpe)
      case LongType => LConst(0L)
      case IntType => IConst(0)
      case FloatType => FConst(0.0f)
      case DoubleType => DConst(0.0)
    }

    def unapply(node: Node): Boolean = node match {
      case _: AnyNull | LConst(0L) | IConst(0) => true
      case FConst(fc) => floatToRawIntBits(fc) == 0
      case DConst(dc) => doubleToRawLongBits(dc) == 0L
      case _: ZeroValueGeneric => true
      case _ => false
    }
  }

  class LoadTypeInfo private(proto: LoadTypeInfo.Proto)
    extends FloatingNodeWithFixedArgs(proto) with CompositeNode with ControlledNode {
    def target: SignatureType = proto.target
  }

  object LoadTypeInfo {
    case class Proto private[LoadTypeInfo](target: SignatureType)
      extends FixedArgs[LoadTypeInfo](ControlType)(AddrType) with PrototypeStrictNodeClass[LoadTypeInfo, LoadTypeInfo] {
      assert(!target.containsTypeVariables, target)
      def newInstance() = new LoadTypeInfo(this)
    }

    def apply(x: SignatureType) = proto(x)()

    def proto(x: SignatureType) = Prototype.intern(Proto(x))
  }

  class LoadTypeInfoGeneric private(proto: LoadTypeInfoGeneric.Proto)
    extends FloatingNodeWithFixedArgs(proto) with CompositeNode with ControlledNode {
    def target: SignatureType = proto.target
  }

  object LoadTypeInfoGeneric {
    case class Proto private[LoadTypeInfoGeneric](target: SignatureType)
      extends FixedArgs[LoadTypeInfoGeneric](ControlType +: Seq.fill(typeParamsCount(target))(AddrType): _*)(AddrType)
        with PrototypeStrictNodeClass[LoadTypeInfoGeneric, LoadTypeInfoGeneric] {
      assert(target.containsTypeVariables, target)
      assert(typeParamsCount(target) <= 6, target)
      def newInstance() = new LoadTypeInfoGeneric(this)
    }

    private def typeParamsCount(sig: SignatureType): Int = {
      import SignatureType.*
      (sig: @unchecked) match {
        case sig: InstantiatedType  => sig.instantiatedTypeParameters.size
        case sig: Tuple             => sig.params.size
        case sig: CangjieEnum       => sig.params.size
        case _: ArraySlice | _: CangjieArray | _: VArray | _: CPointer => 1
      }
    }

    def apply(x: SignatureType) = proto(x)

    def proto(x: SignatureType) = Prototype.intern(Proto(x))
  }

  class GenericTypeArg private(proto: GenericTypeArg.Proto)
    extends FloatingNodeWithFixedArgs(proto) with CompositeNode with ControlledNode {
    def idx: Int = proto.idx
    def typeInfo = arg(1)
  }

  object GenericTypeArg {
    case class Proto private[GenericTypeArg](idx: Int)
      extends FixedArgs[GenericTypeArg](ControlType, AddrType)(AddrType) with PrototypeStrictNodeClass[GenericTypeArg, GenericTypeArg] {
      assert(idx >= 0)
      def newInstance() = new GenericTypeArg(this)
    }

    def apply(idx: Int)(typeInfo: Node) = proto(idx)(typeInfo)

    def proto(idx: Int) = Prototype.intern(Proto(idx))
  }

  class Box private(proto: Box.Proto) extends NodeWithFixedArgs(proto) with SpinalMemoryNode with ProducesValue with CanThrow {
    def base = proto.base

    def baseTypeInfo = arg(2)
    def value = arg(3)
  }

  object Box {
    case class Proto private[Box](base: SignatureType)
      extends FixedArgs[Box](ControlType, MemoryType, AddrType, ValueType.fromSig(base, instantiateRich = true))(ValueType.fromSig(SignatureType.Box(base)))
      with ControlMemoryValueTagged[Box] {
      assert(!base.isVariableSizeType) // boxing VST is done via LoadFieldSeq

      def newInstance() = new Box(this)
    }

    def proto(base: SignatureType) = Prototype.intern(Proto(base))
    def apply(base: SignatureType)(baseTypeInfo: Node, arg: Node) = proto(base)(baseTypeInfo, arg)
  }

  class Unbox private(proto: Unbox.Proto) extends FloatingNodeWithFixedArgs(proto) with ControlledNode with HasInMemory {
    def base = proto.base

    def baseTypeInfo = arg(2)
    def value = arg(3)
  }

  object Unbox {
    case class Proto private[Unbox](base: SignatureType)
      extends FixedArgs[Unbox](ControlType, MemoryType, AddrType, ValueType.fromSig(SignatureType.Box(base)))(ValueType.fromSig(base, instantiateRich = true)) {
      assert(!base.isRecord)

      def newInstance() = new Unbox(this)
    }

    def proto(base: SignatureType) = Prototype.intern(Proto(base))
    def apply(base: SignatureType)(baseTypeInfo: Node, arg: Node) = proto(base)(baseTypeInfo, arg)
  }

  class UnboxRec private(proto: UnboxRec.Proto) extends FloatingNodeWithFixedArgs(proto) with ControlledNode with HasInMemory with HasFrameSlot with Constant {
    val kind = FrameSlot.Local(proto.base)

    def base = proto.base

    def baseTypeInfo = arg(2)
    def value = arg(3)
  }

  object UnboxRec {
    case class Proto private[UnboxRec](base: SignatureType)
      extends FixedArgs[UnboxRec](ControlType, MemoryType, AddrType, ValueType.fromSig(SignatureType.Box(base)))(ValueType.fromSig(base, instantiateRich = true)) {
      assert(base.isRecord)

      def newInstance() = new UnboxRec(this)
    }

    def proto(base: SignatureType) = Prototype.intern(Proto(base))
    def apply(base: SignatureType)(baseTypeInfo: Node, arg: Node) = proto(base)(baseTypeInfo, arg)
  }

  class UnboxLea private(proto: UnboxLea.Proto) extends FloatingNodeWithFixedArgs(proto) with ControlledNode {
    def base = proto.base

    def value = arg(1)
  }

  object UnboxLea {
    case class Proto private[UnboxLea](base: SignatureType)
      extends FixedArgs[UnboxLea](ControlType, ValueType.fromSig(SignatureType.Box(base)))(ValueType.fromSig(base, instantiateRich = true)) {
      assert(base.isRecord)

      def newInstance() = new UnboxLea(this)
    }

    def proto(base: SignatureType) = Prototype.intern(Proto(base))
    def apply(base: SignatureType)(arg: Node) = proto(base)(arg)
  }

  class SpawnFuture private(proto: SpawnFuture.Proto) extends NodeWithFixedArgs(proto) with SpinalMemoryNode with NotProducesValue with CanThrow {
    def retType = proto.retType

    def future = arg(2)
  }

  object SpawnFuture {
    case class Proto private[SpawnFuture](retType: SignatureType)
      extends FixedArgs[SpawnFuture](ControlType, MemoryType, TRefType)(VoidType)
        with ControlMemoryTagged[SpawnFuture] {

      def newInstance() = new SpawnFuture(this)
    }

    def proto(retType: SignatureType) = Prototype.intern(Proto(retType))
    def apply(retType: SignatureType)(future: Node) = proto(retType)(future)
  }

  class SpawnClosure private(proto: SpawnClosure.Proto) extends NodeWithFixedArgs(proto) with SpinalMemoryNode with NotProducesValue with CanThrow {
    def closureType = proto.closureType

    def closure = arg(2)
  }

  object SpawnClosure {
    case class Proto private[SpawnClosure](closureType: SignatureType)
      extends FixedArgs[SpawnClosure](ControlType, MemoryType, TRefType)(VoidType)
        with ControlMemoryTagged[SpawnClosure] {

      def newInstance() = new SpawnClosure(this)
    }

    def proto(closureType: SignatureType) = Prototype.intern(Proto(closureType))
    def apply(closureType: SignatureType)(closure: Node) = proto(closureType)(closure)
  }

  class EnumCast private(proto: EnumCast.Proto) extends FloatingNodeWithFixedArgs(proto) {
    def enumType = proto.enumType
    def base = arg(0)
  }

  object EnumCast {
    case class Proto private[EnumCast](enumType: SignatureType)
      extends FixedArgs[EnumCast](ValueType.fromSig(enumType))(ValueType.fromSig(enumType)) {
      require(
        enumType.isTraceableReference || enumType.isInstanceOf[SignatureType.OptionLikeEnum] ||
          enumType.isInstanceOf[SignatureType.PackedTuple],
        s"unexpected enum type $enumType"
      )

      def newInstance() = new EnumCast(this)
    }

    def proto(enumType: SignatureType) = Prototype.intern(Proto(enumType))
    def apply(enumType: SignatureType)(base: Node): Node = proto(enumType)(base)
  }

  class OptionTagGeneric private(proto: OptionTagGeneric.Proto) extends FloatingNodeWithFixedArgs(proto) with ControlledNode with HasInMemory {
    def optionType = proto.optionType

    def baseTypeInfo = arg(2)
    def value = arg(3)
  }

  object OptionTagGeneric {
    case class Proto private[OptionTagGeneric](optionType: SignatureType.OptionLikeEnum)
      extends FixedArgs[OptionTagGeneric](ControlType, MemoryType, AddrType, ValueType.fromSig(SignatureType.Box(optionType)))(IntType) {
      assert(optionType.someType.isTypeVariable, optionType)

      def newInstance() = new OptionTagGeneric(this)
    }

    def proto(optionType: SignatureType.OptionLikeEnum) = Prototype.intern(Proto(optionType))
    def apply(optionType: SignatureType.OptionLikeEnum)(baseTypeInfo: Node, arg: Node) = proto(optionType)(baseTypeInfo, arg)
  }

  class OptionPayloadGeneric private(proto: OptionPayloadGeneric.Proto) extends NodeWithFixedArgs(proto) with SpinalMemoryNode with ProducesValue with CanThrow {
    def optionType = proto.optionType

    def baseTypeInfo = arg(2)
    def optionTypeInfo = arg(3)
    def value = arg(4)
  }

  object OptionPayloadGeneric {
    case class Proto private[OptionPayloadGeneric](optionType: SignatureType.OptionLikeEnum)
      extends FixedArgs[OptionPayloadGeneric](ControlType, MemoryType, AddrType, AddrType, ValueType.fromSig(SignatureType.Box(optionType)))(TRefType)
        with ControlMemoryValueTagged[OptionPayloadGeneric] {
      assert(optionType.someType.isTypeVariable, optionType)

      def newInstance() = new OptionPayloadGeneric(this)
    }

    def proto(optionType: SignatureType.OptionLikeEnum) = Prototype.intern(Proto(optionType))
    def apply(optionType: SignatureType.OptionLikeEnum)(baseTypeInfo: Node, optionTypeInfo: Node, arg: Node) =
      proto(optionType)(baseTypeInfo, optionTypeInfo, arg)
  }

  class NewNoneOptionGeneric private(proto: NewNoneOptionGeneric.Proto) extends NodeWithFixedArgs(proto) with SpinalMemoryNode with ProducesValue with CanThrow {
    def optionType = proto.optionType

    def baseTypeInfo = arg(2)
    def optionTypeInfo = arg(3)
  }

  object NewNoneOptionGeneric {
    case class Proto private[NewNoneOptionGeneric](optionType: SignatureType.OptionLikeEnum)
      extends FixedArgs[NewNoneOptionGeneric](ControlType, MemoryType, AddrType, AddrType)(TRefType)
        with ControlMemoryValueTagged[NewNoneOptionGeneric] {
      assert(optionType.someType.isVariableSizeType, optionType)

      def newInstance() = new NewNoneOptionGeneric(this)
    }

    def proto(optionType: SignatureType.OptionLikeEnum) = Prototype.intern(Proto(optionType))
    def apply(optionType: SignatureType.OptionLikeEnum)(baseTypeInfo: Node, optionTypeInfo: Node) =
      proto(optionType)(baseTypeInfo, optionTypeInfo)
  }

  class NewSomeOptionGeneric private(proto: NewSomeOptionGeneric.Proto) extends NodeWithFixedArgs(proto) with SpinalMemoryNode with ProducesValue with CanThrow {
    def optionType = proto.optionType

    def baseTypeInfo = arg(2)
    def optionTypeInfo = arg(3)
    def value = arg(4)
  }

  object NewSomeOptionGeneric {
    case class Proto private[NewSomeOptionGeneric](optionType: SignatureType.OptionLikeEnum)
      extends FixedArgs[NewSomeOptionGeneric](ControlType, MemoryType, AddrType, AddrType, TRefType)(TRefType)
        with ControlMemoryValueTagged[NewSomeOptionGeneric] {
      assert(optionType.someType.isVariableSizeType, optionType)

      def newInstance() = new NewSomeOptionGeneric(this)
    }

    def proto(optionType: SignatureType.OptionLikeEnum) = Prototype.intern(Proto(optionType))
    def apply(optionType: SignatureType.OptionLikeEnum)(baseTypeInfo: Node, optionTypeInfo: Node, arg: Node) =
      proto(optionType)(baseTypeInfo, optionTypeInfo, arg)
  }

  // TODO: actually use this node in call, instead of simply relying on their relative positioning
  class SaveCallRefTypeInfo private extends NodeWithFixedArgs(SaveCallRefTypeInfo) with SpinalMemoryNode with ProducesValue with Transfer {
    def transferArgIdx = 2
  }

  object SaveCallRefTypeInfo extends FixedArgs[SaveCallRefTypeInfo](ControlType, MemoryType, AddrType)(AddrType)
    with ControlMemoryValueTagged[SaveCallRefTypeInfo] {

    def newInstance() = new SaveCallRefTypeInfo
  }

  class AssignGeneric private(proto: AssignGeneric.Proto) extends NodeWithFixedArgs(proto) with SpinalMemoryNode with NotProducesValue with CanThrow {
    def base = proto.base

    def baseTypeInfo = arg(2)
    def dst = arg(3)
    def src = arg(4)
  }

  object AssignGeneric {
    case class Proto private[AssignGeneric](base: SignatureType)
      extends FixedArgs[AssignGeneric](ControlType, MemoryType, AddrType, TRefType, TRefType)(VoidType)
        with ControlMemoryTagged[AssignGeneric] {
      assert(base.isVariableSizeType, base)

      def newInstance() = new AssignGeneric(this)
    }

    def proto(base: SignatureType) = Prototype.intern(Proto(base))
    def apply(base: SignatureType)(baseTypeInfo: Node, dst: Node, src: Node) =
      proto(base)(baseTypeInfo, dst, src)
  }

  class InstanceOfGeneric private(proto: InstanceOfGeneric.Proto) extends FloatingNodeWithFixedArgs(proto) {
    def targetType = proto.targetType

    def obj = arg(0)
    def targetTypeInfo = arg(1)
  }

  object InstanceOfGeneric {
    case class Proto private[InstanceOfGeneric](targetType: SignatureType)
      extends FixedArgs[InstanceOfGeneric](ValueType(targetType), AddrType)(IntType) {
      assert(targetType.containsTypeVariables, targetType)

      def newInstance() = new InstanceOfGeneric(this)
    }

    def proto(targetType: SignatureType) = Prototype.intern(Proto(targetType))
    def apply(targetType: SignatureType)(targetTypeInfo: Node, obj: Node) =
      proto(targetType)(targetTypeInfo, obj)
  }

  class Abs private(proto: Abs.Proto) extends NodeWithFixedArgs(proto) with SpinalMemoryNode with ProducesValue {
    def value = arg(2)
  }

  object Abs {
    case class Proto private[Abs](keyType: Type)
      extends FixedArgs[Abs](ControlType, MemoryType, keyType)(keyType) with ControlMemoryValueTagged[Abs] {
      require(keyType.isNumericType)

      def newInstance() = new Abs(this)
    }

    def proto(keyType: Type) = Prototype.intern(Proto(keyType))
    def apply(x: Node): Node = proto(x.tpe)(x)
  }

  class ArrayBuiltInCopyTo private(proto: ArrayBuiltInCopyTo.Proto) extends NodeWithFixedArgs(proto) with SpinalMemoryNode with NotProducesValue {
    def arrayType = proto.arrayType

    def src = arg(2)
    def dst = arg(3)
    def srcStart = arg(4)
    def dstStart = arg(5)
    def len = arg(6)

    override def canThrow = arrayType.getArrayElemType.isVariableSizeType
  }

  object ArrayBuiltInCopyTo {
    case class Proto private[ArrayBuiltInCopyTo](arrayType: SignatureType)
      extends FixedArgs[ArrayBuiltInCopyTo](ControlType, MemoryType, TRefType, TRefType, LongType, LongType, LongType)(VoidType) with ControlMemoryTagged[ArrayBuiltInCopyTo] {
      require(arrayType.isCangjieArray)

      def newInstance() = new ArrayBuiltInCopyTo(this)
    }

    def proto(arrayType: SignatureType) = Prototype.intern(Proto(arrayType))
    def apply(arrayType: SignatureType)(src: Node, dst: Node, srcStart: Node, dstStart: Node, len: Node): Node =
      proto(arrayType)(src, dst, srcStart, dstStart, len)
  }

  /** First differing byte in two 32-byte raw array blocks, or 32 if equal. */
  class VectorCompare32 private extends NodeWithFixedArgs(VectorCompare32) with SpinalMemoryNode with ProducesValue {
    def array1 = arg(2)
    def offset1 = arg(3)
    def array2 = arg(4)
    def offset2 = arg(5)
  }

  object VectorCompare32 extends FixedArgs[VectorCompare32](ControlType, MemoryType, TRefType, LongType, TRefType, LongType)(LongType)
    with ControlMemoryValueTagged[VectorCompare32] {
    def newInstance() = new VectorCompare32
  }

  /** First matching byte in a 32-byte raw array block, or 32 if absent. */
  class VectorIndexByte32 private extends NodeWithFixedArgs(VectorIndexByte32) with SpinalMemoryNode with ProducesValue {
    def array = arg(2)
    def offset = arg(3)
    def target = arg(4)
  }

  object VectorIndexByte32 extends FixedArgs[VectorIndexByte32](ControlType, MemoryType, TRefType, LongType, IntType)(LongType)
    with ControlMemoryValueTagged[VectorIndexByte32] {
    def newInstance() = new VectorIndexByte32
  }

  object AtomicOps {

    private def irType(field: CangjieFieldReference): Type = {
      field.fieldType match {
        case t: SignatureType.OptionLikeEnum if t.someType.isTypeVariable => TRefType
        case t: SignatureType.TypeVariable => TRefType
        case _ => ValueType(field.fieldType)
      }
    }

    sealed trait AtomicNode extends SpinalMemoryNode {
      def field: CangjieFieldReference
      final def fieldType: AsmType = field.fieldType.toAsm
      def obj: Node = arg(2)
    }

    class Load private(proto: Load.Proto) extends NodeWithFixedArgs(proto) with ProducesValue with AtomicNode {
      def accessType: AsmType = field.fieldType.toAsm
      def field: CangjieFieldReference = proto.field
    }

    object Load {
      case class Proto private[Load](obj: Type, field: CangjieFieldReference)
        extends FixedArgs[Load](ControlType, MemoryType, obj)(irType(field)) with ControlMemoryValueTagged[Load] {

        def newInstance() = new Load(this)
      }

      def proto(obj: Type, field: CangjieFieldReference) = Prototype.intern(Proto(obj, field))
      def apply(objType: Type, field: CangjieFieldReference)(obj: Node) = proto(objType, field)(obj)
    }

    class Store private(proto: Store.Proto) extends NodeWithFixedArgs(proto) with NotProducesValue with AtomicNode {
      def field: CangjieFieldReference = proto.field
      def value: Node = arg(3)
    }

    object Store {
      case class Proto private[Store](obj: Type, field: CangjieFieldReference)
        extends FixedArgs[Store](ControlType, MemoryType, obj, irType(field))(ControlType) with ControlMemoryTagged[Store] {

        def newInstance() = new Store(this)
      }

      def proto(obj: Type, field: CangjieFieldReference) = Prototype.intern(Proto(obj, field))
      def apply(objType: Type, field: CangjieFieldReference)(obj: Node, value: Node) = proto(objType, field)(obj, value)
    }

    class CAS private(proto: CAS.Proto) extends NodeWithFixedArgs(proto) with ProducesValue with AtomicNode {
      def field: CangjieFieldReference = proto.field
      def compareValue: Node = arg(3)
      def swapValue: Node = arg(4)
    }

    object CAS {
      case class Proto private[CAS](obj: Type, field: CangjieFieldReference)
        extends FixedArgs[CAS](ControlType, MemoryType, obj, irType(field), irType(field))(ValueType(SignatureType.Boolean))
          with ControlMemoryValueTagged[CAS] {

        def newInstance() = new CAS(this)
      }

      def proto(obj: Type, field: CangjieFieldReference) = Prototype.intern(Proto(obj, field))
      def apply(objType: Type, field: CangjieFieldReference)(obj: Node, compareVal: Node, swapVal: Node) =
        proto(objType, field)(obj, compareVal, swapVal)
    }

    class Simple private(proto: Simple.Proto) extends NodeWithFixedArgs(proto) with ProducesValue with AtomicNode {
      def field: CangjieFieldReference = proto.field
      def value: Node = arg(3)
      def kind: Simple.Kind = proto.kind
    }

    object Simple {
      enum Kind {
        case SWAP, FETCH_ADD, FETCH_SUB, FETCH_AND, FETCH_OR, FETCH_XOR
      }

      case class Proto private[Simple](kind: Kind, obj: Type, field: CangjieFieldReference)
        extends FixedArgs[Simple](ControlType, MemoryType, obj, irType(field))(irType(field))
          with ControlMemoryValueTagged[Simple] {
        def newInstance() = new Simple(this)
      }

      def proto(kind: Kind, obj: Type, field: CangjieFieldReference): Proto = Proto(kind, obj, field)

      def swap    (objType: Type, field: CangjieFieldReference)(obj: Node, value: Node) = proto(Kind.SWAP,      objType, field)(obj, value)
      def fetchAdd(objType: Type, field: CangjieFieldReference)(obj: Node, value: Node) = proto(Kind.FETCH_ADD, objType, field)(obj, value)
      def fetchSub(objType: Type, field: CangjieFieldReference)(obj: Node, value: Node) = proto(Kind.FETCH_SUB, objType, field)(obj, value)
      def fetchAnd(objType: Type, field: CangjieFieldReference)(obj: Node, value: Node) = proto(Kind.FETCH_AND, objType, field)(obj, value)
      def fetchOr (objType: Type, field: CangjieFieldReference)(obj: Node, value: Node) = proto(Kind.FETCH_OR,  objType, field)(obj, value)
      def fetchXor(objType: Type, field: CangjieFieldReference)(obj: Node, value: Node) = proto(Kind.FETCH_XOR, objType, field)(obj, value)
    }
  }

  class NewGeneric private(proto: NewGeneric.Proto) extends NodeWithFixedArgs(proto) with SpinalMemoryNode with ProducesValue with CanThrow {
    def allocType = proto.allocType

    def allocTypeInfo = arg(2)
  }

  object NewGeneric {
    case class Proto private[NewGeneric](allocType: SignatureType)
      extends FixedArgs[NewGeneric](ControlType, MemoryType, AddrType)(TRefType)
      with ControlMemoryValueTagged[NewGeneric] {
      assert(allocType.containsTypeVariables || allocType.isCangjieLambda)

      def newInstance() = new NewGeneric(this)
    }

    def proto(allocType: SignatureType) = Prototype.intern(Proto(allocType))
    def apply(allocType: SignatureType)(allocTypeInfo: Node) = proto(allocType)(allocTypeInfo)
  }

  class NewArrayGeneric private(proto: NewArrayGeneric.GenericProto)
    extends NodeWithFixedArgs(proto) with AnyNew with CanThrow {
    override def allocType: SignatureType = proto.allocType

    def allocTypeInfo: Node = arg(2)
    def length: Node = arg(3)
  }

  object NewArrayGeneric {
    case class GenericProto private[NewArrayGeneric](allocType: SignatureType)
      extends FixedArgs[NewArrayGeneric](ControlType, MemoryType, AddrType, TypedArrayOperation.lenType(allocType))(TRefType)
        with ControlMemoryValueTagged[NewArrayGeneric] {
      require(allocType.isCangjieArray)

      def newInstance(): NewArrayGeneric = new NewArrayGeneric(this)
    }

    def apply(allocType: SignatureType) = Prototype.intern(GenericProto(allocType))
  }

  /** Factory for cangjie intrinsics that should be generated as call to some runtime function.
   *
   * To add a new intrinsic, add its runtime symbol to `CJIntrinsicType` and a factory with its call signature.
   *
   * The signature is the source one. Hidden ABI parameters are derived from `ABI.Description`.
   */
  object CJIntrinsic {
    import SignatureType.*

    private def intrinsic(intrinsic: CJIntrinsicType, signature: MethodSignature,
                          desc: ABI.Description = ABI.Description())(args: Node*) = {
      val (abiSig, specialParams) = ABI.makeABISignature(signature, desc)
      val mt = MethodType(abiSig, specialParams)
      val mr = new MethodReference(mt, STATIC)
      val target = CJIntrinsicTarget(intrinsic)()
      Call(mr)(target +: args: _*)
    }

    /** `extern "C" void* MCC_AcquireRawData(const ArrayRef array, bool* isCopy)`
     * {{{
     * // Return the raw pointer of input array object, isCopy records whether memory copy occurs.
     * // If GC is running, try to copy the payload of array and return the copy data pointer, isCopy set true
     * // If copy failed, just return the content pointer of real array, isCopy set false,
     * // but can't return until GC finish current work.
     * }}}
     */
    def acquireRawData(arrayElemType: SignatureType)(array: Node, isCopy: Node): Node = {
      val signature = MethodSignature(CangjieArray(arrayElemType), CPointer(AddrUInt))(CPointer(arrayElemType))
      intrinsic(CJIntrinsicType.AcquireRawData, signature)(array, isCopy)
    }

    /** `extern "C" void MCC_ReleaseRawData(ArrayRef array, void* rawPtr)`
     * {{{
     * // Release the raw pointer
     * }}}
     */
    def releaseRawData(elemType: SignatureType)(array: Node, cpointer: Node): Node = {
      val signature = MethodSignature(CangjieArray(elemType), CPointer(elemType))(SignatureType.Void)
      intrinsic(CJIntrinsicType.ReleaseRawData, signature)(array, cpointer)
    }

    def exclusiveScope(executorType: SignatureType, closureType: SignatureType)(executor: Node, closure: Node): Node = {
      val signature = MethodSignature(executorType, closureType)(SignatureType.Void)
      intrinsic(CJIntrinsicType.ExclusiveScope, signature)(executor, closure)
    }

    /** `extern "C" ArrayRef CJ_MCC_FillInStackTrace(const TypeInfo* arrayInfo, const ArrayRef exceptionMessage)`
     * {{{
     * // Record lite frame infos of the current stack and return them as a fresh array whose
     * // TypeInfo is `arrayInfo`. Each frame contains three 64-bit words: pc, startpc, and funcDesc.
     * // The array is allocated by the runtime itself, hence `arrayInfo` instead of an array.
     * }}}
     */
    def fillInStackTrace(arrayType: SignatureType.CangjieArray)(arrayInfo: Node, msgArray: Node): Node = {
      intrinsic(CJIntrinsicType.FillInStackTrace,
        MethodSignature(CPointer(AddrUInt), CangjieArray(UInt8))(arrayType))(arrayInfo, msgArray)
    }

    /** `extern "C" StackTraceData CJ_MCC_DecodeStackTrace(uint64_t ip, uint64_t pc, uint64_t funcDesc, const TypeInfo* charArray)`
     * {{{
     * // Decode one recorded frame into a `StackTraceData` record. The record is returned
     * // through the hidden `RetByVal` pointer derived by `ABI.makeABISignature`.
     * // Character arrays of the decoded names are allocated with `charArray` as their TypeInfo.
     * }}}
     */
    def decodeStackTrace(recordType: SignatureType)(sret: Node, ip: Node, pc: Node, funcDesc: Node, charArrayInfo: Node): Node = {
      intrinsic(CJIntrinsicType.DecodeStackTrace,
        MethodSignature(UInt64, UInt64, UInt64, CPointer(AddrUInt))(recordType))(
        sret, ip, pc, funcDesc, charArrayInfo)
    }

    /** `extern "C" void CJ_MCC_FutureInit(void* ptr)`
     * {{{
     * // Initialize the runtime-side synchronization storage of the future: completion flag,
     * // waitqueue and spin lock. The storage belongs to the runtime, not the CHIR fields.
     * // Unit.Type is empty there, so use Void to avoid adding a hidden Unit sret.
     * }}}
     */
    def futureInit(futureType: SignatureType)(future: Node): Node = {
      intrinsic(CJIntrinsicType.FutureInit, MethodSignature(futureType)(SignatureType.Void))(future)
    }

    /** `extern "C" bool CJ_MCC_FutureIsComplete(const void* ptr)`
     * {{{
     * // Load the completion flag of the future.
     * }}}
     */
    def futureIsComplete(futureType: SignatureType)(future: Node): Node = {
      intrinsic(CJIntrinsicType.FutureIsComplete, MethodSignature(futureType)(Boolean))(future)
    }

    /** `extern "C" void CJ_MCC_FutureWait(const void* ptr, int64_t timeout)`
     * {{{
     * // Block the current thread on the future waitqueue until the future completes
     * // or the nanosecond timeout expires.
     * }}}
     */
    def futureWait(futureType: SignatureType)(future: Node, timeout: Node): Node = {
      intrinsic(CJIntrinsicType.FutureWait, MethodSignature(futureType, Int64)(SignatureType.Void))(future, timeout)
    }

    /** `extern "C" void CJ_MCC_FutureNotifyAll(void* ptr)`
     * {{{
     * // Wake all threads waiting on the future waitqueue.
     * }}}
     */
    def futureNotifyAll(futureType: SignatureType)(future: Node): Node = {
      intrinsic(CJIntrinsicType.FutureNotifyAll, MethodSignature(futureType)(SignatureType.Void))(future)
    }

    /** `extern "C" int CJ_MCC_MutexInit(void* ptr)`
     * {{{
     * // Initialize the semaphore backing the mutex and return the raw
     * // creation status: 0 on success, an error code otherwise. std.sync
     * // declares the result as Bool and throws on true, so the polarity
     * // is inverted: success is observed as false, failure as true.
     * }}}
     */
    def mutexInit(mutexType: SignatureType)(mutex: Node): Node = {
      intrinsic(CJIntrinsicType.MutexInit, MethodSignature(mutexType)(Boolean))(mutex)
    }

    /** `extern "C" void CJ_MCC_MutexLock(void* ptr)`
     * {{{
     * // Lock the mutex. Native LLVM emits an inline fast path and forwards
     * // only the contended case to CJ_MCC_MutexLockSlowPath; CBC emits no
     * // fast path, so the full exported CJ_MCC_MutexLock is used, which
     * // includes the fast-path handling itself.
     * }}}
     */
    def mutexLock(mutexType: SignatureType)(mutex: Node): Node = {
      intrinsic(CJIntrinsicType.MutexLock, MethodSignature(mutexType)(SignatureType.Void))(mutex)
    }

    /** `extern "C" bool CJ_MCC_MutexTryLock(void* ptr)`
     * {{{
     * // Try to lock the mutex without blocking and report whether it succeeded.
     * }}}
     */
    def mutexTryLock(mutexType: SignatureType)(mutex: Node): Node = {
      intrinsic(CJIntrinsicType.MutexTryLock, MethodSignature(mutexType)(Boolean))(mutex)
    }

    /** `extern "C" bool CJ_MCC_MutexCheckStatus(const void* ptr)`
     * {{{
     * // Report whether the mutex is currently held by the calling thread.
     * // std.sync checks it before unlock/wait/notify and throws
     * // IllegalSynchronizationStateException when it is false.
     * }}}
     */
    def mutexCheckStatus(mutexType: SignatureType)(mutex: Node): Node = {
      intrinsic(CJIntrinsicType.MutexCheckStatus, MethodSignature(mutexType)(Boolean))(mutex)
    }

    /** `extern "C" void CJ_MCC_MutexUnlock(void* ptr)`
     * {{{
     * // Unlock the mutex and wake a waiter, if any.
     * }}}
     */
    def mutexUnlock(mutexType: SignatureType)(mutex: Node): Node = {
      intrinsic(CJIntrinsicType.MutexUnlock, MethodSignature(mutexType)(SignatureType.Void))(mutex)
    }

    /** `extern "C" int CJ_MCC_WaitQueueForMonitorInit(void* ptr)`
     * {{{
     * // Initialize the runtime-side waitqueue of the monitor; the exported
     * // prototype returns the creation status as int: 0 on success. The
     * // result is observed as Bool with inverted polarity (failure is true).
     * // Uses the monitor-specific initializer, distinct from
     * // CJ_MCC_WaitQueueInit used for MultiConditionMonitor conditions.
     * }}}
     */
    def monitorInit(monitorType: SignatureType)(monitor: Node): Node = {
      intrinsic(CJIntrinsicType.MonitorInit, MethodSignature(monitorType)(Boolean))(monitor)
    }

    /** `extern "C" int CJ_MCC_WaitQueueInit(void* ptr)`
     * {{{
     * // Initialize the runtime-side waitqueue storage; the exported
     * // prototype returns the creation status as int: 0 on success. The
     * // result is observed as Bool with inverted polarity (failure is true).
     * }}}
     */
    def waitQueueInit(waitQueueType: SignatureType)(waitQueue: Node): Node = {
      intrinsic(CJIntrinsicType.WaitQueueInit, MethodSignature(waitQueueType)(Boolean))(waitQueue)
    }

    /** `extern "C" bool CJ_MCC_MonitorWait(const void* ptr, int64_t timeout)`
     * {{{
     * // Release the monitor and block the current thread on its waitqueue
     * // until notified or the nanosecond timeout expires; the Bool result is
     * // the runtime wait outcome.
     * // Moitior* retains the CHIR enum's spelling.
     * }}}
     */
    def monitorWait(monitorType: SignatureType)(monitor: Node, timeout: Node): Node = {
      intrinsic(CJIntrinsicType.MonitorWait, MethodSignature(monitorType, Int64)(Boolean))(monitor, timeout)
    }

    /** `extern "C" void CJ_MCC_MonitorNotify(void* ptr)`
     * {{{
     * // Wake one thread waiting on the monitor waitqueue.
     * }}}
     */
    def monitorNotify(monitorType: SignatureType)(monitor: Node): Node = {
      intrinsic(CJIntrinsicType.MonitorNotify, MethodSignature(monitorType)(SignatureType.Void))(monitor)
    }

    /** `extern "C" void CJ_MCC_MonitorNotifyAll(void* ptr)`
     * {{{
     * // Wake all threads waiting on the monitor waitqueue.
     * }}}
     */
    def monitorNotifyAll(monitorType: SignatureType)(monitor: Node): Node = {
      intrinsic(CJIntrinsicType.MonitorNotifyAll, MethodSignature(monitorType)(SignatureType.Void))(monitor)
    }

    /** `extern "C" bool CJ_MCC_MultiConditionMonitorWait(const void* ptr, void* waitQueue, int64_t timeout)`
     * {{{
     * // Release the monitor and block the current thread on the waitqueue of
     * // the given condition until notified or the nanosecond timeout expires.
     * // The waitqueue reference is extracted by the std.sync body; the
     * // intrinsic receives it directly, not the ConditionID record.
     * }}}
     */
    def multiConditionWait(monitorType: SignatureType, waitQueueType: SignatureType)(monitor: Node, waitQueue: Node, timeout: Node): Node = {
      intrinsic(CJIntrinsicType.MultiConditionWait, MethodSignature(monitorType, waitQueueType, Int64)(Boolean))(monitor, waitQueue, timeout)
    }

    /** `extern "C" void CJ_MCC_MultiConditionMonitorNotify(void* ptr, const void* waitQueue)`
     * {{{
     * // Wake one thread waiting on the condition waitqueue.
     * }}}
     */
    def multiConditionNotify(monitorType: SignatureType, waitQueueType: SignatureType)(monitor: Node, waitQueue: Node): Node = {
      intrinsic(CJIntrinsicType.MultiConditionNotify, MethodSignature(monitorType, waitQueueType)(SignatureType.Void))(monitor, waitQueue)
    }

    /** `extern "C" void CJ_MCC_MultiConditionMonitorNotifyAll(void* ptr, const void* waitQueue)`
     * {{{
     * // Wake all threads waiting on the condition waitqueue.
     * }}}
     */
    def multiConditionNotifyAll(monitorType: SignatureType, waitQueueType: SignatureType)(monitor: Node, waitQueue: Node): Node = {
      intrinsic(CJIntrinsicType.MultiConditionNotifyAll, MethodSignature(monitorType, waitQueueType)(SignatureType.Void))(monitor, waitQueue)
    }

    /** `extern "C" void CJ_MRT_Sleep(int64_t ns)`
     * {{{
     * // Sleep the current thread for ns nanoseconds; non-positive ns just yields.
     * }}}
     */
    def sleep(timeout: Node): Node = {
      intrinsic(CJIntrinsicType.Sleep, MethodSignature(Int64)(SignatureType.Void))(timeout)
    }

    /** `extern "C" void CJ_MCC_SetCurrentCJThreadObject(void* ptr)`
     * {{{
     * // Attach the std.core Thread object to the current runtime thread.
     * }}}
     */
    def setThreadObject(threadType: SignatureType)(thread: Node): Node = {
      intrinsic(CJIntrinsicType.SetThreadObject, MethodSignature(threadType)(SignatureType.Void))(thread)
    }

    /** `extern "C" bool CJ_MCC_IsThreadObjectInited()`
     * {{{
     * // Whether the current runtime thread has a std.core Thread object attached.
     * }}}
     */
    def isThreadObjectInited(): Node = {
      intrinsic(CJIntrinsicType.IsThreadObjectInited, MethodSignature()(Boolean))()
    }

    /** `extern "C" void* CJ_MCC_GetCurrentCJThreadObject()`
     * {{{
     * // Return the std.core Thread object attached to the current runtime thread.
     * }}}
     */
    def getThreadObject(threadType: SignatureType)(): Node = {
      intrinsic(CJIntrinsicType.GetThreadObject, MethodSignature()(threadType))()
    }

    /** `extern "C" ArrayRef CJ_MCC_GetAllThreadSnapshot(const TypeInfo* arraySnapshot, const TypeInfo* arrayStackTrace, const TypeInfo* charArray)`
     * {{{
     * // Stop the world, unwind every running thread and return a fresh ArrayRef of
     * // ThreadSnapshotInfo records allocated with arraySnapshot. Each record's stack trace
     * // is decoded into StackTraceData allocated with arrayStackTrace, name characters
     * // are allocated with charArray.
     * }}}
     */
    def dumpAllThreadsInfo(arrayType: CangjieArray)(arraySnapshot: Node, arrayStackTrace: Node, charArray: Node): Node = {
      intrinsic(CJIntrinsicType.DumpAllThreadsInfo,
        MethodSignature(CPointer(AddrUInt), CPointer(AddrUInt), CPointer(AddrUInt))(arrayType))(
        arraySnapshot, arrayStackTrace, charArray)
    }

    /** `extern "C" ThreadSnapshot CJ_MCC_GetCurrentThreadSnapshot(const TypeInfo* arrayStackTrace, const TypeInfo* charArray)`
     * {{{
     * // Snapshot of the current thread: stack frames decoded into StackTraceData allocated
     * // with arrayStackTrace, name characters allocated with charArray.
     * // Like decodeStackTrace, the record result is passed through the ABI's hidden sret.
     * }}}
     */
    def dumpCurrentThreadInfo(recordType: SignatureType)(sret: Node, arrayStackTrace: Node, charArray: Node): Node = {
      intrinsic(CJIntrinsicType.DumpCurrentThreadInfo,
        MethodSignature(CPointer(AddrUInt), CPointer(AddrUInt))(recordType))(
        sret, arrayStackTrace, charArray)
    }

    /** `extern "C" size_t CJ_MCC_GetCJThreadNumber()`
     * Return the number of Cangjie threads in all scheduler states.
     */
    def getThreadNumber(): Node = {
      intrinsic(CJIntrinsicType.GetThreadNumber, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" size_t CJ_MCC_GetBlockingCJThreadNumber()`
     * Return the number of blocked Cangjie threads.
     */
    def getBlockingThreadNumber(): Node = {
      intrinsic(CJIntrinsicType.GetBlockingThreadNumber, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" size_t CJ_MCC_GetNativeThreadNumber()`
     * Return the number of running scheduler OS threads.
     */
    def getNativeThreadNumber(): Node = {
      intrinsic(CJIntrinsicType.GetNativeThreadNumber, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" size_t CJ_MCC_GetMaxHeapSize()`
     * Return the maximum heap capacity in bytes.
     */
    def getMaxHeapSize(): Node = {
      intrinsic(CJIntrinsicType.GetMaxHeapSize, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" size_t CJ_MCC_GetAllocatedHeapSize()`
     * Return the currently allocated heap size in bytes.
     */
    def getAllocateHeapSize(): Node = {
      intrinsic(CJIntrinsicType.GetAllocateHeapSize, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" ssize_t CJ_MCC_GetRealHeapSize()`
     * Return physical heap memory usage, or a negative error code. std.runtime
     * declares UIntNative and casts back to Int64 to inspect those error codes.
     */
    def getRealHeapSize(): Node = {
      intrinsic(CJIntrinsicType.GetRealHeapSize, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" size_t CJ_MCC_GetGCCount()`
     * Return the cumulative collection count.
     */
    def getGCCount(): Node = {
      intrinsic(CJIntrinsicType.GetGCCount, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" uint64_t CJ_MCC_GetGCTimeUs()`
     * Return cumulative collection time in microseconds; std.runtime exposes Int64.
     */
    def getGCTimeUs(): Node = {
      intrinsic(CJIntrinsicType.GetGCTimeUs, MethodSignature()(Int64))()
    }

    /** `extern "C" size_t CJ_MCC_GetGCFreedSize()`
     * Return the cumulative number of bytes reclaimed by GC.
     */
    def getGCFreedSize(): Node = {
      intrinsic(CJIntrinsicType.GetGCFreedSize, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" void CJ_MCC_SetGCThreshold(uint64_t threshold)`
     * Set the user-specified reference GC threshold. Use Void, not a Unit sret.
     */
    def setGCThreshold(threshold: Node): Node = {
      intrinsic(CJIntrinsicType.SetGCThreshold, MethodSignature(UInt64)(SignatureType.Void))(threshold)
    }

    /** `extern "C" void CJ_MCC_InvokeGC(bool sync)`
     * Request a collection; heavy=true waits for completion, false requests it
     * asynchronously. The exported entry saves callee-saved registers before
     * calling MCC_InvokeGCImpl. Use Void to avoid a hidden Unit sret.
     */
    def invokeGC(heavy: Node): Node = {
      intrinsic(CJIntrinsicType.InvokeGC, MethodSignature(Boolean)(SignatureType.Void))(heavy)
    }

    /** `extern "C" bool CJ_MCC_DumpCJHeapData(int fd)`
     * Dump the heap to a file descriptor and report success. The runtime
     * duplicates the descriptor, so ownership stays with the caller.
     */
    def dumpCjHeapData(fd: Node): Node = {
      intrinsic(CJIntrinsicType.DumpCjHeapData, MethodSignature(Int32)(Boolean))(fd)
    }

    /** `extern "C" bool MCC_StartCpuProfiling()` (exported as CJ_MCC_StartCpuProfiling).
     * Start sampling and report success; starting an active profiler fails.
     * The alias header says size_t, but the implementation and stdlib use Bool.
     */
    def startCjCPUProfiling(): Node = {
      intrinsic(CJIntrinsicType.StartCjCPUProfiling, MethodSignature()(Boolean))()
    }

    /** `extern "C" bool MCC_StopCpuProfiling(int fd)` (exported as CJ_MCC_StopCpuProfiling).
     * Stop sampling and write the profile to fd, reporting success as Bool.
     */
    def stopCjCPUProfiling(fd: Node): Node = {
      intrinsic(CJIntrinsicType.StopCjCPUProfiling, MethodSignature(Int32)(Boolean))(fd)
    }

    def unapply(call: Call): Option[CJIntrinsicType] = condOpt(call.target) {
      case intrinsicTarget: CJIntrinsicTarget => intrinsicTarget.target
    }
  }

  enum CJIntrinsicType(val name: String) {
    case AcquireRawData extends CJIntrinsicType("CJ_MCC_AcquireRawData")
    case ReleaseRawData extends CJIntrinsicType("CJ_MCC_ReleaseRawData")
    case ExclusiveScope extends CJIntrinsicType("CJ_MCC_ExclusiveScope")
    case FillInStackTrace extends CJIntrinsicType("CJ_MCC_FillInStackTrace")
    case DecodeStackTrace extends CJIntrinsicType("CJ_MCC_DecodeStackTrace")
    case FutureInit extends CJIntrinsicType("CJ_MCC_FutureInit")
    case FutureIsComplete extends CJIntrinsicType("CJ_MCC_FutureIsComplete")
    case FutureWait extends CJIntrinsicType("CJ_MCC_FutureWait")
    case FutureNotifyAll extends CJIntrinsicType("CJ_MCC_FutureNotifyAll")
    case MutexInit extends CJIntrinsicType("CJ_MCC_MutexInit")
    case MutexLock extends CJIntrinsicType("CJ_MCC_MutexLock")
    case MutexTryLock extends CJIntrinsicType("CJ_MCC_MutexTryLock")
    case MutexCheckStatus extends CJIntrinsicType("CJ_MCC_MutexCheckStatus")
    case MutexUnlock extends CJIntrinsicType("CJ_MCC_MutexUnlock")
    case MonitorInit extends CJIntrinsicType("CJ_MCC_WaitQueueForMonitorInit")
    case WaitQueueInit extends CJIntrinsicType("CJ_MCC_WaitQueueInit")
    case MonitorWait extends CJIntrinsicType("CJ_MCC_MonitorWait")
    case MonitorNotify extends CJIntrinsicType("CJ_MCC_MonitorNotify")
    case MonitorNotifyAll extends CJIntrinsicType("CJ_MCC_MonitorNotifyAll")
    case MultiConditionWait extends CJIntrinsicType("CJ_MCC_MultiConditionMonitorWait")
    case MultiConditionNotify extends CJIntrinsicType("CJ_MCC_MultiConditionMonitorNotify")
    case MultiConditionNotifyAll extends CJIntrinsicType("CJ_MCC_MultiConditionMonitorNotifyAll")
    case Sleep extends CJIntrinsicType("CJ_MRT_Sleep")
    case SetThreadObject extends CJIntrinsicType("CJ_MCC_SetCurrentCJThreadObject")
    case IsThreadObjectInited extends CJIntrinsicType("CJ_MCC_IsThreadObjectInited")
    case GetThreadObject extends CJIntrinsicType("CJ_MCC_GetCurrentCJThreadObject")
    case DumpAllThreadsInfo extends CJIntrinsicType("CJ_MCC_GetAllThreadSnapshot")
    case DumpCurrentThreadInfo extends CJIntrinsicType("CJ_MCC_GetCurrentThreadSnapshot")
    case GetThreadNumber extends CJIntrinsicType("CJ_MCC_GetCJThreadNumber")
    case GetBlockingThreadNumber extends CJIntrinsicType("CJ_MCC_GetBlockingCJThreadNumber")
    case GetNativeThreadNumber extends CJIntrinsicType("CJ_MCC_GetNativeThreadNumber")
    case GetMaxHeapSize extends CJIntrinsicType("CJ_MCC_GetMaxHeapSize")
    case GetAllocateHeapSize extends CJIntrinsicType("CJ_MCC_GetAllocatedHeapSize")
    case GetRealHeapSize extends CJIntrinsicType("CJ_MCC_GetRealHeapSize")
    case GetGCCount extends CJIntrinsicType("CJ_MCC_GetGCCount")
    case GetGCTimeUs extends CJIntrinsicType("CJ_MCC_GetGCTimeUs")
    case GetGCFreedSize extends CJIntrinsicType("CJ_MCC_GetGCFreedSize")
    case SetGCThreshold extends CJIntrinsicType("CJ_MCC_SetGCThreshold")
    case InvokeGC extends CJIntrinsicType("CJ_MCC_InvokeGC")
    case DumpCjHeapData extends CJIntrinsicType("CJ_MCC_DumpCJHeapData")
    case StartCjCPUProfiling extends CJIntrinsicType("CJ_MCC_StartCpuProfiling")
    case StopCjCPUProfiling extends CJIntrinsicType("CJ_MCC_StopCpuProfiling")
  }

  sealed trait CangjieReferenceNode extends FloatingNode {
    def refType: SignatureType
    def fieldType: SignatureType
    def maybeField: Option[Field]

    def isPlain: Boolean = this match {
      case _: FieldReferenceNode | _: ConstIndexFieldReference => true
      case _ => false
    }
  }

  sealed trait CangjieReferenceNodeGeneric extends CangjieReferenceNode {
    def refTypeInfo: Node
  }

  class FieldReferenceNode private(proto: FieldReferenceNode.Proto)
    extends FloatingNodeWithFixedArgs(proto) with CangjieReferenceNode {
    def field = proto.field

    def refType = field.refType
    def fieldType = field.fieldType
    def maybeField = field.field
  }

  object FieldReferenceNode {
    case class Proto private[FieldReferenceNode](field: CangjieFieldReference)
      extends FixedArgs[FieldReferenceNode]()(AddrIntType)
        with PrototypeStrictNodeClass[FieldReferenceNode, FieldReferenceNode] {

      def newInstance() = new FieldReferenceNode(this)
    }

    def proto(field: CangjieFieldReference) = Prototype.intern(Proto(field))
    def apply(field: CangjieFieldReference): FieldReferenceNode = proto(field)()
  }

  class ConstIndexFieldReference private(proto: ConstIndexFieldReference.Proto)
    extends FloatingNodeWithFixedArgs(proto) with CangjieReferenceNode with CompileTimeValue {
    def idx: Long = proto.idx

    def refType = proto.refType
    def fieldType = proto.fieldType
    def maybeField = None
  }

  object ConstIndexFieldReference {
    case class Proto private[ConstIndexFieldReference](idx: Long, refType: SignatureType, fieldType: SignatureType)
      extends FixedArgs[ConstIndexFieldReference]()(AddrIntType)
        with PrototypeStrictNodeClass[ConstIndexFieldReference, ConstIndexFieldReference] {
      require(checkConstIndexRefType(refType), refType)

      def newInstance() = new ConstIndexFieldReference(this)
    }

    def proto(idx: Long, refType: SignatureType, fieldType: SignatureType) = Prototype.intern(Proto(idx, refType, fieldType))
    def apply(idx: Long, refType: SignatureType, fieldType: SignatureType): ConstIndexFieldReference = proto(idx, refType, fieldType)()
  }

  class IndexFieldReference private(proto: IndexFieldReference.Proto)
    extends FloatingNodeWithFixedArgs(proto) with CangjieReferenceNode {
    def idx: Node = arg(0)

    def refType = proto.refType
    def fieldType = proto.fieldType
    def maybeField = None
  }

  object IndexFieldReference {
    case class Proto private[IndexFieldReference](refType: SignatureType, fieldType: SignatureType)
      extends FixedArgs[IndexFieldReference](AddrIntType)(AddrIntType)
        with PrototypeStrictNodeClass[IndexFieldReference, IndexFieldReference] {
      require(checkNonConstIndexRefType(refType), refType)

      def newInstance() = new IndexFieldReference(this)
    }

    def proto(refType: SignatureType, fieldType: SignatureType) = Prototype.intern(Proto(refType, fieldType))
    def apply(refType: SignatureType, fieldType: SignatureType)(idx: Node): IndexFieldReference = proto(refType, fieldType)(idx)
  }

  class FieldReferenceNodeGeneric private(proto: FieldReferenceNodeGeneric.Proto)
    extends FloatingNodeWithFixedArgs(proto) with CangjieReferenceNodeGeneric {
    def field = proto.field

    def refTypeInfo: Node = arg(0)

    def refType = field.refType
    def fieldType = field.fieldType
    def maybeField = field.field
  }

  object FieldReferenceNodeGeneric {
    case class Proto private[FieldReferenceNodeGeneric](field: CangjieFieldReference)
      extends FixedArgs[FieldReferenceNodeGeneric](AddrIntType)(AddrIntType)
        with PrototypeStrictNodeClass[FieldReferenceNodeGeneric, FieldReferenceNodeGeneric] {

      def newInstance() = new FieldReferenceNodeGeneric(this)
    }

    def proto(field: CangjieFieldReference) = Prototype.intern(Proto(field))
    def apply(field: CangjieFieldReference)(typeInfo: Node): FieldReferenceNodeGeneric = proto(field)(typeInfo)
  }

  class ConstIndexGeneric private(proto: ConstIndexGeneric.Proto)
    extends FloatingNodeWithFixedArgs(proto) with CangjieReferenceNodeGeneric {
    def idx: Long = proto.idx

    def refTypeInfo: Node = arg(0)

    def refType = proto.refType
    def fieldType = proto.fieldType
    def maybeField = None
  }

  object ConstIndexGeneric {
    case class Proto private[ConstIndexGeneric](idx: Long, refType: SignatureType, fieldType: SignatureType)
      extends FixedArgs[ConstIndexGeneric](AddrIntType)(AddrIntType)
        with PrototypeStrictNodeClass[ConstIndexGeneric, ConstIndexGeneric] {
      require(checkConstIndexRefType(refType), refType)

      def newInstance() = new ConstIndexGeneric(this)
    }

    def proto(idx: Long, refType: SignatureType, fieldType: SignatureType) = Prototype.intern(Proto(idx, refType, fieldType))
    def apply(idx: Long, refType: SignatureType, fieldType: SignatureType)(typeInfo: Node): ConstIndexGeneric = proto(idx, refType, fieldType)(typeInfo)
  }

  class IndexFieldReferenceGeneric private(proto: IndexFieldReferenceGeneric.Proto)
    extends FloatingNodeWithFixedArgs(proto) with CangjieReferenceNodeGeneric {
    def idx: Node = arg(0)

    def refTypeInfo: Node = arg(1)

    def refType = proto.refType
    def fieldType = proto.fieldType
    def maybeField = None
  }

  object IndexFieldReferenceGeneric {
    case class Proto private[IndexFieldReferenceGeneric](refType: SignatureType, fieldType: SignatureType)
      extends FixedArgs[IndexFieldReferenceGeneric](AddrIntType, AddrIntType)(AddrIntType)
        with PrototypeStrictNodeClass[IndexFieldReferenceGeneric, IndexFieldReferenceGeneric] {
      require(checkNonConstIndexRefType(refType), refType)

      def newInstance() = new IndexFieldReferenceGeneric(this)
    }

    def proto(refType: SignatureType, fieldType: SignatureType) = Prototype.intern(Proto(refType, fieldType))
    def apply(refType: SignatureType, fieldType: SignatureType)(idx: Node, typeInfo: Node): IndexFieldReferenceGeneric = proto(refType, fieldType)(idx, typeInfo)
  }

  @tailrec
  private def checkConstIndexRefType(t: SignatureType): Boolean = t match {
    case _: (SignatureType.Tuple | SignatureType.PackedTuple | SignatureType.OptionLikeEnum | SignatureType.VArray | SignatureType.CangjieArray) => true
    case t: SignatureType.Box => checkConstIndexRefType(t.base)
    case _ => false
  }

  @tailrec
  private def checkNonConstIndexRefType(t: SignatureType): Boolean = t match {
    case _: (SignatureType.VArray | SignatureType.CangjieArray) => true
    case t: SignatureType.Box => checkNonConstIndexRefType(t.base)
    case _ => false
  }
}
