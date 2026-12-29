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

import com.huawei.excelsior.jet.compiler.chir.CHIR
import com.huawei.excelsior.jet.compiler.symlevel.{CangjieFieldReference, Field, MethodReference, SignatureType}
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
      fields.map {
        case node: CangjieReferenceNode => node
        case node => shouldNotReachHere(s"Unexpected node inside field sequence: $node")
      }
    }

    def initialRef(fields: Seq[Node]): CangjieReferenceNode = refs(fields).head
    def lastRef(fields: Seq[Node]): CangjieReferenceNode = refs(fields).last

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
    def hasGeneric(fields: Seq[Node]): Boolean = refs(fields).exists(_.isInstanceOf[CangjieReferenceNodeGeneric])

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

  sealed trait FieldSeqAccessVST extends InstanceFieldSeqOperation {
    def typeInfo: Node
  }

  sealed trait LoadFieldSeq extends InstanceFieldSeqOperation {
    def baseRef = arg(2)
    def base = arg(3)
  }

  class LoadFieldSeqVST private(proto: LoadFieldSeqVST.Proto)
    extends NodeWithVarArgs(proto) with LoadFieldSeq with FieldSeqAccessVST with SpinalMemoryNode with ProducesValue with CanThrow {

    override def fields: Seq[Node] = argsTail(5)
    def typeInfo: Node = arg(4)

    override def canThrow = resType.isVariableSizeType
  }

  object LoadFieldSeqVST {
    case class Proto private[LoadFieldSeqVST](refType: Type, resType: Type)
      extends VarArgs[LoadFieldSeqVST](ControlType, MemoryType, TRefType, refType, AddrType)(AddrType)(resType)
      with ControlMemoryValueTagged[LoadFieldSeqVST] {

      def newInstance() = new LoadFieldSeqVST(this)
    }

    def proto(refType: Type, resType: Type) = {
      Prototype.intern(Proto(refType, resType))
    }

    def apply(baseRef: Node, base: Node, typeInfo: Node, fields: Node*): Node = {
      require(FieldSeqOperation.initialRef(fields).maybeField.forall(!_.isStatic))
      require(FieldSeqOperation.resType(fields).isVariableSizeType)
      require(!FieldSeqOperation.resType(fields).isZST)
      proto(FieldSeqOperation.refTpe(fields), FieldSeqOperation.resTpe(fields))(baseRef +: base +: typeInfo +: fields*)
    }

  }

  // Variable-size loads may require boxing and can throw, so they must remain on the control and memory spine.
  // Fixed-size loads can float subject to control and memory dependencies.
  class LoadFieldSeqFST private(proto: LoadFieldSeqFST.Proto)
    extends FloatingNodeWithVarArgs(proto) with LoadFieldSeq with ControlledNode with HasInMemory {

    override def fields: Seq[Node] = argsTail(4)
  }

  object LoadFieldSeqFST {
    case class Proto private[LoadFieldSeqFST](refType: Type, resType: Type)
      extends VarArgs[LoadFieldSeqFST](ControlType, MemoryType, TRefType, refType)(AddrType)(resType) {
      def newInstance() = new LoadFieldSeqFST(this)
    }

    def proto(refType: Type, resType: Type) = Prototype.intern(Proto(refType, resType))

    def apply(baseRef: Node, base: Node, fields: Node*): Node = {
      require(FieldSeqOperation.initialRef(fields).maybeField.forall(!_.isStatic))
      require(!FieldSeqOperation.resType(fields).isVariableSizeType)
      require(!FieldSeqOperation.resType(fields).isRecord)
      require(!FieldSeqOperation.resType(fields).isZST)
      proto(FieldSeqOperation.refTpe(fields), FieldSeqOperation.resTpe(fields))(baseRef +: base +: fields*)
    }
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

  sealed trait StoreFieldSeq extends InstanceFieldSeqOperation with SpinalMemoryNode with NotProducesValue {
    def baseRef = arg(2)
    def base = arg(3)
    def inValue = arg(4)
  }

  class StoreFieldSeqFST private(proto: StoreFieldSeqFST.Proto)
    extends NodeWithVarArgs(proto) with StoreFieldSeq {
    override def fields: Seq[Node] = argsTail(5)
  }

  object StoreFieldSeqFST {
    case class Proto private[StoreFieldSeqFST](refType: Type, resType: Type)
      extends VarArgs[StoreFieldSeqFST](ControlType, MemoryType, TRefType, refType, resType)(AddrType)(VoidType)
      with ControlMemoryTagged[StoreFieldSeqFST] {
      def newInstance() = new StoreFieldSeqFST(this)
    }

    def proto(refType: Type, resType: Type) = {
      Prototype.intern(Proto(refType, resType))
    }

    def apply(baseRef: Node, base: Node, value: Node, fields: Node*): Node = {
      require(FieldSeqOperation.initialRef(fields).maybeField.forall(!_.isStatic))
      require(!FieldSeqOperation.resType(fields).isRecord)
      require(!FieldSeqOperation.resType(fields).isVariableSizeType)
      require(!FieldSeqOperation.resType(fields).isZST)
      proto(FieldSeqOperation.refTpe(fields), FieldSeqOperation.resTpe(fields))(baseRef +: base +: value +: fields*)
    }
  }

  class StoreFieldSeqVST private(proto: StoreFieldSeqVST.Proto)
    extends NodeWithVarArgs(proto) with StoreFieldSeq with FieldSeqAccessVST {
    override def fields: Seq[Node] = argsTail(6)
    def typeInfo: Node = arg(5)
  }

  object StoreFieldSeqVST {
    case class Proto private[StoreFieldSeqVST](refType: Type, resType: Type)
      extends VarArgs[StoreFieldSeqVST](ControlType, MemoryType, TRefType, refType, resType, AddrType)(AddrType)(VoidType)
      with ControlMemoryTagged[StoreFieldSeqVST] {
      def newInstance() = new StoreFieldSeqVST(this)
    }

    def proto(refType: Type, resType: Type) = Prototype.intern(Proto(refType, resType))

    def apply(baseRef: Node, base: Node, value: Node, typeInfo: Node, fields: Node*): Node = {
      require(FieldSeqOperation.initialRef(fields).maybeField.forall(!_.isStatic))
      require(FieldSeqOperation.resType(fields).isVariableSizeType)
      require(!FieldSeqOperation.resType(fields).isZST)
      proto(FieldSeqOperation.refTpe(fields), FieldSeqOperation.resTpe(fields))(baseRef +: base +: value +: typeInfo +: fields*)
    }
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

  // An operand of one grouped load or store, not a materialized pointer.
  sealed trait FieldAddress extends FloatingNode {
    def fields: Seq[Node]
  }

  class StaticFieldAddress private(proto: StaticFieldAddress.Proto.type)
    extends FloatingNodeWithVarArgs(proto) with FieldAddress {
    def fields: Seq[Node] = argsTail(0)
  }

  object StaticFieldAddress {
    case object Proto extends VarArgs[StaticFieldAddress]()(AddrType)(AddrType) {
      def newInstance() = new StaticFieldAddress(this)
    }

    def apply(fields: Seq[CangjieReferenceNode]): StaticFieldAddress = {
      require(fields.head.maybeField.exists(_.isStatic) && fields.forall(_.isPlain))
      Proto.exact(fields*)
    }
  }

  class DirectFieldAddress private(proto: DirectFieldAddress.Proto)
    extends FloatingNodeWithVarArgs(proto) with FieldAddress {
    def base: Node = arg(0)
    def fields: Seq[Node] = argsTail(1)
  }

  object DirectFieldAddress {
    case class Proto(baseType: Type) extends VarArgs[DirectFieldAddress](baseType)(AddrType)(AddrType) {
      def newInstance() = new DirectFieldAddress(this)
    }

    def apply(base: Node, fields: Seq[Node]): DirectFieldAddress = {
      require(FieldSeqOperation.refs(fields).forall(_.isPlain))
      Prototype.intern(Proto(base.tpe)).exact(base +: fields*)
    }
  }

  class DerivedFieldAddress private(proto: DerivedFieldAddress.Proto)
    extends FloatingNodeWithVarArgs(proto) with FieldAddress {
    def baseRef: Node = arg(0)
    def base: Node = arg(1)
    def fields: Seq[Node] = argsTail(2)
  }

  object DerivedFieldAddress {
    case class Proto(baseRefType: Type, baseType: Type)
      extends VarArgs[DerivedFieldAddress](baseRefType, baseType)(AddrType)(AddrType) {
      def newInstance() = new DerivedFieldAddress(this)
    }

    def apply(baseRef: Node, base: Node, fields: Seq[Node]): DerivedFieldAddress = {
      require(FieldSeqOperation.refs(fields).forall(_.isPlain))
      Prototype.intern(Proto(baseRef.tpe, base.tpe)).exact(baseRef +: base +: fields*)
    }
  }

  class LoadAtFieldAddress private(proto: LoadAtFieldAddress.Proto)
    extends FloatingNodeWithFixedArgs(proto) with ControlledNode with HasInMemory {
    def address: FieldAddress = arg(2).asInstanceOf[FieldAddress]
  }
  object LoadAtFieldAddress {
    case class Proto(resType: Type) extends FixedArgs[LoadAtFieldAddress](ControlType, MemoryType, AddrType)(resType) {
      def newInstance() = new LoadAtFieldAddress(this)
    }

    def apply(ctrl: UpperPoint, memory: MemoryNode, address: FieldAddress): Node = {
      val resType = FieldSeqOperation.resTpe(address.fields)
      Prototype.intern(Proto(resType)).withExplicitArgs(ctrl, memory, address)
    }
  }

  class StoreAtFieldAddress private(proto: StoreAtFieldAddress.Proto)
    extends NodeWithFixedArgs(proto) with SpinalMemoryNode with NotProducesValue {
    def address: FieldAddress = arg(2).asInstanceOf[FieldAddress]
    def inValue: Node = arg(3)
  }
  object StoreAtFieldAddress {
    case class Proto(valueType: Type) extends FixedArgs[StoreAtFieldAddress](ControlType, MemoryType, AddrType, valueType)(VoidType)
      with ControlMemoryTagged[StoreAtFieldAddress] {
      def newInstance() = new StoreAtFieldAddress(this)
    }

    def apply(address: FieldAddress, value: Node): Node = {
      Prototype.intern(Proto(value.tpe))(address, value)
    }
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
      case HalfType => HConst(0.0)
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

  class LoadTypeInfo private(val target: SignatureType)
    extends CachedLeafNode[LoadTypeInfo](AddrType) with FloatingNode {
    assert(!target.containsTypeVariables, target)

    def cacheKey = target
  }

  object LoadTypeInfo {
    def apply(x: SignatureType) = proto(x)()

    def proto(x: SignatureType) = Prototype.intern(new LoadTypeInfo(x))
  }

  class LoadTypeInfoGeneric private(proto: LoadTypeInfoGeneric.Proto)
    extends FloatingNodeWithFixedArgs(proto) {
    def target: SignatureType = proto.target
  }

  object LoadTypeInfoGeneric {
    case class Proto private[LoadTypeInfoGeneric](target: SignatureType)
      extends FixedArgs[LoadTypeInfoGeneric](Seq.fill(typeParamsCount(target))(AddrType)*)(AddrType)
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
    extends FloatingNodeWithFixedArgs(proto) {
    def idx: Int = proto.idx
    def typeInfo = arg(0)
  }

  object GenericTypeArg {
    case class Proto private[GenericTypeArg](idx: Int)
      extends FixedArgs[GenericTypeArg](AddrType)(AddrType) with PrototypeStrictNodeClass[GenericTypeArg, GenericTypeArg] {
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
      assert(!base.isVariableSizeType) // boxing VST is done via LoadFieldSeqVST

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
        case t: SignatureType.OptionLikeEnum if t.someType.isTypeVariable => shouldNotReachHere(t)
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
      case class Proto private[Load](field: CangjieFieldReference)
        extends FixedArgs[Load](ControlType, MemoryType, TRefType)(irType(field)) with ControlMemoryValueTagged[Load] {

        def newInstance() = new Load(this)
      }

      def proto(field: CangjieFieldReference) = Prototype.intern(Proto(field))
      def apply(field: CangjieFieldReference)(obj: Node) = proto(field)(obj)
    }

    class Store private(proto: Store.Proto) extends NodeWithFixedArgs(proto) with NotProducesValue with AtomicNode {
      def field: CangjieFieldReference = proto.field
      def value: Node = arg(3)
    }

    object Store {
      case class Proto private[Store](field: CangjieFieldReference)
        extends FixedArgs[Store](ControlType, MemoryType, TRefType, irType(field))(ControlType) with ControlMemoryTagged[Store] {

        def newInstance() = new Store(this)
      }

      def proto(field: CangjieFieldReference) = Prototype.intern(Proto(field))
      def apply(field: CangjieFieldReference)(obj: Node, value: Node) = proto(field)(obj, value)
    }

    class CAS private(proto: CAS.Proto) extends NodeWithFixedArgs(proto) with ProducesValue with AtomicNode {
      def field: CangjieFieldReference = proto.field
      def compareValue: Node = arg(3)
      def swapValue: Node = arg(4)
    }

    object CAS {
      case class Proto private[CAS](field: CangjieFieldReference)
        extends FixedArgs[CAS](ControlType, MemoryType, TRefType, irType(field), irType(field))(ValueType(SignatureType.Boolean))
          with ControlMemoryValueTagged[CAS] {

        def newInstance() = new CAS(this)
      }

      def proto(field: CangjieFieldReference) = Prototype.intern(Proto(field))
      def apply(field: CangjieFieldReference)(obj: Node, compareVal: Node, swapVal: Node) =
        proto(field)(obj, compareVal, swapVal)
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

      case class Proto private[Simple](kind: Kind, field: CangjieFieldReference)
        extends FixedArgs[Simple](ControlType, MemoryType, TRefType, irType(field))(irType(field))
          with ControlMemoryValueTagged[Simple] {
        def newInstance() = new Simple(this)
      }

      def proto(kind: Kind, field: CangjieFieldReference): Proto = Proto(kind, field)

      def swap    (field: CangjieFieldReference)(obj: Node, value: Node) = proto(Kind.SWAP,      field)(obj, value)
      def fetchAdd(field: CangjieFieldReference)(obj: Node, value: Node) = proto(Kind.FETCH_ADD, field)(obj, value)
      def fetchSub(field: CangjieFieldReference)(obj: Node, value: Node) = proto(Kind.FETCH_SUB, field)(obj, value)
      def fetchAnd(field: CangjieFieldReference)(obj: Node, value: Node) = proto(Kind.FETCH_AND, field)(obj, value)
      def fetchOr (field: CangjieFieldReference)(obj: Node, value: Node) = proto(Kind.FETCH_OR,  field)(obj, value)
      def fetchXor(field: CangjieFieldReference)(obj: Node, value: Node) = proto(Kind.FETCH_XOR, field)(obj, value)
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
