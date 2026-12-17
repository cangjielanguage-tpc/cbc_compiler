package com.huawei.excelsior.jet.compiler.chir

import java.nio.file.{Files, Path, Paths}

/** Schema-independent read interfaces. Mutation is provided separately by
  * EditableCHIR, sharing the same backing model and node views.
  */
object CHIR {

  val defaultVersion = CHIRConfig.defaultVersion

  def newPackage(source: String, version: Int): Package = AugmentedPackage(read(Paths.get(source), version))

  def newIntrinsicsPackage: Package = new IntrinsicsPackage

  /** Load the serialized package itself, without compiler-generated overlays. */
  def read(input: Path, version: Int = defaultVersion): Package =
    fromBytes(Files.readAllBytes(input), version)

  def fromBytes(bytes: Array[Byte], version: Int = defaultVersion): Package =
    CHIRConfig.newPackage(bytes, version)

  trait Package {
    def name: String
    def typeDefs: Iterator[CustomTypeDef]
    def values: Iterator[Value]
    def function(idx: Int): Func
    def packageInitFunc: Func
    def packageInitLiteralFunc: Func
    def getFunc(identifier: String): Option[Func]
    def getDef(identifier: String): Option[CustomTypeDef]
  }

  trait HasAnnotations {
    def annotations: Seq[Annotation]
  }

  trait Annotation {
  }

  trait IsAutoEnvClass extends Annotation {
    def value: Boolean
  }

  trait OverrideSrcFuncType extends Annotation {
    def tpe: FuncType
  }

  trait WrappedRawMethod extends Annotation {
    def rawMethod: Func
  }

  trait HasDeclaringDef {
    def declaringDef: Option[CustomTypeDef]
  }

  trait HasAttributes {
    def attributes: Seq[Attribute]
  }

  trait Value {
  }

  trait Func extends Value with FuncSig with HasDeclaringDef with HasAnnotations with HasAttributes {
    def tpe: FuncType
    def id: Long
    def identifier: String
    def name: String = identifier
    def srcCodeIdentifier: String
    def packageName: String
    def kind: Func.Kind
    def genericTypeParams: Seq[GenericType]
    def body: Option[BlockGroup]
    def params: Seq[Parameter]
    def retVal: Option[LocalVar]
    def sourceFile: Option[String]
    def genericDeclaration: Option[Func]
    def isCFFIWrapper: Boolean

    protected final def equalsImpl(that: FuncSig): Boolean = that match {
      case that: Func =>
        this.name == that.name &&
        this.tpe == that.tpe &&
        this.genericTypeParams == that.genericTypeParams &&
        this.srcCodeIdentifier == that.srcCodeIdentifier &&
        this.packageName == that.packageName &&
        this.kind == that.kind &&
        this.attributes == that.attributes
      case _ => false
    }
  }

  object Func {
    enum Kind {
      case Default
      case Getter
      case Setter
      case Lambda
      case ClassCtor
      case PrimalClassCtor
      case StructCtor
      case PrimalStructCtor
      case GlobalVarInit
      case Finalizer
      case MainEntry
      case AnnoFactory
      case Macro
      case DefaultParameter
      case InstanceVarInit
    }
  }

  trait BlockGroup extends Value {
    def blocks: Seq[Block]
    def entryBlock: Block
  }

  trait Block extends Value {
    def expressions: Seq[Expression]
    def nonTerminatorExpressions: Seq[Expression]
    def terminator: Terminator
    def isLandingPadBlock: Boolean
  }

  // static field or global var
  trait GlobalVar extends Value with HasDeclaringDef with HasAnnotations with HasAttributes {
    def id: Long
    def identifier: String
    def srcCodeIdentifier: String
    def packageName: String
    def tpe: Type
    def initializer: Option[Value]

    final override def equals(other: Any): Boolean = other match {
      case that: AnyRef if this eq that => true
      case that: GlobalVar =>
        this.identifier == that.identifier &&
        this.srcCodeIdentifier == that.srcCodeIdentifier &&
        this.packageName == that.packageName &&
        this.tpe == that.tpe &&
        this.attributes == that.attributes
      case _ => false
    }

    final override def hashCode(): Int =
      (identifier, srcCodeIdentifier, packageName, tpe, attributes).hashCode()
  }

  trait LocalVar extends Value {
    def identifier: String
    def srcCodeIdentifier: String
    def tpe: Type
    def associatedExpr: Expression
  }

  object LocalVar {
    def unapply(value: LocalVar): Some[Expression] = Some(value.associatedExpr)
  }

  trait Parameter extends Value {
    def identifier: String
    def srcCodeIdentifier: String
    def tpe: Type
  }

  trait UnitLiteralValue extends Literal

  object UnitLiteral extends UnitLiteralValue {
    def tpe: Type = BuiltinType.Unit
  }

  trait NullLiteral extends Literal {
  }

  trait IntLiteral extends Literal {
    def value: Long
  }

  trait FloatLiteral extends Literal {
    def value: Double
  }

  trait BoolLiteral extends Literal {
    def value: Boolean
  }

  trait RuneLiteral extends Literal {
    def value: Long
  }

  trait StringLiteral extends Literal {
    def value: String
  }

  trait InstanceVar extends HasAttributes {
    def tpe: Type
    def name: String
  }

  trait Type {
  }

  // TODO: Refactor type-key construction together with the type implementations,
  // sharing common logic while preserving cycle-safe generic type identity.
  private[chir] object TypeKey {
    // Generic bounds can refer back to their generic declaration. Declaration
    // matching uses the generic identity, not recursive expansion of its bounds.
    def apply(tpe: Type): Product = tpe match {
      case t: BuiltinType => Tuple1(t)
      case t: GenericType => ("generic", t.identifier)
      case t: RefType => ("ref", apply(t.baseType))
      case t: BoxType => ("box", apply(t.baseType))
      case t: CustomType =>
        val d = t.typeDef
        val kind = t match {
          case _: ClassType => "class"
          case _: StructType => "struct"
          case _ => "enum"
        }
        (kind, d.identifier, d.packageName, d.srcCodeIdentifier, t.genericTypeParams.map(apply))
      case t: FuncType => ("func", t.paramTypes.map(apply), apply(t.returnType), t.isC, t.hasVarArg)
      case t: CPointerType => ("pointer", apply(t.elementType))
      case t: RawArrayType => ("rawarray", apply(t.elementType))
      case t: VArrayType => ("varray", apply(t.elementType), t.size)
      case t: TupleType => ("tuple", t.fieldTypes.map(apply))
    }
  }

  trait BoxType extends Type {
    def baseType: Type

    final override def equals(other: Any): Boolean = other match {
      case that: AnyRef if this eq that => true
      case that: BoxType => this.baseType == that.baseType
      case _ => false
    }

    final override def hashCode(): Int = (classOf[BoxType], baseType).hashCode()
  }

  enum BuiltinType extends Type {
    case Rune
    case Boolean
    case Void
    case Unit
    case Nothing
    case Int8, Int16, Int32, Int64, IntNative
    case UInt8, UInt16, UInt32, UInt64, UIntNative, Float16, Float32, Float64
    case CString
    case This
  }

  trait CustomType extends Type {
    def typeDef: CustomTypeDef
    def genericTypeParams: Seq[Type]

    protected def equalsImpl(that: CustomType): Boolean

    final override def equals(other: Any): Boolean = other match {
      case that: AnyRef if this eq that => true
      case that: CustomType => equalsImpl(that)
      case _ => false
    }

    final override def hashCode(): Int = (typeDef, genericTypeParams).hashCode()
  }

  trait ClassType extends CustomType {
    def typeDef: ClassDef

    protected final def equalsImpl(that: CustomType): Boolean = that match {
      case that: ClassType =>
        this.typeDef == that.typeDef &&
        this.genericTypeParams == that.genericTypeParams
      case _ => false
    }
  }

  trait EnumType extends CustomType {
    def typeDef: EnumDef

    protected final def equalsImpl(that: CustomType): Boolean = that match {
      case that: EnumType =>
        this.typeDef == that.typeDef &&
        this.genericTypeParams == that.genericTypeParams
      case _ => false
    }
  }

  trait StructType extends CustomType {
    def typeDef: StructDef

    protected final def equalsImpl(that: CustomType): Boolean = that match {
      case that: StructType =>
        this.typeDef == that.typeDef &&
        this.genericTypeParams == that.genericTypeParams
      case _ => false
    }
  }

  trait CPointerType extends Type {
    def elementType: Type

    final override def equals(other: Any): Boolean = other match {
      case that: AnyRef if this eq that => true
      case that: CPointerType => this.elementType == that.elementType
      case _ => false
    }

    final override def hashCode(): Int = (classOf[CPointerType], elementType).hashCode()
  }

  trait FuncType extends Type {
    def paramTypes: Seq[Type]
    def paramTypesWithoutReceiver: Seq[Type]
    def receiverType: Type
    def returnType: Type
    def isC: Boolean
    def hasVarArg: Boolean

    final override def equals(other: Any): Boolean = other match {
      case that: AnyRef if this eq that => true
      case that: FuncType =>
        this.paramTypes == that.paramTypes &&
        this.returnType == that.returnType &&
        this.isC == that.isC &&
        this.hasVarArg == that.hasVarArg
      case _ => false
    }

    final override def hashCode(): Int =
      (paramTypes, returnType, isC, hasVarArg).hashCode()
  }

  trait GenericType extends Type {
    def srcCodeIdentifier: String = identifier
    def identifier: String
    def upperBounds: Seq[Type]

    final override def equals(other: Any): Boolean = other match {
      case that: AnyRef if this eq that => true
      case that: GenericType =>
          this.identifier == that.identifier
      case _ => false
    }

    final override def hashCode(): Int = identifier.hashCode()
  }

  trait RefType extends Type {
    def baseType: Type

    final override def equals(other: Any): Boolean = other match {
      case that: AnyRef if this eq that => true
      case that: RefType => this.baseType == that.baseType
      case _ => false
    }

    final override def hashCode(): Int = (classOf[RefType], baseType).hashCode()
  }

  object RefType {
    def skip(t: Type): Type = t match {
      case t: RefType => t.baseType
      case t => t
    }
  }

  trait RawArrayType extends Type {
    def elementType: Type
    def dimension: Long

    final override def equals(other: Any): Boolean = other match {
      case that: AnyRef if this eq that => true
      case that: RawArrayType =>
        this.elementType == that.elementType && this.dimension == that.dimension
      case _ => false
    }

    final override def hashCode(): Int = (elementType, dimension).hashCode()
  }

  trait TupleType extends Type {
    def fieldTypes: Seq[Type]

    final override def equals(other: Any): Boolean = other match {
      case that: AnyRef if this eq that => true
      case that: TupleType => this.fieldTypes == that.fieldTypes
      case _ => false
    }

    final override def hashCode(): Int = fieldTypes.hashCode()
  }

  trait VArrayType extends Type {
    def elementType: Type
    def size: Long

    final override def equals(other: Any): Boolean = other match {
      case that: AnyRef if this eq that => true
      case that: VArrayType =>
        this.elementType == that.elementType && this.size == that.size
      case _ => false
    }

    final override def hashCode(): Int = (elementType, size).hashCode()
  }

  trait CustomTypeDef extends HasAttributes with HasAnnotations {
    def isInternal: Boolean
    def tpe: Type
    def packageName: String
    def identifier: String
    def srcCodeIdentifier: String
    def instanceVars: Seq[InstanceVar]
    def staticVars: Seq[GlobalVar]
    def methods: Seq[Func]
    def vtables: Seq[VTable]
    def implementedInterfaces: Seq[ClassType]

    protected def equalsImpl(that: CustomTypeDef): Boolean

    final override def equals(other: Any): Boolean = other match {
      case that: AnyRef if this eq that => true
      case that: CustomTypeDef =>
        this.packageName == that.packageName &&
        this.identifier == that.identifier &&
        this.srcCodeIdentifier == that.srcCodeIdentifier &&
        this.attributes == that.attributes &&
        equalsImpl(that)
      case _ => false
    }

    final override def hashCode(): Int = (packageName, identifier, srcCodeIdentifier, attributes).hashCode()
  }

  trait EnumDef extends CustomTypeDef {
    def nonExhaustive: Boolean
    def tpe: EnumType
    def ctors: Seq[EnumCtor]

    protected final def equalsImpl(that: CustomTypeDef): Boolean = that match {
      case that: EnumDef =>
        this.nonExhaustive == that.nonExhaustive
      case _ => false
    }
  }

  trait ClassDef extends CustomTypeDef {
    def isClass: Boolean
    def tpe: ClassType
    def superClass: Option[ClassType]

    protected final def equalsImpl(that: CustomTypeDef): Boolean = that match {
      case that: ClassDef =>
        this.isClass == that.isClass &&
        this.superClass == that.superClass
      case _ => false
    }
  }

  trait StructDef extends CustomTypeDef {
    def tpe: StructType

    protected final def equalsImpl(that: CustomTypeDef): Boolean = that match {
      case _: StructDef => true
      case _ => false
    }
  }

  trait ExtendDef extends CustomTypeDef {
    def genericTypeParams: Seq[GenericType]

    protected final def equalsImpl(that: CustomTypeDef): Boolean = that match {
      case that: ExtendDef =>
        this.genericTypeParams == that.genericTypeParams
      case _ => false
    }
  }

  trait FuncSig {
    def name: String
    def tpe: FuncType
    def genericTypeParams: Seq[Type]

    protected def equalsImpl(that: FuncSig): Boolean

    final override def equals(other: Any): Boolean = other match {
      case that: AnyRef if this eq that => true
      case that: FuncSig => equalsImpl(that)
      case _ => false
    }

    final override def hashCode(): Int = (name, tpe, genericTypeParams).hashCode()
  }

  trait VTable {
    def srcParentType: ClassType
    def vMethods: Seq[VMethod]
  }

  trait VMethod extends FuncSig with HasAttributes {
    def instance: Func
    def originalType: FuncType
    def parentType: Type
    def returnType: Type

    protected final def equalsImpl(that: FuncSig): Boolean = that match {
      case that: VMethod =>
        this.name == that.name &&
        this.tpe == that.tpe &&
        this.genericTypeParams == that.genericTypeParams &&
        this.instance == that.instance &&
        this.originalType == that.originalType &&
        this.parentType == that.parentType &&
        this.returnType == that.returnType &&
        this.attributes == that.attributes
      case _ => false
    }
  }

  trait EnumCtor {
    def tpe: FuncType
  }

  case class DebugLocation(startLine: Long, endLine: Long)

  trait Expression {
    def debugLoc: Option[DebugLocation]
  }

  /** Read-only views for schema operations not lowered by the parser. */
  trait OpaqueExpression extends Expression {
    def operationKey: Product
    def valueOperands: Seq[Value]
  }

  trait Cast extends Expression {
    def value: Value
    def targetTpe: Type
  }

  trait NumericCast extends Cast {
    def overflowStrategy: OverflowStrategy
  }

  trait StaticCast extends Cast {
  }

  trait UnboxToRef extends Cast {
  }

  trait UnboxToValue extends Cast {
  }

  trait Box extends Cast {
  }

  trait CastToConcrete extends Cast {
  }

  trait CastToGeneric extends Cast {
  }

  trait HasResultVar {
    def resultTpe: CHIR.Type
    def resultVar: CHIR.LocalVar
  }

  trait Unary extends Expression with HasResultVar {
    def operand: Value
    def kind: Unary.Kind
    def overflowStrategy: OverflowStrategy
  }

  object Unary {
    def unapply(expression: Unary): Some[(Unary.Kind, Value)] = Some((expression.kind, expression.operand))

    enum Kind {
      case Neg, Not, BitNot
    }
  }

  trait Binary extends Expression with HasResultVar {
    def kind: Binary.Kind
    def overflowStrategy: OverflowStrategy
    def leftOperand: Value
    def rightOperand: Value
  }

  object Binary {
    enum Kind {
      case Add, Sub, Mul, Div
      case Mod, Exp
      case LShift, RShift, And, Or, Xor
      case Lt, Gt, Le, Ge, Eq, NotEq
    }
  }

  trait Allocate extends Expression {
    def allocatedType: Type
  }

  trait RawArrayAllocate extends Expression {
    def elementType: Type
    def size: Value
  }

  trait GetElementRef extends Expression {
    def base: Value
    def path: Seq[Long]
  }

  trait StoreElementRef extends Expression {
    def value: Value
    def location: Value
    def path: Seq[Long]
  }

  trait Field extends Expression {
    def base: Value
    def path: Seq[Long]
  }

  trait Apply extends Expression with HasResultVar {
    def callee: Value
    def thisType: Option[Type]
    def thisArg: Value
    def instantiatedTypeArgs: Seq[Type]
    def args: Seq[Value]
  }

  trait Invoke extends Expression with HasResultVar {
    def callee: FuncSig
    def thisType: Type
    def thisArg: Value
    def instantiatedTypeArgs: Seq[Type]
    def overflowStrategy: OverflowStrategy
    def args: Seq[Value]
  }

  trait GetRTTIStatic extends Expression {
    def rttiType: Type
  }

  trait GetRTTI extends Expression {
    def obj: Value
  }

  trait InstanceOf extends Expression with HasResultVar {
    def obj: Value
    def testType: Type
  }

  trait Intrinsic extends Expression with HasResultVar {
    def kind: Intrinsic.Kind
    def args: Seq[Value]
    def instantiatedTypeArgs: Seq[Type]
  }

  object Intrinsic {
    enum Kind {
      case Abs
      case Fabs
      case ArrayAcquireRawData
      case ArrayGetUnchecked
      case ArrayGetRefUnchecked
      case ArrayGet
      case ArrayReleaseRawData
      case ArraySetUnchecked
      case ArraySet
      case VArrayGet
      case VArraySet
      case ArraySize
      case ArrayBuiltinCopyTo
      case AtomicFetchAnd
      case AtomicFetchAdd
      case AtomicFetchOr
      case AtomicFetchSub
      case AtomicFetchXor
      case AtomicCAS
      case AtomicLoad
      case AtomicStore
      case AtomicSwap
      case BeginCatch
      case Preinitialize
      case CPointerRead
      case CPointerWrite
      case CPointerInit0
      case CPointerInit1
      case CPointerAdd
      case CPointerGetPointerAddress
      case CStringInit
      case CStringConvertCstrToPtr
      case ExclusiveScope
      case MutexInit
      case CjMutexLock
      case MutexTryLock
      case MutexCheckStatus
      case MutexUnlock
      case MonitorInit
      case WaitQueueInit
      case MoitiorWait
      case MoitiorNotify
      case MoitiorNotifyAll
      case MultiConditionWait
      case MultiConditionNotify
      case MultiConditionNotifyAll
      case InoutParam
      case ObjectZeroValue
      case Sqrt
      case Pow
      case Sin
      case Cos
      case Log
      case Ceil
      case Floor
      case Log10
      case Log2
      case Exp
      case Exp2
      case Trunc
      case PowI
      case GetTypeForTypeParameter
      case BlackBox
      case OverflowCheckedAdd
      case OverflowCheckedSub
      case OverflowCheckedMul
      case OverflowCheckedDiv
      case OverflowCheckedMod
      case OverflowCheckedPow
      case OverflowCheckedInc
      case OverflowCheckedDec
      case OverflowCheckedNeg
      case OverflowThrowingAdd
      case OverflowThrowingSub
      case OverflowThrowingMul
      case OverflowThrowingDiv
      case OverflowThrowingMod
      case OverflowThrowingPow
      case OverflowThrowingInc
      case OverflowThrowingDec
      case OverflowThrowingNeg
      case OverflowSaturatingAdd
      case OverflowSaturatingSub
      case OverflowSaturatingMul
      case OverflowSaturatingDiv
      case OverflowSaturatingMod
      case OverflowSaturatingPow
      case OverflowSaturatingInc
      case OverflowSaturatingDec
      case OverflowSaturatingNeg
      case OverflowWrappingAdd
      case OverflowWrappingSub
      case OverflowWrappingMul
      case OverflowWrappingDiv
      case OverflowWrappingMod
      case OverflowWrappingPow
      case OverflowWrappingInc
      case OverflowWrappingDec
      case OverflowWrappingNeg
      case FutureIsComplete
      case FutureWait
      case FutureNotifyAll
      case Sleep
      case DumpAllThreadsInfo
      case DumpCurrentThreadInfo
      case FutureInit
      case IsThreadObjectInited
      case GetThreadObject
      case SetThreadObject
      case GetThreadNumber
      case GetBlockingThreadNumber
      case GetNativeThreadNumber
      case GetMaxHeapSize
      case GetAllocateHeapSize
      case GetRealHeapSize
      case GetGCCount
      case GetGCTimeUs
      case GetGCFreedSize
      case SetGCThreshold
      case InvokeGC
      case DumpCjHeapData
      case StartCjCPUProfiling
      case StopCjCPUProfiling
      case FuncRefeq
      case VectorCompare32
      case VectorIndexByte32
      case BitCast
      case ObjectRefEq
      case RawArrayRefEq
      case FillInStackTrace
      case DecodeStackTrace
      case SizeOf
      case AlignOf
    }
  }

  trait Spawn extends Expression with HasResultVar {
    def obj: Value
    def executeClosure: Option[Func]
  }

  trait Debug extends Expression {}

  trait Literal extends Value {
    def tpe: Type
  }

  trait Constant extends Expression with HasResultVar {
    def literal: Value
  }

  trait Load extends Expression {
    def location: Value
  }

  object Load {
    def unapply(expression: Load): Some[Value] = Some(expression.location)
  }

  trait Store extends Expression {
    def value: Value
    def location: Value
  }

  trait Tuple extends Expression with HasResultVar {
    def elementValues: Seq[Value]
  }

  trait GetException extends Expression {
  }

  trait VArray extends Expression with HasResultVar {
    def elementValues: Seq[Value]
  }

  trait VArrayBuilder extends Expression with HasResultVar {
    def size: Value
    def initValue: Value
    def initializer: Value
  }

  trait RawArrayInitByValue extends Expression {
    def array: Value
    def size: Value
    def initValue: Value
  }

  trait RawArrayLiteralInit extends Expression {
    def array: Value
    def elementValues: Seq[Value]
  }

  trait Terminator extends Expression {}

  trait HasSuccessors {
    def successors: Seq[Block]
  }

  trait Branch extends Expression with Terminator with HasSuccessors {
    def condition: Value
    def trueBlock: Block
    def falseBlock: Block
  }

  object Branch {
    def unapply(expression: Branch): Some[(Value, Block, Block)] =
      Some((expression.condition, expression.trueBlock, expression.falseBlock))
  }

  trait Exit extends Expression with Terminator

  trait Goto extends Expression with Terminator with HasSuccessors {
    def destination: Block
  }

  trait MultiBranch extends Expression with Terminator with HasSuccessors {
    def condition: Value
    def defaultBlock: Block
    def normalBlocks: Seq[Block]
    def caseValues: Seq[Long]
  }

  trait RaiseException extends Expression with Terminator with HasSuccessors {
    def exceptionValue: Value
    def exceptionBlock: Option[Block]
  }

  trait TryAllocate extends Allocate with Terminator with HasSuccessors {
  }

  trait TryApply extends Apply with Terminator with HasSuccessors {
  }

  trait TryBinary extends Binary with Terminator with HasSuccessors {
  }

  trait TryIntrinsic extends Intrinsic with Terminator with HasSuccessors {
  }

  trait TryInvoke extends Invoke with Terminator with HasSuccessors {
  }

  trait TryNumericCast extends NumericCast with Terminator with HasSuccessors {
  }

  trait TryRawArrayAllocate extends RawArrayAllocate with Terminator with HasSuccessors {
  }

  trait TrySpawn extends Spawn with Terminator with HasSuccessors {
  }

  trait TryUnary extends Unary with Terminator with HasSuccessors {
  }

  enum Attribute {
    case Static                 // Mark whether a member is a static one.
    case Public                 // Mark whether a member is a public one.
    case Private                // Mark whether a member is a private one.
    case Protected              // Mark whether a member is a protected one.

    case Abstract               // Mark whether a function is an abstract one.
    case Virtual                // Mark whether a declaration is in fact open (even if the user does not use `open` keyword).

    case Override               // Mark whether a declaration in fact overrides the inherited one (even if the user does not use `override` keyword).

    case Redef                  // Mark whether a declaration in fact overrides the inherited one (even if the user does not use `redef` keyword).

    case Sealed                 // Mark whether a declaration is a sealed one.
    case Foreign                // Mark whether a declaration is a foreign one.

    case Mut                    // Mark whether a declaration is a mutable one.
    case Final                  // Mark a func override a parent class's func, and this func self does not have VIRTUAL Attribute.
    case Operator               // Mark whether a declaration is a operator one.
    case Readonly               // 'let x = xxx', 'x' enable READONLY attribute
    case Const                  // correspond `const` keyword in Cangjie source code.
    case Imported               // Mark whether variable、func、enum、struct、class is imported from other package.
    case GenericInstantiated    // Mark whether a `GlobalVar/Function/Type` is instantiated.
    case NoDebugInfo            // Mark a `Value` doesn't contain debug info, like line/column number.
    case Generic                // Mark a declaration is generic
    case Internal               // GlobalVar/Function/Enum/Class/Struct/Interface is visible in current and sub package.
    case CompilerAdd            // Mark a `Value` is added by compiler, like "copied default func from interface".

    // compiler attribute
    case NoReflectInfo          // Mark a `Value` is't used by `reflect` feature.
    case NoInline               // Mark a Function can't be inlined.
    case NonRecompile           // only used in imported global var/func in incremental compilation, indicate this value is converted from a decl in current package that is not recompiled.
    case Unreachable            // Mark a Block is unreachable.
    case NoSideEffect           // Mark a Function does't have side effect.
    case Common                 // Mark whether it's common declaration.
    case Specific               // Mark whether it's specific declaration.
    case SkipAnalysis           // Mark node that is not used for analysis e.g. Node can be skiped if it has no body when creating 'common part'
    case Deserialized           // Node deserialized from .chir file
    case Initializer            // Mark nodes that related to initialization process.
                                // Marked functions are package initializer, file initializers, variable initializer or so.
                                // On the block is used to search for it among other blocks of the function.
    case Unsafe                 // Mark whether a function that was marked as `unsafe`
    // Native FFI attributes
    case JavaMirror             // Mark whether it's @JavaMirror declaration (binding for a java type).
    case JavaImpl               // Mark whether it's @JavaImpl declaration.
    case ObjCMirror             // Mark whether it's @ObjCMirror declaration (binding for an Objective-C type).
    case HasInitedField         // Mark whether a node is a special flag, which marks the class instance as initialized.
    case JavaHasDefault         // Mark whether JAVA_MIRROR interface has default method.
    case PreviouslyDeserialized // Mark that deserialization occurs not in the newly created node, but in an existing one.

    case ATTR_END
  }

  enum OverflowStrategy {
    case Na, Checked, Wrapping, Throwing, Saturating
  }
}
