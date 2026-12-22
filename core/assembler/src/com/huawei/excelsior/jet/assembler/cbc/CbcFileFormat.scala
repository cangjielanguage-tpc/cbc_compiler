/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.common.CodeHelpers.shouldNotCallThis
import com.huawei.excelsior.jet.assembler.objfile.{AotUnitRefs, TableSymbol}
import com.huawei.excelsior.jet.assembler.{Segment, Symbol, SymbolFixup}
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.*
import com.huawei.excelsior.jet.assembler.cbc.CbcFileEncoder.Index
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.TypeEnumKind.NotEnum
import com.huawei.excelsior.jet.assembler.cbc.isa12.LivenessInfoCollector
import com.huawei.excelsior.jet.assembler.cbc.isa12.LivenessInfoCollector.LiveState
import com.huawei.excelsior.jet.assembler.cbc.isa12.forked.FlowAnalyzer

import scala.annotation.targetName
import scala.collection.immutable.ArraySeq
import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer
import com.huawei.excelsior.jet.assembler.fixups.Relocation

object CbcFileFormat {

  def newBuilder(): Builder = new CbcFileFormatBuilder()

  case class BytecodeReferenceSymbol(ref: BytecodeReference) extends Symbol
  sealed trait BytecodeReference
  case class StringLiteral(s: String) extends BytecodeReference
  case class RawData(data: ArraySeq[Byte]) extends BytecodeReference

  sealed trait Signature extends BytecodeReference {
    def isReference: Boolean
    def needsFstWrapper: Boolean
  }

  enum BuiltinSignature(val id: Int) extends Signature {
    case Nil extends BuiltinSignature(0x00)
    case Void extends BuiltinSignature(0x01)
    case Unit extends BuiltinSignature(0x02)
    case Nothing extends BuiltinSignature(0x03)
    case Boolean extends BuiltinSignature(0x04)
    case I8 extends BuiltinSignature(0x5)
    case U8 extends BuiltinSignature(0x6)
    case I16 extends BuiltinSignature(0x07)
    case U16 extends BuiltinSignature(0x08)
    case I32 extends BuiltinSignature(0x09)
    case U32 extends BuiltinSignature(0x0a)
    case UChar32 extends BuiltinSignature(0x0b)
    case I64 extends BuiltinSignature(0x0c)
    case U64 extends BuiltinSignature(0x0d)
    case IAddr extends BuiltinSignature(0x0e)
    case UAddr extends BuiltinSignature(0x0f)
    case BString extends BuiltinSignature(0x10)
    case F16 extends BuiltinSignature(0x11)
    case F32 extends BuiltinSignature(0x12)
    case F64 extends BuiltinSignature(0x13)
    // Synthetic signatures
    case VarArgLabel extends BuiltinSignature(0x14)

    def isReference = false
    def needsFstWrapper: Boolean = false
  }

  object TypeSignature {
    def ref(name: String) = TypeSignature(name, Seq.empty, isReference = true, needsFstWrapper = false)
    def rec(name: String, needsFstWrapper: Boolean) = TypeSignature(name, Seq.empty, isReference = false, needsFstWrapper)
  }

  object AotTypeSignature {
    def ref(name: String) = AotTypeSignature(name, Seq.empty, isReference = true, needsFstWrapper = false)
    def rec(name: String, needsFstWrapper: Boolean) = AotTypeSignature(name, Seq.empty, isReference = false, needsFstWrapper)
  }

  case class TypeSignature(name: String, args: Seq[Signature], isReference: Boolean, needsFstWrapper: Boolean = false) extends Signature
  case class AotTypeSignature(name: String, args: Seq[Signature], isReference: Boolean, needsFstWrapper: Boolean = false) extends Signature
  case class OptionSignature(name: String, args: Seq[Signature], isReference: Boolean, needsFstWrapper: Boolean = false) extends Signature
  case class PrimitiveEnum(name: String, args: Seq[Signature]) extends Signature {
    def isReference = false
    def needsFstWrapper: Boolean = true
  }
  case class UnionEnum(name: String, args: Seq[Signature]) extends Signature {
    def isReference = false
    def needsFstWrapper: Boolean = true
  }
  case class CangjieArray(tpe: Signature) extends Signature {
    def isReference = true
    def needsFstWrapper: Boolean = false
  }
  case class Tuple(args: Seq[Signature]) extends Signature {
    def isReference = false
    def needsFstWrapper: Boolean = args.forall(_.needsFstWrapper)
  }
  case class PackedTupleHack(args: Seq[Signature]) extends Signature {
    def isReference = false
    def needsFstWrapper: Boolean = args.forall(_.needsFstWrapper)
  }
  case class Functional(args: Seq[Signature], result: Signature) extends Signature {
    def isReference = true
    def needsFstWrapper: Boolean = false
  }
  case class VArray(sig: Signature, length: Long) extends Signature {
    def isReference = false
    def needsFstWrapper: Boolean = true
  }
  case class CPointer(sig: Signature) extends Signature {
    def isReference = false
    def needsFstWrapper: Boolean = true
  }
  case class Box(sig: Signature) extends Signature {
    def isReference = true
    def needsFstWrapper: Boolean = true
  }
  case class Fst(sig: Signature) extends Signature {
    def isReference = false
    def needsFstWrapper: Boolean = false
  }

  sealed trait TypeVariable extends Signature {
    def isReference = false
    def needsFstWrapper: Boolean = false
  }
  case class FuncTypeVariable(id: Int) extends TypeVariable
  case class ClassTypeVariable(id: Int) extends TypeVariable

  object BuiltinSignature {
    def count: Int = BuiltinSignature.VarArgLabel.id + 1
    def unapply(sig: BuiltinSignature): Option[Int] = Some(sig.id)
  }

  sealed trait Flag {
    def mask: Int
    def value: Int = mask
  }

  sealed trait Flags[F <: Flag] {
    def mask: Int
    def contains(f: F): Boolean = (f.mask & this.mask) == f.value
  }

  object Flags {
    sealed trait Companion[F <: Flag, FS <: Flags[F]] {
      def apply(mask: Int): FS
      def empty: FS = apply(Seq.empty)

      def apply(flags: Iterable[F]): FS = {
        apply(flags.foldLeft(0)((l, r) =>
          assert((r.mask & l) == 0, s"$r is not disjoint with $flags")
          l | r.value
        ))
      }
    }
  }

  object TypeFlags extends Flags.Companion[TypeFlag, TypeFlags]
  case class TypeFlags(mask: Int) extends Flags[TypeFlag] {
    override def toString: String =
      TypeFlag.values.filter(contains).mkString("[", ", ", "]")
  }

  object MethodFlags extends Flags.Companion[MethodFlag, MethodFlags]
  case class MethodFlags(mask: Int) extends Flags[MethodFlag] {
    override def toString: String =
      MethodFlag.values.filter(contains).mkString("[", ", ", "]")
  }

  object MethodRefFlags extends Flags.Companion[MethodRefFlag, MethodRefFlags]
  case class MethodRefFlags(mask: Int) extends Flags[MethodRefFlag] {
    override def toString: String =
      MethodRefFlag.values.filter(contains).mkString("[", ", ", "]")
  }

  object FieldFlags extends Flags.Companion[FieldFlag, FieldFlags]
  case class FieldFlags(mask: Int) extends Flags[FieldFlag] {
    override def toString: String =
      FieldFlag.values.filter(contains).mkString("[", ", ", "]")
  }

  // TODO move access kinds out of flags
  enum TypeFlag(val mask: Int) extends Flag {
    // TODO: Currently, uses masks from original format that tries to share the masks between types, fields and methods.
    //       That is unreasonable, since we can always reorder bits in runtime.
    //       The flag bits should be more compactly allocated.
    case PUBLIC    extends TypeFlag(0x0001)
    case FINAL     extends TypeFlag(0x0002)
    case ABSTRACT  extends TypeFlag(0x0004)
    case SEALED    extends TypeFlag(0x0008)
    case INTERFACE extends TypeFlag(0x0010)
    case LAMBDA    extends TypeFlag(0x0020)
    case RECORD    extends TypeFlag(0x0040)
    case CJN_AOT   extends TypeFlag(0x0080)
    case PATCH     extends TypeFlag(0x0100)
    case ENUM      extends TypeFlag(0x0200)
  }

  enum MethodFlag(val mask: Int, override val value: Int) extends Flag {
    case PUBLIC    extends MethodFlag(0x3, 0x0000)
    case PRIVATE   extends MethodFlag(0x3, 0x0001)
    case PROTECTED extends MethodFlag(0x3, 0x0002)

    case AOT          extends MethodFlag(0x0004, 0x0004)
    case FINAL        extends MethodFlag(0x0008, 0x0008)
    case FOREIGN      extends MethodFlag(0x0010, 0x0010)
    case ABSTRACT     extends MethodFlag(0x0020, 0x0020)
    case SRET         extends MethodFlag(0x0040, 0x0040)
    case VIRTUAL      extends MethodFlag(0x0080, 0x0080)
    case CJN_AOT      extends MethodFlag(0x0100, 0x0100)
    case PKG_INIT     extends MethodFlag(0x0200, 0x0200)
    case LIT_INIT     extends MethodFlag(0x0400, 0x0400)
    case HAS_OUTER_TI extends MethodFlag(0x0800, 0x0800)

    // enum on 0x1000, 0x2000, 0x4000, mask = 0x7000
    case STATIC         extends MethodFlag(0x7000, 0x1000 * 0) // default enum value
    case HAS_THIS_TI    extends MethodFlag(0x7000, 0x1000 * 1)
    case MUT            extends MethodFlag(0x7000, 0x1000 * 2) // has MUT <=> has extra parameter (not just source-level indicator)
    case REC_RECEIVER   extends MethodFlag(0x7000, 0x1000 * 3)
    case REF_RECEIVER   extends MethodFlag(0x7000, 0x1000 * 4)
    case PRIM_RECEIVER  extends MethodFlag(0x7000, 0x1000 * 5)
    case FPRIM_RECEIVER extends MethodFlag(0x7000, 0x1000 * 6)
  }

  enum MethodRefFlag(val mask: Int, override val value: Int) extends Flag {
    case SRET         extends MethodRefFlag(0x01, 0x01)
    case HAS_OUTER_TI extends MethodRefFlag(0x02, 0x02)
    case HAS_FTVARS   extends MethodRefFlag(0x04, 0x04)

    // enum on 0x8, 0x10, 0x20 bits, mask = 0x38
    case STATIC         extends MethodRefFlag(0x38, 0x8 * 0) // default enum value
    case HAS_THIS_TI    extends MethodRefFlag(0x38, 0x8 * 1)
    case MUT            extends MethodRefFlag(0x38, 0x8 * 2)
    case REC_RECEIVER   extends MethodRefFlag(0x38, 0x8 * 3)
    case REF_RECEIVER   extends MethodRefFlag(0x38, 0x8 * 4)
    case PRIM_RECEIVER  extends MethodRefFlag(0x38, 0x8 * 5)
    case FPRIM_RECEIVER extends MethodRefFlag(0x38, 0x8 * 6)

    case CJN_AOT      extends MethodRefFlag(0x40, 0x40)
  }

  enum FieldFlag(val mask: Int) extends Flag {
    case PUBLIC    extends FieldFlag(0x0001)
    case PRIVATE   extends FieldFlag(0x0002)
    case PROTECTED extends FieldFlag(0x0003)

    case STATIC   extends FieldFlag(0x0004)
    case FINAL    extends FieldFlag(0x0008)
    case VOLATILE extends FieldFlag(0x0010)
    case CJN_AOT  extends FieldFlag(0x0020)
  }

  case class CbcFile(bytecodeVersion: Int,
                     mainTypeName: Option[String],
                     fingerprint: Option[String],
                     cbcDeps: Option[String],
                     aotDeps: Option[String],
                     foreignLibs: Option[String],
                     types: Seq[Type],
                     extensions: Seq[Extension]) {

    /** The reference tables of the unit's machine code.
      *
      * A machine-code method names its callees by `slot_table` index, but the
      * indices are minted here rather than at parse time: which references
      * exist is only known once the whole file is built. This pass therefore
      * runs between `build()` and the writing of either artifact, assigns
      * every [[com.huawei.excelsior.jet.assembler.cbc.FuhTableSlot]] its index as
      * a side effect, and reports the resulting lists to both writers.
      *
      * The numbering is per table, per unit, and is independent of the `.cbc`
      * reference pools: an index is minted on a reference's first use, walking
      * methods in definition order and fixups in position order. `slot_table`
      * and `tramp_table` share the index, so a single count describes both and
      * the call site and the stub can never disagree on which slot they mean.
      */
    def aotUnitRefs: AotUnitRefs = {
      // The symbols the machine code reaches the tables through. Their identity
      // is all the assembler sees; the writer binds them to the object-file
      // symbols.
      val slotTable = new TableSymbol("slot_table")
      val trampTable = new TableSymbol("tramp_table")
      val funcs = mutable.LinkedHashMap.empty[Symbol, Int]

      val methods = aotMethods.zipWithIndex.map { (method, defIndex) =>
        val relocationTargets = method.aotCode.get.segment.getFixups collect { case f: SymbolFixup => f.target }
        val entries = relocationTargets collect { case slot: FuhTableSlot =>
          val index = funcs.getOrElseUpdate(slot.target, funcs.size)
          slot.bind(slotTable, index)
          AotUnitRefs.Entry(slot.target, index)
        }
        AotUnitRefs.MethodRefs(defIndex, method.aotCode.get.segment, entries.distinct.toIndexedSeq)
      }

      AotUnitRefs(fingerprint.getOrElse(""), slotTable, trampTable, methods, funcs.size)
    }

    /** Every machine-code method of the unit, in definition order.
      *
      * Types come before extensions because that is the order the `.cbc`
      * serialises them, so `def_table` stays cross-checkable against that file.
      */
    private def aotMethods: IndexedSeq[Method] = {
      val fromTypes = types.flatMap(_.methods)
      val fromExtensions = extensions.flatMap(_.methods)
      (fromTypes ++ fromExtensions).filter(_.aotCode.isDefined).toIndexedSeq
    }
  }

  sealed trait Named {
    def name: String
  }

  enum TypeEnumKind {
    case NotEnum
    case Union
    case Option0 // enum { Some(T); None }
    case Option1 // enum { None; Some(T) }
    case Primitive
  }

  case class Type(name: String,
                  superOrEnumType: Option[Signature],
                  flags: TypeFlags,
                  methods: Seq[Method],
                  fields: Seq[Field],
                  interfaces: Seq[Signature],
                  genericConstraints: Seq[Signature],
                  enumKind: TypeEnumKind,
                  unionFields: Seq[Signature] = Seq.empty) extends Named

  case class Extension(extendedType: Signature,
                       methods: Seq[Method],
                       interfaces: Seq[Signature],
                       genericConstraints: Seq[Signature])

  case class Method(name: String,
                    typeName: String,
                    signature: Signature,
                    code: Option[MethodCode],
                    flags: MethodFlags,
                    sourceFullName: Option[String],
                    sourceFile: Option[String],
                    linkageName: Option[String] = None,
                    genericParameters: Int = 0,
                    aotCode: Option[AotMethodCode] = None) extends Named

  case class Field(name: String,
                   fieldType: Signature,
                   flags: FieldFlags,
                   constValue: Option[(FieldTag, Long)]) extends Named

  case class MethodCode(segment: Segment,
                        sourceCodeInfo: SourceCodeInfo,
                        exTable: ExceptionTable,
                        liveness: LivenessInfoCollector.AllStates,
                        untypedStackSlotsCount: Int,
                        usedNonVolIRegsMask: Int,
                        usedNonVolFRegsMask: Int,
                        maxCalleeStackArgsCount: Int,
                        mayHaveNativeCalls: Boolean,
                        stackAllocatedTypeSigs: Seq[Signature],
                        variableSizeTypes: Seq[Signature])

  /** Machine code of a method whose body is compiled to native code by us,
    * instead of CBC bytecode (`MethodCode`). The two are mutually exclusive.
    */
  case class AotMethodCode(segment: Segment)

  case class MethodReference(name: String,
                             refType: Signature,
                             signature: Signature,
                             flags: MethodRefFlags,
                             aotData: Option[AotData] = None,
                             typeVars: Seq[Signature] = Seq.empty) extends BytecodeReference

  sealed trait FieldReference extends BytecodeReference
  sealed trait FieldReferenceWithType extends FieldReference {
    def refType: Signature
    def fieldType: Signature
  }
  case class SingleFieldReference(refType: Signature, name: String, fieldType: Signature,
                                  aotData: Option[AotData] = None) extends FieldReferenceWithType
  case class ConstIndexFieldReference(refType: Signature, idx: Int, fieldType: Signature) extends FieldReferenceWithType
  case class MultiFieldReference(subRefs: Seq[FieldReferenceWithType]) extends FieldReferenceWithType {
    def refType = subRefs.head.refType
    def fieldType = subRefs.last.fieldType
  }
  case class NoneFieldReference(sig: Signature = BuiltinSignature.Void) extends FieldReference // TODO specify more

  sealed trait AotData
  case class DirectCallAotData(linkageName: String) extends AotData
  case class VirtualCallAotData(vnum: Int, extDefNum: Int) extends AotData
  case class InterfaceCallAotData(inum: Int) extends AotData
  case class StaticFieldAotData(linkageName: String) extends AotData
  case class InstanceFieldAotData(ordinal: Int) extends AotData

  case class IndexedAotData(index: Index, aotData: AotData)

  trait Builder {
    def newTypeBuilder(): Type.Builder
    def newExtensionBuilder(): Extension.Builder
    def setBytecodeVersion(version: Int): Unit
    def setMainTypeName(name: String): Unit
    def setFingerprint(fingerprint: String): Unit
    def addCbcDeps(libs: String): Unit
    def addAotDeps(libs: String): Unit
    def addForeignLibs(libs: String): Unit
    def build(): CbcFile  }

  object Type {
    trait Builder {
      def setName(name: String): Unit
      def getName: Option[String]
      def setSuperOrEnumType(signature: Signature): Unit
      def setInterfaces(interfaces: Seq[Signature]): Unit
      def setUnionFields(fields: Seq[Signature]): Unit
      def setEnumKind(enumKind: TypeEnumKind): Unit
      def setGenericConstraints(genericConstraints: Seq[Signature]): Unit
      def addFlag(flag: TypeFlag): Unit

      // The order of fields and methods are defined by the order,
      // in which corresponding builders were created.
      def newMethodBuilder(): Method.Builder
      def newFieldBuilder(): Field.Builder
    }
  }

  object Extension {
    trait Builder {
      def setExtendedType(signature: Signature): Unit
      def setInterfaces(interfaces: Seq[Signature]): Unit
      def setGenericConstraints(genericConstraints: Seq[Signature]): Unit

      // The order of methods are defined by the order,
      // in which corresponding builders were created.
      def newMethodBuilder(): Method.Builder
    }
  }

  object Method {
    trait Builder {
      def setName(name: String): Unit
      def setTypeName(typeName: String): Unit
      def setSignature(signature: Signature): Unit
      def getCodeBuilder(): MethodCode.Builder
      def setAotSegment(segment: Segment): Unit
      def addFlag(flag: MethodFlag): Unit
      def setSourceFullName(linkageName: String): Unit
      def setLinkageName(fullName: String): Unit
      def setSourceFile(fileName: String): Unit
      def setGenericParamCount(n: Int): Unit

      def +=(flag: MethodFlag): Unit = addFlag(flag)
    }
  }

  object MethodCode {
    trait Builder {
      def setSegment(segment: Segment): Unit
      def setExceptionTable(exTable: ExceptionTable): Unit
      def setSourceCodeInfo(sourceCodeInfo: SourceCodeInfo): Unit
      def setLiveness(liveness: LivenessInfoCollector.AllStates): Unit
      def setUntypedStackSlotsCount(untypedStackSlotsCount: Int): Unit
      def setUsedNonVolIRegsMask(usedNonVolIRegsMask: Int): Unit
      def setUsedNonVolFRegsMask(usedNonVolFRegsMask: Int): Unit
      def setMaxCalleeStackArgsCount(maxCalleeStackArgsCount: Int): Unit
      def setMayHaveNativeCalls(mayHaveNativeCalls: Boolean): Unit
      def setStackAllocatedTypeSigs(stackAllocatedTypeSigs: Seq[Signature]): Unit
      def setVariableSizeTypes(variableSizeTypes: Seq[Signature]): Unit
    }
  }

  object Field {
    trait Builder {
      def setName(name: String): Unit
      def setFieldType(signature: Signature): Unit
      def addFlag(flag: FieldFlag): Unit
      def setConstValue(tag: FieldTag, value: Long): Unit
    }
  }
}

private class CbcFileFormatBuilder extends CbcFileFormat.Builder {
  private val typeBuilders = ArrayBuffer.empty[TypeBuilder]
  private val extensionBuilders = ArrayBuffer.empty[ExtensionBuilder]

  private var bytecodeVersion: Int = 0
  private var mainTypeName: String = _
  private var fingerprint: String = _
  private var cbcDeps: String = _
  private var aotDeps: String = _
  private var foreignLibs: String = _

  override def setBytecodeVersion(version: Int): Unit = this.bytecodeVersion = version
  override def setMainTypeName(name: String): Unit = this.mainTypeName = name
  override def setFingerprint(fingerprint: String): Unit = this.fingerprint = fingerprint

  override def addCbcDeps(deps: String): Unit = {
    if (cbcDeps == null) {
      cbcDeps = deps
    } else {
      cbcDeps = s"$cbcDeps:$deps"
    }
  }

  override def addAotDeps(deps: String): Unit = {
    if (aotDeps == null) {
      aotDeps = deps
    } else {
      aotDeps = s"$aotDeps:$deps"
    }
  }

  override def addForeignLibs(libs: String): Unit = {
    if (foreignLibs == null) {
      foreignLibs = libs
    } else {
      foreignLibs = s"$foreignLibs:$libs"
    }
  }

  override def newTypeBuilder(): CbcFileFormat.Type.Builder = {
    val builder = new TypeBuilder()
    typeBuilders += builder
    builder
  }

  override def newExtensionBuilder(): CbcFileFormat.Extension.Builder = {
    val builder = new ExtensionBuilder()
    extensionBuilders += builder
    builder
  }

  override def build(): CbcFile = CbcFile(
    bytecodeVersion = bytecodeVersion,
    mainTypeName = Option(mainTypeName),
    fingerprint = Option(fingerprint),
    cbcDeps = Option(cbcDeps),
    aotDeps = Option(aotDeps),
    foreignLibs = Option(foreignLibs),
    types = typeBuilders.toSeq.map(_.build()),
    extensions = extensionBuilders.toSeq.map(_.build())
  )

  private class TypeBuilder extends CbcFileFormat.Type.Builder {
    private val methodBuilders = ArrayBuffer.empty[MethodBuilder]
    private val fieldBuilders = ArrayBuffer.empty[FieldBuilder]

    private var name: String = _
    private var superOrEnumType: Signature = _
    private var flags: Int = 0
    private var interfaces: Seq[Signature] = Seq.empty
    private var genericConstraints: Seq[Signature] = Seq.empty
    private var unionFields: Seq[Signature] = Seq.empty
    private var enumKind: TypeEnumKind = NotEnum

    override def setName(name: String): Unit = this.name = name
    override def getName: Option[String] = Option(name)
    override def setSuperOrEnumType(tpe: Signature): Unit = this.superOrEnumType = tpe
    override def setInterfaces(interfaces: Seq[Signature]): Unit = this.interfaces = interfaces
    override def setGenericConstraints(genericConstraints: Seq[Signature]): Unit = this.genericConstraints = genericConstraints

    override def setUnionFields(fields: Seq[Signature]): Unit = this.unionFields = fields
    override def setEnumKind(enumKind: TypeEnumKind): Unit = this.enumKind = enumKind

    override def addFlag(flag: TypeFlag): Unit = {
      flags |= flag.mask
    }

    override def newMethodBuilder(): Method.Builder = {
      val builder = new MethodBuilder
      methodBuilders += builder
      builder
    }

    override def newFieldBuilder(): Field.Builder = {
      val builder = new FieldBuilder
      fieldBuilders += builder
      builder
    }

    def build(): CbcFileFormat.Type = Type(
      name = name.nn,
      superOrEnumType = Option(superOrEnumType),
      flags = TypeFlags(flags), // TODO: consistency check
      methods = methodBuilders.toSeq.map(_.build()),
      fields = fieldBuilders.toSeq.map(_.build()),
      interfaces = interfaces,
      genericConstraints = genericConstraints,
      enumKind = enumKind,
      unionFields = unionFields
    )
  }

  private class ExtensionBuilder extends CbcFileFormat.Extension.Builder {
    private val methodBuilders = ArrayBuffer.empty[MethodBuilder]

    private var extendedType: Signature = _
    private var interfaces: Seq[Signature] = Seq.empty
    private var genericConstraints: Seq[Signature] = Seq.empty

    override def setExtendedType(tpe: Signature): Unit = this.extendedType = tpe
    override def setInterfaces(interfaces: Seq[Signature]): Unit = this.interfaces = interfaces
    override def setGenericConstraints(genericConstraints: Seq[Signature]): Unit = this.genericConstraints = genericConstraints

    override def newMethodBuilder(): Method.Builder = {
      val builder = new MethodBuilder
      methodBuilders += builder
      builder
    }

    def build(): CbcFileFormat.Extension = Extension(
      extendedType = extendedType,
      methods = methodBuilders.toSeq.map(_.build()),
      interfaces = interfaces,
      genericConstraints = genericConstraints,
    )
  }

  private class MethodBuilder extends CbcFileFormat.Method.Builder {
    private var name: String = _
    private var typeName: String = _
    private var signature: Signature = _
    private var codeBuilder: Option[MethodCodeBuilder] = None
    private var aotSegment: Option[Segment] = None
    private var flags = mutable.ArrayBuffer.empty[MethodFlag]
    private var linkageName: Option[String] = None
    private var sourceFullName: Option[String] = None
    private var sourceFile: Option[String] = None
    private var genericParamCount: Int = 0

    override def setName(name: String): Unit = this.name = name

    override def setTypeName(typeName: String): Unit = this.typeName = typeName
    override def setSignature(signature: Signature): Unit = this.signature = signature.ensuring(_.isInstanceOf[Functional])

    override def getCodeBuilder(): MethodCodeBuilder = {
      if (codeBuilder.isEmpty) {
        codeBuilder = Some(new MethodCodeBuilder)
      }
      codeBuilder.get
    }

    override def addFlag(flag: MethodFlag): Unit = {
      flags += flag
    }

    override def setLinkageName(fullName: String): Unit = this.linkageName = Some(fullName)
    override def setAotSegment(segment: Segment): Unit = this.aotSegment = Some(segment)
    override def setSourceFullName(linkageName: String): Unit = this.sourceFullName = Some(linkageName)
    override def setSourceFile(fileName: String): Unit = this.sourceFile = Some(fileName)
    override def setGenericParamCount(n: Int): Unit = this.genericParamCount = n

    def build(): CbcFileFormat.Method = Method(
      name = name.nn,
      typeName = if typeName != null then typeName else "",
      signature = signature.nn,
      code = codeBuilder.map(_.build()),
      flags = MethodFlags(flags),
      sourceFullName = sourceFullName,
      sourceFile = sourceFile,
      linkageName = linkageName,
      genericParameters = genericParamCount,
      aotCode = aotSegment.map(AotMethodCode.apply)
    )
  }
  
  private class MethodCodeBuilder extends CbcFileFormat.MethodCode.Builder {
    private var segment: Segment = _
    private var sourceCodeInfo = SourceCodeInfo(Seq.empty)
    private var exTable: ExceptionTable = ExceptionTable(Seq.empty)
    private var liveness: LivenessInfoCollector.AllStates = _
    private var untypedStackSlotsCount: Int = 0
    private var usedNonVolIRegsMask: Int = 0
    private var usedNonVolFRegsMask: Int = 0
    private var maxCalleeStackArgsCount: Int = 0
    private var mayHaveNativeCalls: Boolean = false
    private var stackAllocatedTypeSigs: Seq[Signature] = Seq.empty
    private var variableSizeTypes: Seq[Signature] = Seq.empty

    def setSegment(segment: Segment): Unit = { this.segment = segment }
    def setSourceCodeInfo(sourceCodeInfo: SourceCodeInfo): Unit = { this.sourceCodeInfo = sourceCodeInfo }
    def setExceptionTable(exTable: ExceptionTable): Unit = { this.exTable = exTable }
    def setLiveness(liveness: LivenessInfoCollector.AllStates): Unit = { this.liveness = liveness }
    def setUntypedStackSlotsCount(untypedStackSlotsCount: Int): Unit = { this.untypedStackSlotsCount = untypedStackSlotsCount }
    def setUsedNonVolIRegsMask(usedNonVolIRegsMask: Int): Unit = { this.usedNonVolIRegsMask = usedNonVolIRegsMask }
    def setUsedNonVolFRegsMask(usedNonVolFRegsMask: Int): Unit = { this.usedNonVolFRegsMask = usedNonVolFRegsMask }
    def setMaxCalleeStackArgsCount(maxCalleeStackArgsCount: Int): Unit = { this.maxCalleeStackArgsCount = maxCalleeStackArgsCount }
    def setMayHaveNativeCalls(mayHaveNativeCalls: Boolean): Unit = { this.mayHaveNativeCalls = mayHaveNativeCalls }
    def setStackAllocatedTypeSigs(stackAllocatedTypeSigs: Seq[Signature]): Unit = { this.stackAllocatedTypeSigs = stackAllocatedTypeSigs }
    def setVariableSizeTypes(variableSizeTypes: Seq[Signature]): Unit = { this.variableSizeTypes = variableSizeTypes }

    def build(): CbcFileFormat.MethodCode = MethodCode(segment, sourceCodeInfo, exTable, liveness, untypedStackSlotsCount,
      usedNonVolIRegsMask, usedNonVolFRegsMask, maxCalleeStackArgsCount,
      mayHaveNativeCalls, stackAllocatedTypeSigs, variableSizeTypes)
  }

  private class FieldBuilder extends CbcFileFormat.Field.Builder {
    private var name: String = _
    private var fieldType: Signature = _
    private var flags: Int = 0
    private var constValue: Option[(FieldTag, Long)] = None

    override def setName(name: String): Unit = this.name = name
    override def setFieldType(signature: Signature): Unit = this.fieldType = signature

    override def addFlag(flag: FieldFlag): Unit = {
      flags |= flag.mask
    }

    override def setConstValue(tag: FieldTag, value: Long): Unit = this.constValue = Some(tag, value)

    def build(): CbcFileFormat.Field = Field(
      name = name.nn,
      fieldType = fieldType.nn,
      flags = FieldFlags(flags),
      constValue
    )
  }
}
