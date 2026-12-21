/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.compiler.chir

import com.huawei.excelsior.common.CodeHelpers.{notImplemented, shouldNotReachHere}
import com.huawei.excelsior.jet.common.XString.xstr
import com.huawei.excelsior.jet.compiler.cbc.CBCFileGenerator
import com.huawei.excelsior.jet.compiler.chir.CHIR.{Attribute, CustomTypeDef, GenericType}
import com.huawei.excelsior.jet.compiler.chir.EnumKind.ZeroSized
import com.huawei.excelsior.jet.compiler.ir.Modifiers
import com.huawei.excelsior.jet.compiler.ir.Modifiers.Modifier.*
import com.huawei.excelsior.jet.compiler.options.BoolOption
import com.huawei.excelsior.jet.compiler.symlevel.SignatureType.LocalTypeVariable
import com.huawei.excelsior.jet.compiler.symlevel.Type.asClassTypeOpt
import com.huawei.excelsior.jet.compiler.symlevel.{GenericInfo, MethodSignature, SignatureType, ClassType as SymClassType, Type as SymType}
import com.huawei.excelsior.jet.compiler.types.Approximation.CC
import com.huawei.excelsior.jet.compiler.types.CompiledType
import com.huawei.excelsior.jet.compiler.types.ReferenceTypes.ReferenceType
import com.huawei.excelsior.jet.compiler.{Environment, TypeProvider}
import com.huawei.excelsior.jet.util.{Closure, ScalaCollections}

import scala.PartialFunction.{cond, condOpt}
import scala.annotation.tailrec
import scala.collection.mutable

/** Provides resolving utilities to/from [[PackageFormat]] entities.
  *
  * @author liontiger
  */
class CHIRResolver(val pkg: CHIR.Package, private val env: Environment) {
  private implicit val typeProvider: TypeProvider = env.getTypeProvider

  private val symTypeByTable = mutable.HashMap.empty[CHIR.Type | CHIR.CustomTypeDef, SymType]
  def symType(v: CHIR.Type | CHIR.CustomTypeDef): Option[SymType] = symTypeByTable.get(v) orElse {
    val res = (v: @unchecked) match {
      case v: CHIR.CustomTypeDef => findClass(symName(v))
      case v: CHIR.CustomType => symType(v.typeDef)
      case v: CHIR.RefType => symType(v.baseType)
    }

    for (t <- res) {
      assert(t != null, s"unexpected Some(null) while resolving symlevel type")
      symTypeByTable(v) = t
    }

    res
  }

  def sourceFullName(v: CHIR.Func): Option[String] = {
    syntheticName(v).orElse(Option(v.srcCodeIdentifier)).filter(_.nonEmpty)
  }

  private def syntheticName(v: CHIR.Func): Option[String] = condOpt(v.identifier) {
    // rename main-related functions to let interpreter start from "main" entry point
    case "@user.main" => "user.main.invoke"
    case CHIRCJEntryGenerator.cjEntryName => "main"
    case _ if v.kind == CHIR.Func.Kind.MainEntry => "user.main"
  }

  private def isLocalClassSpecialization(d: CHIR.CustomTypeDef): Boolean = d match {
    // interfaces are not instantiated, structs and enums are marked INTERNAL, so only classes are handled here
    case d: CHIR.ClassDef =>
      val genericDef = d.tpe.typeDef // specialization and generic class have separate import flags
      // when cjc generates generic instantiated classes, it sets GENERIC_INSTANTIATED tag, but does not set IMPORTED tag
      d.isClass && !isImported(d) && !d.attributes.contains(Attribute.NonRecompile) &&
        genericDef.attributes.contains(Attribute.Generic) && isImported(genericDef) && genericDef.packageName != pkg.name
    case _ => false
  }

  def symName(v: CHIR.CustomTypeDef | CHIR.CustomType | CHIR.GlobalVar | CHIR.FuncSig): String = {
    def typeDefName(v: CHIR.CustomTypeDef): String = {
      val srcName = v.srcCodeIdentifier
      // Lambda implementation classes ($Cl/$Cw/$Cf) carry no package in their
      // mangled identifier and no source name, so identically-named but
      // structurally different lambdas from different packages would otherwise
      // collapse into a single class. Qualify them by package, mirroring the
      // package-qualified `.ti` symbol used by the native backend. Closure super
      // classes ($Ci/$Cg) are intentionally left unqualified: their name already
      // encodes the full functional type and they are shared across packages.
      val suffix = if (isLambda(v.tpe)) {
        s"$$pkg$$${pkg.name}$$"
      } else if (env.enabled(BoolOption.CbcOnly) && isGenericInstantiated(v) &&
          (v.isInternal || isLocalClassSpecialization(v))) {
        // each CBC can define a different subset of the specialization's methods
        CBCFileGenerator.localNameSuffix
      } else {
        ""
      }
      // Private types are not externally visible, so their source identifier is not a
      // unique external name. Mimic the native backend and use the package-qualified
      // mangled identifier (e.g. `default:_CN7defaultU000000045ZxZt1PE`), which is what
      // the `.ti` symbol and the runtime type name are built from.
      val isPrivate = v.attributes.contains(CHIR.Attribute.Private)
      if (isPrivate) {
        val prefix = if isLambda(v.tpe) then "" else s"${v.packageName}:"
        prefix + v.identifier.stripPrefix("@") + suffix
      } else if (srcName.isEmpty || isGenericInstantiated(v)) {
        v.identifier.stripPrefix("@") + suffix
      } else {
        s"${v.packageName}:$srcName"
      }
    }

    def funcName(v: CHIR.Func): String = {
      val vnames = findVTableMethods(v).map(_.name)
      if (vnames.isEmpty) {
        syntheticName(v).getOrElse(v.identifier.stripPrefix("@"))
      } else {
        ScalaCollections.uniqueValue(vnames) getOrElse {
          def msg = s"${v.identifier} -> ${vnames.toSet}"
          assert(isOperator(v), msg)
          assert(vnames.forall(name => Seq('~', '&', '%').contains(name.charAt(0))), msg)
          ScalaCollections.uniqueValue(vnames.map(_.tail)) getOrElse {
            shouldNotReachHere(msg)
          }
        }
      }
    }

    def globalVarName(v: CHIR.GlobalVar): String = {
      val srcName = v.srcCodeIdentifier
      if (srcName.isEmpty) {
        // TODO: Check whether this could happen
        v.identifier.stripPrefix("@")
      } else {
        val suffix = if (isGenericInstantiated(v)) {
          val id = v.id
          // TODO: Check whether this needed
          assert(id > 0)
          s"$$instantiated$$${pkg.name}$$$id"
        } else {
          ""
        }
        srcName + suffix
      }
    }

    ((v: @unchecked) match {
      case v: CHIR.StructDef => typeDefName(v)
      case v: CHIR.CustomType => symName(v.typeDef)
      case v: CHIR.ClassDef => typeDefName(v)
      case v: CHIR.EnumDef => typeDefName(v) // TODO: support proper Enum
      case v: CHIR.ExtendDef => typeDefName(v)
      case v: CHIR.Func => funcName(v)
      case v: CHIR.GlobalVar => globalVarName(v)
      case v: CHIR.FuncSig => v.name
    }) ensuring (_.nonEmpty)
  }

  def linkageName(v: CHIR.Func | CHIR.GlobalVar | CHIR.InstanceVar): String = v match {
    case v: CHIR.Func => v.identifier.stripPrefix("@")
    case v: CHIR.GlobalVar => v.identifier.stripPrefix("@")
    case v: CHIR.InstanceVar => null
  }

  def mutWithoutTI(name: String): String = {
    name + "$withoutTI"
  }

  def functionSig(m: CHIR.Func, hasReceiver: Boolean): (MethodSignature, Option[SignatureType], Boolean, Boolean) = {
    val (sig, rcv, isCFunc, hasVarArg) = functionSig(m.tpe, hasReceiver)
    if (isGlobalGenericLambdaFunc(m)) {
      val cparams = Seq.tabulate(m.genericTypeParams.size)(SignatureType.LocalTypeVariable.apply)
      val lparams = Seq.empty
      val lsig = sig.instantiate(cparams, lparams)
      (lsig, rcv, isCFunc, hasVarArg)
    } else {
      (sig, rcv, isCFunc, hasVarArg)
    }
  }

  def functionSig(funcType: CHIR.FuncType, hasReceiver: Boolean): (MethodSignature, Option[SignatureType], Boolean, Boolean) = {
    val (receiverType, paramTypes) = if hasReceiver then (Some(funcType.receiverType), funcType.paramTypesWithoutReceiver) else (None, funcType.paramTypes)
    (MethodSignature(typeSig(funcType.returnType), paramTypes.map(typeSig)), receiverType.map(typeSig), funcType.isC, funcType.hasVarArg)
  }

  def typeSig(tpe: CHIR.Type): SignatureType = {
    import SignatureType.*

    tpe match {
      case t: CHIR.BoxType =>
        val base = typeSig(t.baseType)
        if (base.isTraceableReference && !base.isInstanceOf[OptionLikeEnum]) base else Box(base)

      case CHIR.BuiltinType.Rune => UnicodeChar32
      case CHIR.BuiltinType.Boolean => Boolean
      case CHIR.BuiltinType.Void => Void
      case CHIR.BuiltinType.Unit => Unit
      case CHIR.BuiltinType.Nothing => Nothing
      case CHIR.BuiltinType.Int8 => Int8
      case CHIR.BuiltinType.Int16 => Int16
      case CHIR.BuiltinType.Int32 => Int32
      case CHIR.BuiltinType.Int64 => Int64
      case CHIR.BuiltinType.IntNative => AddrInt
      case CHIR.BuiltinType.UInt8 => UInt8
      case CHIR.BuiltinType.UInt16 => UInt16
      case CHIR.BuiltinType.UInt32 => UInt32
      case CHIR.BuiltinType.UInt64 => UInt64
      case CHIR.BuiltinType.UIntNative => AddrUInt
      case CHIR.BuiltinType.Float16 => Float16
      case CHIR.BuiltinType.Float32 => Float32
      case CHIR.BuiltinType.Float64 => Float64
      case CHIR.BuiltinType.CString => BString
      case CHIR.BuiltinType.This => ThisTypeInfo

      case t: CHIR.ClassType =>
        val params = t.genericTypeParams.map(typeSig)
        if (params.nonEmpty) InstantiatedReference(symName(t), params) else Reference(symName(t), jbc = false)
      case t: CHIR.CPointerType =>
        CPointer(typeSig(t.elementType))
      case t: CHIR.EnumType =>
        enumKind(t.typeDef) match {
          case EnumKind.ZeroSized =>
            ZeroSizedEnum(symName(t), t.genericTypeParams.map(typeSig))
          case EnumKind.PrimitiveBased =>
            PrimitiveBasedEnum(symName(t), t.genericTypeParams.map(typeSig))
          case EnumKind.OptionLike(base) =>
            val params = t.genericTypeParams.map(typeSig)
            val baseSig = base match {
              case _: CHIR.RefType =>
                // Erase immediately to avoid infinite recursion.
                ReferenceType.cangjieStdCoreObjectSig
              case _ =>
                typeSig(base).instantiate(params, Seq.empty)
            }
            OptionLikeEnum(symName(t), params, baseSig)
          case EnumKind.UnionBased =>
            UnionBasedEnum(symName(t), t.genericTypeParams.map(typeSig))
          case EnumKind.ClassBased =>
            ClassBasedEnum(symName(t), t.genericTypeParams.map(typeSig))
        }
      case t: CHIR.FuncType if t.isC =>
        CPointer(MethodSignature(t.paramTypes.map(typeSig): _*)(typeSig(t.returnType)))
      case t: CHIR.FuncType =>
        notImplemented("FuncType")
      case t: CHIR.GenericType =>
        typeVariableSig(t)
      case t: CHIR.RefType =>
        typeSig(t.baseType) // TODO: do we need to distinguish?
      case t: CHIR.RawArrayType =>
        Seq.iterate(typeSig(t.elementType), t.dimension.toInt + 1)(CangjieArray.apply).last
      case t: CHIR.StructType =>
        val params = t.genericTypeParams.map(typeSig)
        if (params.nonEmpty) InstantiatedRecord(symName(t), params) else Record(symName(t))
      case t: CHIR.VArrayType =>
        VArray(typeSig(t.elementType), t.size)
      case t: CHIR.TupleType =>
        Tuple(t.fieldTypes.map(typeSig))
    }
  }

  @tailrec
  private def withGenericParams[T](v: CHIR.CustomTypeDef | CHIR.Type | CHIR.FuncSig)(action: Seq[CHIR.Type] => T): T = (v: @unchecked) match {
    case v: CHIR.ExtendDef => action(v.genericTypeParams)
    case v: CHIR.CustomTypeDef => action(v.tpe.asInstanceOf[CHIR.CustomType].genericTypeParams)
    case v: CHIR.CustomType => withGenericParams(v.typeDef)(action)
    case v: CHIR.RefType => withGenericParams(v.baseType)(action)
    case CHIR.BuiltinType.This => action(Seq.empty)
    case v: CHIR.Func => action(v.genericTypeParams)
    case v: CHIR.FuncSig => action(v.genericTypeParams)
  }

  def genericInfo(v: CHIR.CustomTypeDef | CHIR.Func): GenericInfo = withGenericParams(v) { params =>
    val constraints = for ((t, i) <- params.zipWithIndex) yield {
      val upperBounds = t match {
        case t: CHIR.GenericType => t.upperBounds.map(typeSig)
        case _ => Seq.empty
      }
      GenericInfo.Constraint(LocalTypeVariable(i), upperBounds)
    }

    if (constraints.nonEmpty) {
      GenericInfo(constraints)
    } else {
      GenericInfo.none
    }
  }

  // Keys - wrapped methods, values - wrappers
  private lazy val wrappedMethodsCache: collection.Map[CHIR.Func, Seq[CHIR.Func]] = {
    val cache = mutable.HashMap.empty[CHIR.Func, Seq[CHIR.Func]]

    pkg.values foreach {
      case wrapper: CHIR.Func =>
        for (f <- getWrappedMethod(wrapper)) {
          val wrappers = cache.getOrElse(f, Seq.empty)
          cache(f) = wrapper +: wrappers
        }
      case _ =>
    }

    cache
  }

  def getMethodWrappers(f: CHIR.Func): Seq[CHIR.Func] = {
    wrappedMethodsCache.getOrElse(f, Seq.empty)
  }

  def getWrappedMethod(f: CHIR.Func): Option[CHIR.Func] = {
    val ms = f.annotations.collect { case m: CHIR.WrappedRawMethod => m.rawMethod }
    assert(ms.size <= 1, ms)
    ScalaCollections.singleton(ms)
  }

  private lazy val vtableMethods: collection.Map[CHIR.Func, Seq[CHIR.VMethod]] = {
    val cache = mutable.HashMap.empty[CHIR.Func, Seq[CHIR.VMethod]]

    for (m <- pkg.typeDefs.flatMap(_.vtables).flatMap(_.vMethods)) {
      val f = m.instance
      val methods = cache.getOrElse(f, Seq.empty)
      cache(f) = m +: methods
    }

    cache
  }

  def findVTableMethods(f: CHIR.Func): Seq[CHIR.VMethod] = {
    vtableMethods.getOrElse(f, Seq.empty)
  }

  private def enclosingClosureClass(f: CHIR.Func): Option[CHIR.CustomTypeDef] =
    if (f.declaringDef.nonEmpty) None
    else f.tpe.paramTypes.headOption.flatMap {
      case r: CHIR.RefType => r.baseType match {
        case c: CHIR.CustomType if isLambda(c) => Some(c.typeDef)
        case _ => None
      }
      case _ => None
    }

  private lazy val typeVarCache: collection.Map[CHIR.GenericType, SignatureType.TypeVariable] = {
    val cache = mutable.HashMap.empty[CHIR.GenericType, SignatureType.TypeVariable]

    def fillTypeVars(gTypes: Seq[CHIR.GenericType], local: Boolean): Unit = {
      for ((genericType, i) <- gTypes.zipWithIndex) {
        val typeVar = if (local) SignatureType.LocalTypeVariable(i) else SignatureType.ClassTypeVariable(i)
        assert(!cache.contains(genericType) || cache(genericType) == typeVar, genericType.identifier)
        cache(genericType) = typeVar
      }
    }

    for (d <- pkg.typeDefs) {
      val gTypes = d match {
        case d: CHIR.ExtendDef => d.genericTypeParams
        case d: CHIR.CustomTypeDef if isGenericInstantiated(d) => Seq.empty
        case d: CHIR.CustomTypeDef => d.tpe.asInstanceOf[CHIR.CustomType].genericTypeParams collect {
          case t: CHIR.GenericType => t
        }
      }
      fillTypeVars(gTypes, local = false)
    }
    pkg.values foreach {
      case d: CHIR.Func =>
        // For some unknown reason cjc might create generic lambda functions as global functions
        // with generic type params from lambda class, instead of creating independent generic param types
        // for this global function, like it should do for any other regular global function.
        if (!isGlobalGenericLambdaFunc(d)) {
          fillTypeVars(d.genericTypeParams, local = true)
        }
      case _ =>
    }
    cache
  }

  private def isGlobalGenericLambdaFunc(f: CHIR.Func): Boolean = {
    f.genericTypeParams.exists(p => p.identifier.startsWith("$Cl"))
  }

  private def typeVariableSig(t: CHIR.GenericType): SignatureType.TypeVariable = {
    typeVarCache.getOrElse(t, shouldNotReachHere(t.identifier))
  }

  def findClass(className: String): Option[SymClassType] = {
    Option(typeProvider.findClass(xstr(className), loadPDB = true))
  }

  def symModifiers(a: CHIR.HasAttributes): Modifiers = {
    var mods = Modifiers.EMPTY

    a.attributes.foreach {
      case CHIR.Attribute.Public => mods += PUBLIC
      case CHIR.Attribute.Protected => mods += PROTECTED
      case CHIR.Attribute.Private => mods += PRIVATE
//      case CHIR.Attribute.Virtual => // TODO: support
      case CHIR.Attribute.Sealed => mods += CJ_SEALED
      case CHIR.Attribute.Abstract => mods += ABSTRACT
      case CHIR.Attribute.Readonly => mods += FINAL
      case CHIR.Attribute.Mut => mods += CJ_MUT
      case CHIR.Attribute.Redef => mods += CJ_REDEF
      case CHIR.Attribute.Override => mods += CJ_OVERRIDE
      case CHIR.Attribute.Foreign => mods += CJ_FOREIGN
      case CHIR.Attribute.Static => mods -= FINAL; mods += STATIC
      case _ => // do nothing
    }

    mods
  }

  def isGenericInstantiated(t: CHIR.HasAttributes): Boolean = {
    t.attributes.contains(CHIR.Attribute.GenericInstantiated)
  }

  def isOperator(f: CHIR.Func): Boolean = {
    f.attributes.contains(CHIR.Attribute.Operator)
  }

  def isOverflowOperator(f: CHIR.Func): Boolean = {
    isOperator(f) && (symName(f) match {
      case "+" | "-" | "*" | "/" => true
      case _ => false
    })
  }

  def isImported(t: CHIR.CustomTypeDef | CHIR.Func | CHIR.GlobalVar): Boolean = {
    val (attrs, isFunctionalTypeBase) = t match {
      case t: CHIR.CustomTypeDef => (t.attributes, isFunctionalType(t) && !isLambda(t.tpe))
      case t: (CHIR.Func | CHIR.GlobalVar)  => (t.attributes, false)
    }
    attrs.contains(CHIR.Attribute.Imported) || isFunctionalTypeBase
  }

  /**
   * Sorts out redundant functions marked by diff-tool.
   * For example, the global functions are referenced from vtable.
   */
  def isDeadFunction(f: CHIR.Func): Boolean = {
    f.attributes.contains(Attribute.Unreachable)
  }

  /** Abstract method that FE changed to global (still abstract) function. */
  def isGlobalAbstractFunc(f: CHIR.Func): Boolean = {
    f.declaringDef.isEmpty && f.attributes.contains(CHIR.Attribute.Abstract)
  }

  private def isFunctionalType(t: CHIR.CustomTypeDef): Boolean = {
    t.annotations exists isAutoEnv
  }

  private def isLambda(t: CHIR.Type): Boolean = t match {
    case t: CHIR.CustomType =>
      val ident = t.typeDef.identifier.stripPrefix("@")
      ident.startsWith("$Cl") || ident.startsWith("$Cw") || ident.startsWith("$Cf")
    case _ => false
  }

  private def isAutoEnv(x: CHIR.Annotation): Boolean = cond(x) {
    case x: CHIR.IsAutoEnvClass => x.value
  }

  private def isZST(t: CHIR.Type): Boolean = t match {
    case CHIR.BuiltinType.Void | CHIR.BuiltinType.Unit | CHIR.BuiltinType.Nothing => true
    case t: CHIR.TupleType => t.fieldTypes.forall(isZST)
    case t: CHIR.VArrayType => isZST(t.elementType)
    case t: CHIR.StructType => t.typeDef.instanceVars.forall(i => isZST(i.tpe))
    case t: CHIR.EnumType => enumKind(t.typeDef) == EnumKind.ZeroSized
    case _ => false
  }

  @tailrec
  private def isReferenceType(t: CHIR.Type): Boolean = t match {
    case CHIR.BuiltinType.This => true
    case _: (CHIR.BoxType | CHIR.RawArrayType | CHIR.ClassType) => true
    case t: CHIR.RefType => isReferenceType(t.baseType)
    case t: CHIR.EnumType =>
      enumKind(t.typeDef) match {
        case EnumKind.OptionLike(base) => isReferenceType(base)
        case EnumKind.ClassBased => true
        case _ => false
      }
    case _ => false
  }

  private def isTraceableStruct(t: CHIR.Type): Boolean = t match {
    case t: CHIR.TupleType => t.fieldTypes.exists(p => isReferenceType(p) || isTraceableStruct(p))
    case t: CHIR.VArrayType => isReferenceType(t.elementType) || isTraceableStruct(t.elementType)
    case t: CHIR.StructType => t.typeDef.instanceVars.exists(i => isReferenceType(i.tpe) || isTraceableStruct(i.tpe))
    case t: CHIR.EnumType => enumKind(t.typeDef) match {
      case EnumKind.OptionLike(base) => isTraceableStruct(base)
      case _ => false
    }
    case _ => false
  }

  private val enumKindByEnumDef = mutable.HashMap.empty[CHIR.EnumDef, EnumKind]
  def enumKind(enumDef: CHIR.EnumDef): EnumKind = enumKindByEnumDef.getOrElseUpdate(enumDef, {
    val ctorSigs = enumDef.ctors.map(_.tpe)
    val ctors = ctorSigs.map(_.paramTypes)
    val noParams = ctors.forall(_.isEmpty)

    def zstParams = ctors.forall(_.forall(isZST))

    def hasRefParams = ctors.exists(_.exists(t => isReferenceType(t) || isTraceableStruct(t)))

    lazy val optionLikeParam = ScalaCollections.singleton(ctors.flatten)

    def nonGenericEnum = enumDef.tpe.genericTypeParams.isEmpty

    if (enumDef.nonExhaustive) {
      if (noParams) {
        EnumKind.PrimitiveBased

      } else {
        EnumKind.ClassBased
      }

    } else { // exhaustive
      if (ctors.size == 1 && zstParams) {
        EnumKind.ZeroSized

      } else if (noParams) {
        EnumKind.PrimitiveBased

      } else if (ctors.size == 2 && optionLikeParam.nonEmpty) {
        EnumKind.OptionLike(optionLikeParam.get)

      } else if (!hasRefParams && nonGenericEnum) {
        EnumKind.UnionBased

      } else {
        EnumKind.ClassBased
      }
    }
  })

  def classBasedEnumConstructorName(name: String, idx: Int): String = {
    assert(idx >= 0, s"$name:$idx")
    s"$name:$idx"
  }

  def getOverrideSrcFuncType(f: CHIR.HasAnnotations): Option[CHIR.OverrideSrcFuncType] = {
    f.annotations.collectFirst {
      case a: CHIR.OverrideSrcFuncType => a
    }
  }

  def subType(x: SignatureType, y: SignatureType): Boolean = {
    x == y || (!x.isInstanceOf[SignatureType.Box] && !y.isInstanceOf[SignatureType.Box] && collectSuperTypes(x).contains(y))
  }

  private lazy val extensions: collection.Map[SignatureType, Seq[CHIR.ExtendDef]] = {
    val cache = mutable.HashMap.empty[SignatureType, Seq[CHIR.ExtendDef]]

    pkg.typeDefs.foreach {
      case d: CHIR.ExtendDef =>
        val key = typeSig(d.tpe).uninstantiated
        val exts = cache.getOrElse(key, Seq.empty)
        cache(key) = d +: exts
      case _ =>
    }

    cache
  }

  def extensionsOf(t: SignatureType): Seq[CHIR.ExtendDef] = {
    extensions.getOrElse(t.uninstantiated, Seq.empty)
  }

  def extendingInterfaces(t: SignatureType): Seq[SignatureType] = {
    for {
      ext <- extensionsOf(t)
      (cparams, lparams) <- typeSig(ext.tpe).matchInstantiated(t).toSeq
      interf <- ext.implementedInterfaces.map(typeSig).map(_.instantiate(cparams, lparams))
    } yield interf
  }

  def collectSuperTypes(t: SignatureType): collection.Set[SignatureType] = {
    def genericParams(x: SignatureType): Seq[SignatureType] = SignatureType.CangjieEnumWrapper.skip(x) match {
      case x: SignatureType.InstantiatedType => x.instantiatedTypeParameters
      case x: SignatureType.CangjieEnum => x.params
      case _ => Seq.empty
    }

    def refineSuperTypes(x: SignatureType): Iterator[SignatureType] = {
      val symSuperTypes = asClassTypeOpt(x).iterator flatMap { refClass =>
        val cparams = genericParams(x)
        val lparams = Seq.empty

        Option(refClass.getSuperClassSig).map(_.instantiate(cparams, lparams)).iterator ++
          refClass.getDeclaredSuperInterfacesSig.map(_.instantiate(cparams, lparams))
      }
      symSuperTypes ++ extendingInterfaces(x).iterator
    }

    Closure(t)(refineSuperTypes)
  }
}
