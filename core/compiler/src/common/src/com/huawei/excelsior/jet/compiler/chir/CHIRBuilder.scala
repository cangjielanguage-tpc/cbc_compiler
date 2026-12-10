/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.compiler.chir

import com.huawei.excelsior.jet.compiler.abi.ABI
import com.huawei.excelsior.jet.compiler.cangjie.CangjieSymLevelMaker.NO_LLVM_INDEX
import com.huawei.excelsior.jet.compiler.{Environment, TypeProvider}
import com.huawei.excelsior.jet.compiler.cangjie.{CHIRSymLevelBuilder, CHIRVTable, CangjieEnumInfo, UMLWriter}
import com.huawei.excelsior.jet.compiler.chir.EnumKind
import com.huawei.excelsior.jet.compiler.ir.Modifiers
import com.huawei.excelsior.jet.compiler.ir.Modifiers.Modifier
import com.huawei.excelsior.jet.compiler.ir.Modifiers.Modifier.{ABSTRACT, PUBLIC, STATIC}
import com.huawei.excelsior.jet.compiler.options.BoolOption
import com.huawei.excelsior.jet.compiler.symlevel.Type.asClassType
import com.huawei.excelsior.jet.compiler.symlevel.{Method, SignatureType, ClassType as SymClassType, Type as SymType}
import com.huawei.excelsior.jet.compiler.types.CompiledType
import com.huawei.excelsior.jet.compiler.types.ReferenceTypes.{ReferenceType, ClassType as RefClassType, InterfaceType as RefInterfaceType}

import scala.collection.mutable

object CHIRBuilder {

  def parse(builder: CHIRSymLevelBuilder, resolver: CHIRResolver): Unit = {

    implicit val env: Environment = builder.env
    implicit val typeProvider: TypeProvider = env.getTypeProvider
    implicit val pkg: CHIR.Package = resolver.pkg

    // -----------------------------------------------
    // Create imported types
    // -----------------------------------------------

    def makePackage(name: String): SymClassType = {
      asClassType(resolver.findClass(name).getOrElse {
        builder.addPackage(name)
      })
    }

    val symPackage = makePackage(pkg.name)
    builder.markAsCHIRDef(symPackage)

    val symTypeDefs = mutable.ArrayBuffer.empty[SymClassType]

    def makeSymType(d: CHIR.CustomTypeDef): SymClassType = {
      makePackage(d.packageName)

      val name = resolver.symName(d)

      val genericInfo = resolver.genericInfo(d)
      val isInterface = d match {
        case d: CHIR.ClassDef => !d.isClass
        case _ => false
      }
      asClassType(resolver.symType(d).getOrElse {
        d match {
          case d: CHIR.ClassDef =>
            val modifiers = resolver.symModifiers(d).value
            if (isInterface) {
              builder.addInterface(symPackage, name, modifiers, isCangjie = true, genericInfo)
            } else {
              builder.addClass(symPackage, name, modifiers, isCangjie = true, isCangjieLambda = false, genericInfo)
            }

          case _: CHIR.StructDef =>
            builder.addRecord(symPackage, name, genericInfo)

          case d: CHIR.EnumDef =>
            val modifiers = resolver.symModifiers(d).value

            resolver.enumKind(d) match {
              case EnumKind.ClassBased =>
                // Create constructors
                for (i <- d.ctors.indices) {
                  builder.addClass(symPackage, resolver.classBasedEnumConstructorName(name, i), modifiers, isCangjie = true, isCangjieLambda = false, genericInfo)
                }
              case _ =>
            }

            // Create main type
            val symType = builder.addClass(symPackage, name, modifiers, isCangjie = true, isCangjieLambda = false, genericInfo)
            builder.markAsEnum(symType)
            symType

          case _: CHIR.ExtendDef =>
            builder.addClass(symPackage, name, Modifiers(Modifier.PUBLIC).value, isCangjie = true, isCangjieLambda = false, genericInfo)
        }
      })
    }

    for (d <- pkg.typeDefs) symTypeDefs += makeSymType(d)

    // -----------------------------------------------
    // Fill symlevel type fields
    // -----------------------------------------------

    /**
      *`std.sync.AtomicOptionReference<T> where T <: Object` keeps payload
      * in a private `value: Option<T>` field. Atomic operations operate with raw 8-byte
      * word values only, not compound records.
      * Therefore `value` must have the collapsed representation (the one `Option<Object>` has):
      *    - None is null
      *    - Some(v) is v itself
      *
      * But, according to ABI rules, in generic methods `Option<T>` is represented as a carrier
      * (heap allocated `Option` record) with payload inside (`value: T`). No metainformation
      * (`T` is `Object`, hence the option is collapsible) is available.
      *
      * Stdlib `compareAndSwap` manually erases/converts the types to achieve the ABI match:
      *
      * {{{
      *   public func compareAndSwap(old: Option<T>, new: Option<T>): Bool {
      *     return compareAndSwap<AtomicOptionReference<T>, Option<Object>>(
      *       this,
      *       match (old) {                            // unwrap carrier (`old`) to get payload (`v`)
      *         case Some(v) => Option<Object>.Some(v) // create Option<Object> that has collapsed representation, v as 8-byte reference
      *         case _ => Option<Object>.None          // basically, null
      *       },
      *       match (new) {
      *         case Some(v) => Option<Object>.Some(v)
      *         case _ => Option<Object>.None
      *       },
      *       DefaultMemoryOrder, DefaultMemoryOrder)
      *   }
      * }}}
      *
      * Stdlib does not have similar support for generic `swap/load/store` at the source level, so
      * we have to do this manually:
      *    - retype `value: Option<T>` to `value: Option<Object>` in `AtomicOptionReference<T>`
      *      (`CHIRBuilder.retypeAtomicOptionPayloadField`), so the atomic field access signatures are transformed:
      * {{{
      *   // before: atomic.store val, [this, fieldId(AtomicOptionReference<T>.value : Option<T>)]
      *   // after:  atomic.store val, [this, fieldId(AtomicOptionReference<Object>.value : Option<Object>)]
      * }}}
      *    - unwrap carrier (generic carrier -> Object payload, `CHIRParser.unwrapAtomicPayload`)
      *    - materialize carrier (Object payload -> generic carrier, `CHIRParser.wrapAtomicToGenericCarrier`)
      */
    def retypeAtomicOptionPayloadField(d: CHIR.CustomTypeDef, sig: SignatureType): SignatureType = sig match {
      case sig: SignatureType.OptionLikeEnum if sig.someType.isTypeVariable
          && resolver.symName(d) == ReferenceType.cangjieStdSyncAtomicOptionReferenceSig.name =>
        val objSig = ReferenceType.cangjieStdCoreObjectSig
        SignatureType.OptionLikeEnum(sig.name, Seq(objSig), objSig)
      case _ => sig
    }

    def fillFields(symType: SymClassType, d: CHIR.CustomTypeDef): Unit = {
      // TODO: do better
      if (SignatureType.fromSymType(symType).isCangjieLambda) {
        for (name <- Seq("$g", "$i")) {
          val f = builder.addField(symType, name, SignatureType.Int64, null, Modifiers(PUBLIC).value)
          if (symType.isCHIRDef) {
            builder.markAsCHIRDef(f, NO_LLVM_INDEX, overwrite = false)
          }
        }
      }

      for (v <- d.instanceVars) {
        val name = v.name
        val sig = retypeAtomicOptionPayloadField(d, resolver.typeSig(v.tpe))
        val modifiers = resolver.symModifiers(v)
        val linkageName = resolver.linkageName(v)
        val sym = builder.addField(symType, name, sig, linkageName, modifiers.value)
        if (symType.isCHIRDef) {
          builder.markAsCHIRDef(sym, NO_LLVM_INDEX, overwrite = false)
        }
      }

      for (v <- d.staticVars) {
        val name = resolver.symName(v)
        val sig = resolver.typeSig(v.tpe)
        val modifiers = resolver.symModifiers(v)
        assert(modifiers contains STATIC)
        val linkageName = resolver.linkageName(v)
        val sym = builder.addField(symType, name, sig, linkageName, modifiers.value)
        if (symType.isCHIRDef) {
          builder.markAsCHIRDef(sym, v.id.toInt, overwrite = false)
        }
      }
    }

    def referenceType[T <: ReferenceType](companion: CompiledType.Companion[T])(it: CHIR.ClassType): T =
      companion(resolver.typeSig(it))

    def resolveSuperinterface(it: CHIR.ClassType, enclosing: CHIR.CustomTypeDef): Option[RefInterfaceType] = {
      val interf = referenceType(RefInterfaceType)(it)
      // Skip std.core:Any from interface list
      Option.when(interf.symType.getName != "std.core:Any")(interf)
    }

    for ((d, symType) <- pkg.typeDefs zip symTypeDefs if symType != null) {
      d match {
        case d: CHIR.StructDef =>
          if (!resolver.isImported(d)) {
            builder.markAsCHIRDef(symType)
          }
          if (!resolver.isGenericInstantiated(d)) {
            val superinterfaces = d.implementedInterfaces.flatMap(resolveSuperinterface(_, d)).toArray
            builder.setSuperinterfaces(symType, superinterfaces)
          }
          fillFields(symType, d)

        case d: CHIR.ClassDef =>
          if (!resolver.isImported(d)) {
            builder.markAsCHIRDef(symType)
          }
          if (!resolver.isGenericInstantiated(d)) {
            val isInterface = symType.isInterface
            val superinterfaces = d.implementedInterfaces.flatMap(resolveSuperinterface(_, d)).toArray
            
            builder.setSuperinterfaces(symType, superinterfaces)
            if (!isInterface) {
              d.superClass.foreach { sc =>
                val superclass = referenceType(RefClassType)(sc)
                builder.setSuperclass(symType, superclass)
              }
            }
          }
          fillFields(symType, d)

        case d: CHIR.EnumDef =>
          val imported = resolver.isImported(d)
          if (!imported) {
            builder.markAsCHIRDef(symType)
          }

          if (!resolver.isGenericInstantiated(d)) {
            val superinterfaces = d.implementedInterfaces.flatMap(resolveSuperinterface(_, d)).toArray
            builder.setSuperinterfaces(symType, superinterfaces)
          }

          val ctorSigs = d.ctors.map(_.tpe)
          val ctors = ctorSigs.map(_.paramTypes).map(_.map(resolver.typeSig))

          val kind = resolver.enumKind(d)
          val symLevelKind = kind match {
            case EnumKind.ZeroSized      => CangjieEnumInfo.Kind.ZeroSized
            case EnumKind.PrimitiveBased => CangjieEnumInfo.Kind.PrimitiveBased
            case EnumKind.OptionLike(_)  => CangjieEnumInfo.Kind.OptionLike
            case EnumKind.UnionBased     => CangjieEnumInfo.Kind.UnionBased
            case EnumKind.ClassBased     => CangjieEnumInfo.Kind.ClassBased
          }
          builder.setEnumInfo(symType, CangjieEnumInfo(symLevelKind, ctors.map(CangjieEnumInfo.Constructor.apply)))

          def addEnumField(clazz: SymClassType, name: String, sig: SignatureType): Unit = {
            val field = builder.addField(clazz, name, sig, null, Modifiers(Modifier.PUBLIC).value)
            if (!imported) {
              builder.markAsCHIRDef(field, NO_LLVM_INDEX, overwrite = false)
            }
          }

          kind match {
            case EnumKind.ClassBased =>
              addEnumField(symType, "tag", SignatureType.UInt32)

              for ((types, i) <- ctors.zipWithIndex) {
                val ctorSymType = resolver.findClass(resolver.classBasedEnumConstructorName(symType.getName, i)).get
                if (!imported) {
                  builder.markAsCHIRDef(ctorSymType)
                }
                builder.setSuperclass(ctorSymType, RefClassType(symType))

                for ((t, j) <- types.zipWithIndex) {
                  addEnumField(ctorSymType, s"$$f$j", t)
                }
              }
            case _ =>
          }

        case d: CHIR.ExtendDef =>
          if (!resolver.isImported(d)) {
            builder.markAsCHIRDef(symType)
          }
          builder.setExtendInfo(symType, resolver.typeSig(d.tpe))
          val superinterfaces = d.implementedInterfaces.iterator.flatMap(resolveSuperinterface(_, d)).toArray
          builder.setSuperinterfaces(symType, superinterfaces)
          fillFields(symType, d)

      }
    }

    // -----------------------------------------------
    // Fill symlevel type methods
    // -----------------------------------------------

    // Note: Computing variable-size-type information requires that fields for all types are filled before methods

    val virtMethods = mutable.HashMap.empty[CHIR.Func, Method]

    def findOverrideReturnType(d: CHIR.CustomTypeDef, m: CHIR.Func): Option[SignatureType] = {
      for (t <- d.vtables; (s, i) <- t.vMethods.zipWithIndex if s.instance == m) {
        val idef = t.srcParentType.typeDef
        val funcType = idef.vtables.find(_.srcParentType.typeDef == idef).get.vMethods(i).instance.tpe
        return Some(resolver.functionSig(funcType, hasReceiver = false)._1.returnType)
      }
      None
    }

    def fillMethods(symType: SymClassType, d: CHIR.CustomTypeDef, typeSig: SignatureType): Unit = {
      val rcvSig = typeSig match {
        case typeSig: SignatureType.OptionLikeEnum if typeSig.someType.isTypeVariable => SignatureType.Box(typeSig)
        case _ => typeSig
      }
      for (m <- d.methods if !resolver.isDeadFunction(m)) {
        val name = resolver.symName(m)
        val mutModifiers = m.kind match {
          case CHIR.Func.Kind.StructCtor | CHIR.Func.Kind.PrimalStructCtor =>
            Modifiers(Modifier.CJ_MUT)
          case _ => Modifiers.EMPTY
        }
        val cffiModifiers = if (m.isCFFIWrapper) Modifiers(Modifier.CJ_CFFI_WRAPPER) else Modifiers.EMPTY
        val modifiers = resolver.symModifiers(m) | mutModifiers | cffiModifiers
        val (sig, rcv, _, _) = resolver.functionSig(m, hasReceiver = !modifiers.contains(STATIC))
        val genericInfo = resolver.genericInfo(m)
        val genericFuncParamsCount = m.genericTypeParams.size
        val hasOuterTypeInfo = true // All member functions have outer type info parameter
        val hasThisTypeInfoParam = modifiers.contains(STATIC)
        val linkageName = resolver.linkageName(m)
        val hasMutParam = rcvSig.isRecord && modifiers.contains(Modifier.CJ_MUT) && resolver.getOverrideSrcFuncType(m).isEmpty
        val rcvParam = if (hasMutParam) None else rcv map {
          case t: SignatureType.OptionLikeEnum if t.someType.isTypeVariable => SignatureType.Box(t)
          case t => t
        }

        for (receiver <- rcv) {
          if (!symType.isCangjieExtend && resolver.isGenericInstantiated(d)) {
            builder.setExtendInfo(symType, receiver)
          }
        }

        val hasRetByVal = findOverrideReturnType(d, m).exists(_.isTypeVariable)

        val vtableNames = (name +: resolver.findVTableMethods(m).map(_.name)).distinct

        // TODO: explain
        val symMethods = if (rcvSig.isVariableSizeType && !modifiers.contains(STATIC) && !name.startsWith("_CM")) {

          // TODO: move wrapper generation and VST receiver adjustment to CHIR level

          val mutMethod = Option.when(hasMutParam) {
            val mutName = resolver.mutWithoutTI(name)
            val mutLinkageName = resolver.mutWithoutTI(linkageName)
            builder.addMethod(symType, mutName, sig, mutLinkageName, modifiers.value, genericInfo,
              ABI.Description(rcvParam, hasMutParam, hasThisTypeInfoParam,
                isCFunc = false, hasOuterTypeInfo, hasRetByVal, genericFuncParamsCount),
              m.sourceFile, resolver.sourceFullName(m))
          }

          val wrapperLinkageName = linkageName
          val wrapperModifiers = modifiers - Modifier.CJ_MUT
          val wrapperHasMutParam = false
          val wrapperReceiver = Some(SignatureType.Box(rcvSig))
          val wrappers = vtableNames map { vtableName =>
            builder.addMethod(symType, vtableName, sig, wrapperLinkageName, wrapperModifiers.value, genericInfo,
              ABI.Description(wrapperReceiver, wrapperHasMutParam, hasThisTypeInfoParam,
                isCFunc = false, hasOuterTypeInfo, hasRetByVal, genericFuncParamsCount),
              m.sourceFile, resolver.sourceFullName(m))
          }

          for (wrapper <- wrappers) {
            if (mutMethod.nonEmpty) {
              builder.markAsMutWrapper(wrapper)
            }
            virtMethods(m) = wrapper
          }

          mutMethod.toSeq ++ wrappers

        } else {
          val symMethods = vtableNames map { vtableName =>
            builder.addMethod(symType, vtableName, sig, linkageName, modifiers.value, genericInfo,
              ABI.Description(rcvParam,
                hasMutParam, hasThisTypeInfoParam, isCFunc = false, hasOuterTypeInfo, hasRetByVal = hasRetByVal, genericFuncParamsCount),
              m.sourceFile, resolver.sourceFullName(m))
          }
          for (symMethod <- symMethods) {
            if (SignatureType.fromSymType(symType).isCangjieLambda && name == "$GenericVirtualFunc") {
              assert(symMethod.hasRetByValParameter)
            }
            virtMethods(m) = symMethod
          }
          symMethods
        }

        for (symMethod <- symMethods) {
          if (!symType.isCHIRDef && m.body.nonEmpty) {
            builder.markAsCHIRDef(symType)
          }
          if (symType.isCHIRDef && (!resolver.isImported(m) || m.body.nonEmpty)) {
            builder.markAsCHIRDef(symMethod, m.id.toInt, overwrite = false)
          }
          m.kind match {
            case CHIR.Func.Kind.ClassCtor | CHIR.Func.Kind.PrimalClassCtor |
                 CHIR.Func.Kind.StructCtor | CHIR.Func.Kind.PrimalStructCtor =>
              builder.markAsConstructor(symMethod)
            case _ =>
          }
        }
      }
    }

    for ((d, symType) <- pkg.typeDefs zip symTypeDefs if symType != null) {
      fillMethods(symType, d, resolver.typeSig(d.tpe))
    }

    // -----------------------------------------------
    // Fill symlevel type vtable
    // -----------------------------------------------

    // Static methods have no receiver parameter from which to recover their owner.
    // Their vtable entries retain the original declaring type after specialization.
    val staticAbstractOwners = pkg.typeDefs.flatMap(_.vtables).flatMap(_.vMethods)
      .filter(m => m.instance.declaringDef.isEmpty &&
        m.instance.attributes.contains(CHIR.Attribute.Abstract) &&
        m.instance.attributes.contains(CHIR.Attribute.Static))
      .map(m => m.instance -> m.parentType).toMap

    def restoreGlobalAbstractFunc(m: CHIR.Func, symType: SymClassType, d: CHIR.CustomTypeDef): Method = {
      val name = resolver.symName(m)
      val cffiModifiers = if (m.isCFFIWrapper) Modifiers(Modifier.CJ_CFFI_WRAPPER) else Modifiers.EMPTY
      val modifiers = resolver.symModifiers(m) | cffiModifiers
      assert(modifiers.contains(ABSTRACT), name)
      val (sig, rcv, _, _) = resolver.functionSig(m, hasReceiver = !modifiers.contains(STATIC))
      val genericInfo = resolver.genericInfo(m)
      val genericFuncParamsCount = m.genericTypeParams.size
      val hasOuterTypeInfo = true // All member functions have outer type info parameter
      val hasThisTypeInfoParam = modifiers.contains(STATIC)
      val linkageName = resolver.linkageName(m)

      assert(!resolver.isOperator(m), m.identifier)

      val hasRetByVal = findOverrideReturnType(d, m).exists(_.isTypeVariable)

      val symMethod = builder.addMethod(symType, name, sig, linkageName, modifiers.value, genericInfo,
        ABI.Description(rcv, hasMutParam = false, hasThisTypeInfoParam,
          isCFunc = false, hasOuterTypeInfo, hasRetByVal, genericFuncParamsCount),
          m.sourceFile, resolver.sourceFullName(m))
      virtMethods(m) = symMethod

      if (symType.isCHIRDef) {
        builder.markAsCHIRDef(symMethod, m.id.toInt, overwrite = false)
      }
      m.kind match {
        case CHIR.Func.Kind.ClassCtor | CHIR.Func.Kind.PrimalClassCtor |
             CHIR.Func.Kind.StructCtor | CHIR.Func.Kind.PrimalStructCtor =>
          builder.markAsConstructor(symMethod)
        case _ =>
      }
      symMethod
    }

    def getVTable(symType: SymClassType, d: CHIR.CustomTypeDef): CHIRVTable = {
      val objectExtDef = Option.when(!symType.isInterface && !symType.isRecord)(CHIRVTable.ExtDef(
        ReferenceType.cangjieStdCoreObjectSig,
        Seq.empty
      ))
      CHIRVTable(
        objectExtDef.toSeq ++ d.vtables.map { e =>
          CHIRVTable.ExtDef(
            resolver.typeSig(e.srcParentType),
            e.vMethods flatMap { m =>
              val impl = m.instance
              if (resolver.isDeadFunction(impl)) {
                Seq.empty
              } else {
                val symImpl = if (resolver.isGlobalAbstractFunc(impl)) {
                  val t = if (impl.attributes.contains(CHIR.Attribute.Static)) {
                    staticAbstractOwners.getOrElse(impl, symType)
                  } else {
                    symType
                  }
                  restoreGlobalAbstractFunc(impl, symType, d)
                } else {
                  virtMethods(impl)
                }
                val lparams = m.genericTypeParams
                val mods = resolver.symModifiers(m)
                val isStatic = mods.contains(STATIC)
                Seq(CHIRVTable.Entry(
                  m.name,
                  resolver.functionSig(m.tpe, hasReceiver = false)._1, // This signature does not ever contain receiver (TODO: verify it)
                  lparams.map(resolver.typeSig),
                  Option(symImpl),
                  mods,
                  resolver.functionSig(m.originalType, hasReceiver = !isStatic)._1,
                  resolver.typeSig(m.parentType),
                  resolver.typeSig(m.returnType),
                ))
              }
            }
          )
        }
      )
    }

    for ((d, symType) <- pkg.typeDefs zip symTypeDefs if symType != null) {
      builder.setVTable(symType, getVTable(symType, d))
    }

    // -----------------------------------------------
    // Add global vars and funcs
    // -----------------------------------------------

    for (v <- pkg.values) v match {
      case m: CHIR.GlobalVar if m.declaringDef.isEmpty =>
        // package global var
        val symPkg = makePackage(m.packageName)
        val name = resolver.symName(m)
        val sig = resolver.typeSig(m.tpe)
        val modifiers = (resolver.symModifiers(m) + Modifier.STATIC).value
        val linkageName = resolver.linkageName(m)
        val symField = builder.addField(symPkg, name, sig, linkageName, modifiers)
        if (!resolver.isImported(m)) {
          builder.markAsCHIRDef(symField, m.id.toInt, overwrite = false)
        }

      case m: CHIR.Func if m.declaringDef.isEmpty && !resolver.isDeadFunction(m) =>
        // package global func
        val symPkg = makePackage(m.packageName)
        val name = resolver.symName(m)
        val (sig, None, isCFunc, vararg) = resolver.functionSig(m, hasReceiver = false)
        val cffiModifiers = if (m.isCFFIWrapper) Modifiers(Modifier.CJ_CFFI_WRAPPER) else Modifiers.EMPTY
        val modifiers = (resolver.symModifiers(m) | cffiModifiers + Modifier.STATIC).value
        val genericInfo = resolver.genericInfo(m)
        val genericFuncParamsCount = m.genericTypeParams.size
        val linkageName = resolver.linkageName(m)
        val symMethod = builder.addMethod(symPkg, name, sig, linkageName, modifiers, genericInfo, ABI.Description(None, hasMutParam = false, hasThisTypeInfoParam = false,
          isCFunc, hasOuterTypeInfo = false, hasRetByVal = false, genericFuncParamsCount),
          m.sourceFile, resolver.sourceFullName(m))
        if (pkg.packageInitFunc == m) {
          builder.markAsPackageInit(symMethod)
        }
        if (pkg.packageInitLiteralFunc == m) {
          builder.markAsPackageLiteralInit(symMethod)
        }
        if (!resolver.isImported(m) || m.body.nonEmpty) {
          val overwrite = pkg.name == m.packageName
          builder.markAsCHIRDef(symMethod, m.id.toInt, overwrite)
        }

      case _ =>
    }

    // -----------------------------------------------
    // Dump UML
    // -----------------------------------------------

    if (env.enabled(BoolOption.DumpCangjieUML)) {
      new UMLWriter().writeClasses(typeProvider.getAllClasses.collect {
        case t: SymClassType if t.getCangjiePackage == symPackage => t
      }.toSeq)
    }

  }

}
