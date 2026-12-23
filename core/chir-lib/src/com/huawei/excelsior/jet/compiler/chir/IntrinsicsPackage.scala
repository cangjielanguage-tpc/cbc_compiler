/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.compiler.chir

import com.huawei.excelsior.common.CodeHelpers.{shouldNotCallThis, shouldNotReachHere}
import com.huawei.excelsior.jet.compiler.chir.dsl.CHIRDSL

/** Fake CHIR package with intrinsics.
 *
 * The intrinsics throwers import functions from the cbc engine helper lib,
 * so this package refers to nothing from std.core
 * and the generated cbc-intrinsics.cbc works both with std.core compiled to
 * AOT and to cbc.
 */
private final class IntrinsicsPackage extends CHIR.Package {
  import IntrinsicsPackage.importedHelper

  private class CHIRThrowFuncGenerator(_pkg: CHIR.Package, _name: String, _delegateTo: CHIR.Func) extends CHIRFuncGenerator {
    implicit val pkg: CHIR.Package = _pkg

    def generateFunc(_id: Int): Option[CHIR.Func] = {
      Option(new CHIR.Func {
        def genericDeclaration: Option[CHIR.Func] = None

        def tpe: CHIR.FuncType = new CHIR.FuncType {
          def paramTypes: Seq[CHIR.Type] = Seq.empty

          def paramTypesWithoutReceiver: Seq[CHIR.Type] = Seq.empty

          def receiverType: CHIR.Type = shouldNotCallThis(s"receiver type is not expected for internal throw helper")

          def returnType: CHIR.Type = CHIR.BuiltinType.Nothing

          def isC: Boolean = false

          def hasVarArg: Boolean = false
        }

        def id: Long = _id

        def identifier: String = _name

        def srcCodeIdentifier: String = _name

        def packageName: String = IntrinsicsPackage.intrinsicsPackageName

        def kind: CHIR.Func.Kind = CHIR.Func.Kind.Default

        def genericTypeParams: Seq[CHIR.GenericType] = Seq.empty

        def sourceFile: Option[String] = Option.empty

        def body: Option[CHIR.BlockGroup] = Option(CHIRDSL.genBlockGroup(_pkg) { gen =>
          gen.startBlock(gen.entryBlock)
          gen.local(CHIR.BuiltinType.Nothing, gen.applyStatic(_delegateTo))
          gen.local(CHIR.BuiltinType.Void, gen.exit())
        })

        def params: Seq[CHIR.Parameter] = Seq.empty

        def retVal: Option[CHIR.LocalVar] = shouldNotCallThis("should not be called")

        def annotations: Seq[CHIR.Annotation] = Seq.empty

        def attributes: Seq[CHIR.Attribute] = Seq.empty

        def declaringDef: Option[CHIR.CustomTypeDef] = Option.empty

        def isCFFIWrapper: Boolean = false
      })
    }
  }

  private val throwSymbolResolutionError: CHIR.Func = {
    importedHelper("throwSymbolResolutionError", "Hv", 3, Seq.empty, CHIR.BuiltinType.Nothing)
  }

  private val throwAbstractMethodCallError: CHIR.Func = {
    importedHelper("throwAbstractMethodCallError", "Hv", 4, Seq.empty, CHIR.BuiltinType.Nothing)
  }

  private val importedFuncs: Seq[CHIR.Func] = Seq(throwSymbolResolutionError, throwAbstractMethodCallError)

  private lazy val generatedFuncs: Seq[CHIR.Func] = Seq(
    CHIRThrowFuncGenerator(this, "throwSymbolResolutionError", throwSymbolResolutionError).generateFunc(1).get,
    CHIRThrowFuncGenerator(this, "throwAbstractMethodCallError", throwAbstractMethodCallError).generateFunc(2).get,
  )

  private val allFuncs: Seq[CHIR.Func] = generatedFuncs ++ importedFuncs

  def name: String = IntrinsicsPackage.intrinsicsPackageName

  def typeDefs: Iterator[CHIR.CustomTypeDef] = Iterator.empty

  def values: Iterator[CHIR.Value] = allFuncs.iterator

  def function(idx: Int): CHIR.Func = allFuncs(idx - 1)

  def getFunc(identifier: String): Option[CHIR.Func] =
    allFuncs.find(_.identifier == "@" + identifier)

  def getDef(identifier: String): Option[CHIR.CustomTypeDef] = Option.empty

  def packageInitFunc: CHIR.Func = IntrinsicsPackage.initFunc

  def packageInitLiteralFunc: CHIR.Func = IntrinsicsPackage.initFunc
}

object IntrinsicsPackage {
  val intrinsicsPackageName = "cbc-intrinsics"

  val intrinsicsSourceName = intrinsicsPackageName + ".chir"

  private val helperPackageName = "cangjie.runtime.cbcengine.helper"

  private def helperIdentifier(name: String, suffix: String): String = {
    s"@_CN${helperPackageName.length}$helperPackageName${name.length}$name$suffix"
  }

  private def importedHelper(name: String, suffix: String, id: Long, params: Seq[CHIR.Type], result: CHIR.Type,
                             typeParams: Seq[CHIR.GenericType] = Seq.empty): CHIR.Func = {
    val attributes = Seq(CHIR.Attribute.Public, CHIR.Attribute.Imported)
    new FakeFunc(
      identifier = helperIdentifier(name, suffix),
      srcCodeIdentifier = name,
      packageName = helperPackageName,
      tpe = new CHIR.FuncType {
        def paramTypes: Seq[CHIR.Type] = params
        def paramTypesWithoutReceiver: Seq[CHIR.Type] = params
        def receiverType: CHIR.Type = shouldNotCallThis("receiver type is not expected for an engine helper")
        def returnType: CHIR.Type = result
        def isC: Boolean = false
        def hasVarArg: Boolean = false
      },
      kind = CHIR.Func.Kind.Default,
      attributes = if (typeParams.isEmpty) attributes else attributes :+ CHIR.Attribute.Generic,
      declaringDef = None,
      id = id,
      genericTypeParams = typeParams
    )
  }

  private[chir] def needOverflowImports(pkg: CHIR.Package): Boolean = {
    // std.overflow uses saturating/overflowing intrinsics and compiler inserts DirectCall to
    // functions from cbcengine-helper.cbc to properly implement them. Need to manually extend
    // imports so all declarations are found at load time of std.overflow.cbc
    pkg.name == "std.overflow"
  }

  private[chir] def overflowImports(pkg: CHIR.Package, firstId: Int): Seq[CHIR.Func] = {
    import CHIR.BuiltinType.{Int64, UInt64}

    val optionIdentifier = "_CNat6OptionIG_E"
    val optionDef = pkg.getDef(optionIdentifier) match {
      case Some(d: CHIR.EnumDef) => d
      case _ => shouldNotReachHere(s"expected ${pkg.name} to declare the imported Option enum $optionIdentifier")
    }

    def optionOf(element: CHIR.Type): CHIR.EnumType = {
      new CHIR.EnumType {
        def typeDef: CHIR.EnumDef = optionDef
        def genericTypeParams: Seq[CHIR.Type] = Seq(element)
      }
    }

    def importedGeneric(name: String, id: Long, arity: Int): CHIR.Func = {
      val suffix = "IG_H" + "G_" * arity
      val typeParam = new CHIR.GenericType {
        def identifier: String = helperIdentifier(name, suffix).stripPrefix("@") + "E1TE"
        def upperBounds: Seq[CHIR.Type] = Seq.empty
      }
      importedHelper(name, suffix, id, Seq.fill(arity)(typeParam), optionOf(typeParam), Seq(typeParam))
    }

    val genericOps = Seq(
      ("checkedAdd", 2), ("checkedSub", 2), ("checkedMul", 2), ("checkedDiv", 2), ("checkedMod", 2),
      ("checkedInc", 1), ("checkedDec", 1), ("checkedNeg", 1),
    )
    val genericImports = genericOps.zipWithIndex.map { case ((name, arity), i) => importedGeneric(name, firstId + i, arity) }
    genericImports :+ importedHelper("checkedPow", "Hlm", firstId + genericOps.size, Seq(Int64, UInt64), optionOf(Int64))
  }

  private val initFunc: CHIR.Func = new FakeFunc(
    identifier = "",
    srcCodeIdentifier = "",
    packageName = intrinsicsPackageName,
    tpe = new CHIR.FuncType {
      def paramTypes: Seq[CHIR.Type] = shouldNotCallThis("no init function")
      def paramTypesWithoutReceiver: Seq[CHIR.Type] = shouldNotCallThis("no init function")
      def receiverType: CHIR.Type = shouldNotCallThis("no init function")
      def returnType: CHIR.Type = shouldNotCallThis("no init function")
      def isC: Boolean = shouldNotCallThis("no init function")
      def hasVarArg: Boolean = shouldNotCallThis("no init function")
    },
    kind = CHIR.Func.Kind.Default,
    attributes = Seq.empty,
    declaringDef = None
  )
}

private final class FakeFunc(
  val identifier: String,
  val srcCodeIdentifier: String,
  val packageName: String,
  val tpe: CHIR.FuncType,
  val kind: CHIR.Func.Kind,
  val attributes: Seq[CHIR.Attribute],
  val declaringDef: Option[CHIR.CustomTypeDef],
  val id: Long = 1L,
  val genericTypeParams: Seq[CHIR.GenericType] = Seq.empty
) extends CHIR.Func {
  def genericDeclaration: Option[CHIR.Func] = None
  def body: Option[CHIR.BlockGroup] = None
  def params: Seq[CHIR.Parameter] = Seq.empty
  def retVal: Option[CHIR.LocalVar] = None
  def sourceFile: Option[String] = None
  def annotations: Seq[CHIR.Annotation] = Seq.empty
  def isCFFIWrapper: Boolean = false
}
