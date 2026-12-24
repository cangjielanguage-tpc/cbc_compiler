/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.compiler.chir

import com.huawei.excelsior.common.CodeHelpers.shouldNotCallThis
import com.huawei.excelsior.jet.compiler.chir.dsl.CHIRDSL

/** Fake CHIR package with intrinsics.
 *
 * The intrinsics throwers import functions from the cbc engine helper lib,
 * so this package refers to nothing from std.core
 * and the generated cbc-intrinsics.cbc works both with std.core compiled to
 * AOT and to cbc.
 */
private final class IntrinsicsPackage extends CHIR.Package {
  import CbcEngineHelperLib.importedHelper

  private class CHIRThrowFuncGenerator(_name: String, _delegateTo: CHIR.Func) extends CHIRFuncGenerator {
    def generateFunc(_id: Int, state: PackageState): Option[CHIR.Func] = {
      Some(new CHIR.Func {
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

        def body: Option[CHIR.BlockGroup] = Option(CHIRDSL.genBlockGroup(state.pkg) { gen =>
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

  private lazy val generatedFuncs: Seq[CHIR.Func] = {
    val state = new PackageState(this)
    Seq(
      CHIRThrowFuncGenerator("throwSymbolResolutionError", throwSymbolResolutionError).generateFunc(1, state).get,
      CHIRThrowFuncGenerator("throwAbstractMethodCallError", throwAbstractMethodCallError).generateFunc(2, state).get,
    )
  }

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

  private val initFunc: CHIR.Func = PackageState.noInitFunc(intrinsicsPackageName)
}
