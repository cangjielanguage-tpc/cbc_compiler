/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.compiler.chir

import CHIR.BuiltinType.{Int64, UInt64}

object CHIROverflowIntrinsicGenerator {
  import CbcEngineHelperLib.{helperIdentifier, importedHelper}

  def forPackage: Seq[CHIRFuncGenerator] = {
    Seq(
      new CHIROverflowIntrinsicGenerator(genericFunc("checkedAdd", 2)),
      new CHIROverflowIntrinsicGenerator(genericFunc("checkedSub", 2)),
      new CHIROverflowIntrinsicGenerator(genericFunc("checkedMul", 2)),
      new CHIROverflowIntrinsicGenerator(genericFunc("checkedDiv", 2)),
      new CHIROverflowIntrinsicGenerator(genericFunc("checkedMod", 2)),
      new CHIROverflowIntrinsicGenerator(genericFunc("checkedInc", 1)),
      new CHIROverflowIntrinsicGenerator(genericFunc("checkedDec", 1)),
      new CHIROverflowIntrinsicGenerator(genericFunc("checkedNeg", 1)),
      new CHIROverflowIntrinsicGenerator((id, state) => {
        importedHelper("checkedPow", "Hlm", id, Seq(Int64, UInt64), state.stdCoreOptionType(Int64))
      })
    )
  }

  private def genericFunc(helperName: String, arity: Int)(id: Int, state: PackageState): CHIR.Func = {
    val suffix = "IG_H" + "G_" * arity
    val typeParam = state.genericTypeParam(helperIdentifier(helperName, suffix).stripPrefix("@") + "E1TE")
    importedHelper(helperName, suffix, id, Seq.fill(arity)(typeParam), state.stdCoreOptionType(typeParam), Seq(typeParam))
  }
}

final class CHIROverflowIntrinsicGenerator private (generate: (Int, PackageState) => CHIR.Func) extends CHIRFuncGenerator {
  def generateFunc(id: Int, state: PackageState): Option[CHIR.Func] = Some(generate(id, state))
}
