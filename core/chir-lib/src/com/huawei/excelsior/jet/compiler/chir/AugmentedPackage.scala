package com.huawei.excelsior.jet.compiler.chir

object AugmentedPackage {
  def apply(pkg: CHIR.Package): AugmentedPackage = {
    val funcGenerators = CHIRCJEntryGenerator(pkg) +: CHIRFloatExpHelperGenerator.forPackage(pkg)

    val startingId: Int = pkg.values.length + 1

    val ids = startingId until (startingId + funcGenerators.length)
    val generatedFuncs = funcGenerators.zip(ids).flatMap((generator, id) => generator.generateFunc(id))

    val imports = if (IntrinsicsPackage.needOverflowImports(pkg)) {
      IntrinsicsPackage.overflowImports(pkg, startingId + funcGenerators.length)
    } else {
      Seq.empty
    }
    new AugmentedPackage(pkg, generatedFuncs ++ imports)
  }
}

class AugmentedPackage(pkg: CHIR.Package, generatedFuncs: Seq[CHIR.Func]) extends CHIR.Package {
  private val generatedFuncsById = generatedFuncs.map(h => (h.id.toInt, h)).toMap
  private val generatedFuncsByName = generatedFuncs.map(h => (h.name, h)).toMap

  def values: Iterator[CHIR.Value] = pkg.values ++ generatedFuncs.iterator

  def function(idx: Int): CHIR.Func = generatedFuncsById.getOrElse(idx, pkg.function(idx))

  def getFunc(identifier: String): Option[CHIR.Func] = generatedFuncsByName.get(identifier).orElse(pkg.getFunc(identifier))

  // Forwarders
  def getDef(identifier: String): Option[CHIR.CustomTypeDef] = pkg.getDef(identifier)
  def name: String = pkg.name
  def packageInitFunc: CHIR.Func = pkg.packageInitFunc
  def packageInitLiteralFunc: CHIR.Func = pkg.packageInitLiteralFunc
  def typeDefs: Iterator[CHIR.CustomTypeDef] = pkg.typeDefs
}
