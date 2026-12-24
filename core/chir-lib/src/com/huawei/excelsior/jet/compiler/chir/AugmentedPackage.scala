package com.huawei.excelsior.jet.compiler.chir

object AugmentedPackage {
  def apply(pkg: CHIR.Package): AugmentedPackage = {
    val funcGenerators = CHIRCJEntryGenerator(pkg) +: CHIRFloatExpHelperGenerator.forPackage(pkg)

    val startingId: Int = pkg.values.length + 1

    val ids = startingId until (startingId + funcGenerators.length)
    val generatedFuncs = funcGenerators.zip(ids).flatMap((generator, id) => generator.generateFunc(id))

    // std.overflow uses saturating/overflowing intrinsics and compiler inserts DirectCall to
    // functions from cbcengine-helper.cbc to properly implement them. Need to manually extend
    // imports so all declarations are found at load time.
    // We extend imports of every pakckage (not only std.overflow.cbc) as defensive mechanism against cjc-level inline
    val (imports, importedDefs) = IntrinsicsPackage.overflowImports(pkg, startingId + funcGenerators.length)
    new AugmentedPackage(pkg, generatedFuncs ++ imports, importedDefs)
  }
}

class AugmentedPackage(pkg: CHIR.Package, generatedFuncs: Seq[CHIR.Func], extraDefs: Seq[CHIR.CustomTypeDef]) extends CHIR.Package {
  private val generatedFuncsById = generatedFuncs.map(h => (h.id.toInt, h)).toMap
  private val generatedFuncsByName = generatedFuncs.map(h => (h.name, h)).toMap

  def values: Iterator[CHIR.Value] = pkg.values ++ generatedFuncs.iterator

  def function(idx: Int): CHIR.Func = generatedFuncsById.getOrElse(idx, pkg.function(idx))

  def getFunc(identifier: String): Option[CHIR.Func] = generatedFuncsByName.get(identifier).orElse(pkg.getFunc(identifier))

  // Forwarders
  def getDef(identifier: String): Option[CHIR.CustomTypeDef] = pkg.getDef(identifier).orElse {
    val name = if (identifier.startsWith("@")) identifier else "@" + identifier
    extraDefs.find(_.identifier == name)
  }

  def name: String = pkg.name
  def packageInitFunc: CHIR.Func = pkg.packageInitFunc
  def packageInitLiteralFunc: CHIR.Func = pkg.packageInitLiteralFunc
  def typeDefs: Iterator[CHIR.CustomTypeDef] = pkg.typeDefs ++ extraDefs.iterator
}
