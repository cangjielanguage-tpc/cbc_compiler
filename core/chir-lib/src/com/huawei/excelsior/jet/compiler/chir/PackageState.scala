package com.huawei.excelsior.jet.compiler.chir

import com.huawei.excelsior.common.CodeHelpers.{shouldNotCallThis, shouldNotReachHere}

import scala.collection.mutable

final class PackageState(val pkg: CHIR.Package) {
  import PackageState.{objectIdentifier, optionIdentifier, StdCoreObject, StdCoreOption}

  private val synthesizedDefs = mutable.LinkedHashMap.empty[String, CHIR.CustomTypeDef]

  def getFunc(identifier: String): Option[CHIR.Func] = pkg.getFunc(identifier)

  def getDef(identifier: String): Option[CHIR.CustomTypeDef] = pkg.getDef(identifier).orElse {
    synthesizedDefs.get(PackageState.normalizeDefIdentifier(identifier))
  }

  def addedDefs: Seq[CHIR.CustomTypeDef] = synthesizedDefs.values.toVector

  lazy val stdCoreObjectDef: CHIR.ClassDef = getDef(objectIdentifier) match {
    case Some(d: CHIR.ClassDef) => d
    case Some(_)                => shouldNotReachHere(s"expected ${pkg.name} to declare $objectIdentifier as a class")
    case None =>
      synthesizedDefs(objectIdentifier) = StdCoreObject
      StdCoreObject
  }

  lazy val stdCoreOptionDef: CHIR.EnumDef = getDef(optionIdentifier) match {
    case Some(d: CHIR.EnumDef) => d
    case Some(_)               => shouldNotReachHere(s"expected ${pkg.name} to declare $optionIdentifier as an enum")
    case None =>
      val _ = stdCoreObjectDef
      synthesizedDefs(optionIdentifier) = StdCoreOption
      StdCoreOption
  }

  def stdCoreOptionType(elemType: CHIR.Type): CHIR.EnumType = {
    val enumDef = stdCoreOptionDef
    new CHIR.EnumType {
      def typeDef: CHIR.EnumDef = enumDef
      def genericTypeParams: Seq[CHIR.Type] = Seq(elemType)
    }
  }

  def genericTypeParam(name: String): CHIR.GenericType = PackageState.genericTypeParam(name)
}

object PackageState {
  private val objectIdentifier = "@_CNat6ObjectE"
  private val optionIdentifier = "@_CNat6OptionIG_E"

  def normalizeDefIdentifier(identifier: String): String = {
    if (identifier.startsWith("@")) identifier else "@" + identifier
  }

  def noInitFunc(packageName: String): CHIR.Func = {
    new FakeFunc(
      identifier = "",
      srcCodeIdentifier = "",
      packageName = packageName,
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

  private def genericTypeParam(name: String): CHIR.GenericType = {
    new CHIR.GenericType {
      def identifier: String = name
      def upperBounds: Seq[CHIR.Type] = Seq.empty
    }
  }

  private object StdCoreOption extends CHIR.EnumDef {
    val identifier = optionIdentifier
    val srcCodeIdentifier = "Option"
    val packageName = "std.core"
    val attributes: Seq[CHIR.Attribute] = Seq(CHIR.Attribute.Public, CHIR.Attribute.Imported, CHIR.Attribute.Generic)
    val isInternal = false
    val nonExhaustive = false
    val annotations: Seq[CHIR.Annotation] = Seq.empty
    val instanceVars: Seq[CHIR.InstanceVar] = Seq.empty
    val staticVars: Seq[CHIR.GlobalVar] = Seq.empty
    val methods: Seq[CHIR.Func] = Seq.empty
    val vtables: Seq[CHIR.VTable] = Seq.empty
    val implementedInterfaces: Seq[CHIR.ClassType] = Seq.empty

    private val elementType = genericTypeParam("_CNat6OptionIG_E1TE")

    val tpe: CHIR.EnumType = new CHIR.EnumType {
      def typeDef: CHIR.EnumDef = StdCoreOption
      def genericTypeParams: Seq[CHIR.Type] = Seq(elementType)
    }

    private def ctor(params: Seq[CHIR.Type]): CHIR.EnumCtor = {
      new CHIR.EnumCtor {
        val tpe: CHIR.FuncType = new CHIR.FuncType {
          def paramTypes: Seq[CHIR.Type] = params
          def paramTypesWithoutReceiver: Seq[CHIR.Type] = params
          def receiverType: CHIR.Type = shouldNotCallThis("Option enum constructor has no receiver")
          def returnType: CHIR.Type = StdCoreOption.tpe
          def isC: Boolean = false
          def hasVarArg: Boolean = false
        }
      }
    }

    // SDK constructor order: Some(T), None.
    val ctors: Seq[CHIR.EnumCtor] = Seq(ctor(Seq(elementType)), ctor(Seq.empty))
  }

  private object StdCoreObject extends CHIR.ClassDef {
    val identifier = objectIdentifier
    val srcCodeIdentifier = "Object"
    val packageName = "std.core"
    val attributes: Seq[CHIR.Attribute] = Seq(CHIR.Attribute.Public, CHIR.Attribute.Virtual, CHIR.Attribute.Imported)
    val isClass = true
    val isInternal = false
    val superClass: Option[CHIR.ClassType] = None
    val annotations: Seq[CHIR.Annotation] = Seq.empty
    val instanceVars: Seq[CHIR.InstanceVar] = Seq.empty
    val staticVars: Seq[CHIR.GlobalVar] = Seq.empty
    val methods: Seq[CHIR.Func] = Seq.empty
    val vtables: Seq[CHIR.VTable] = Seq.empty
    val implementedInterfaces: Seq[CHIR.ClassType] = Seq.empty

    val tpe: CHIR.ClassType = new CHIR.ClassType {
      def typeDef: CHIR.ClassDef = StdCoreObject
      def genericTypeParams: Seq[CHIR.Type] = Seq.empty
    }
  }
}

object CbCEngineHelperLib {
  private val helperPackageName = "cangjie.runtime.cbcengine.helper"

  def helperIdentifier(name: String, suffix: String): String = {
    s"@_CN${helperPackageName.length}$helperPackageName${name.length}$name$suffix"
  }

  def importedHelper(name: String, suffix: String, id: Long, params: Seq[CHIR.Type], result: CHIR.Type,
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
