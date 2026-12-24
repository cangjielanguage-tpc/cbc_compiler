package com.huawei.excelsior.jet.compiler.chir

import com.huawei.excelsior.common.CodeHelpers.shouldNotCallThis

/** Emulates std.core.Option ABI when CHIR has no Option declaration. */
private[chir] object FakeOption extends CHIR.EnumDef {
  val identifier = "@_CNat6OptionIG_E"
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

  private val elementType = new CHIR.GenericType {
    def identifier: String = "_CNat6OptionIG_E1TE"
    def upperBounds: Seq[CHIR.Type] = Seq.empty
  }

  val tpe: CHIR.EnumType = new CHIR.EnumType {
    def typeDef: CHIR.EnumDef = FakeOption
    def genericTypeParams: Seq[CHIR.Type] = Seq(elementType)
  }

  private def ctor(params: Seq[CHIR.Type]): CHIR.EnumCtor = {
    new CHIR.EnumCtor {
      val tpe: CHIR.FuncType = new CHIR.FuncType {
        def paramTypes: Seq[CHIR.Type] = params
        def paramTypesWithoutReceiver: Seq[CHIR.Type] = params
        def receiverType: CHIR.Type = shouldNotCallThis("Option enum constructor has no receiver")
        def returnType: CHIR.Type = FakeOption.tpe
        def isC: Boolean = false
        def hasVarArg: Boolean = false
      }
    }
  }

  // SDK constructor order: Some(T), None.
  val ctors: Seq[CHIR.EnumCtor] = Seq(ctor(Seq(elementType)), ctor(Seq.empty))

  private[chir] object FakeObject extends CHIR.ClassDef {
    val identifier = "@_CNat6ObjectE"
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
      def typeDef: CHIR.ClassDef = FakeObject
      def genericTypeParams: Seq[CHIR.Type] = Seq.empty
    }
  }
}
