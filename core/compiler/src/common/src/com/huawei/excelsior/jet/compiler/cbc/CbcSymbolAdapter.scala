/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.compiler.cbc

import com.huawei.excelsior.common.CodeHelpers.{notImplemented, shouldNotReachHere}
import com.huawei.excelsior.jet.assembler.Symbol
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.{DirectCallAotData, InstanceFieldAotData, InterfaceCallAotData, MethodRefFlag, MethodRefFlags, StaticFieldAotData, StringLiteral}
import com.huawei.excelsior.jet.assembler.cbc.isa12.forked.SymbolAdapter
import com.huawei.excelsior.jet.assembler.cbc.{CbcFileFormat, RawData}
import com.huawei.excelsior.jet.compiler.TypeProvider
import com.huawei.excelsior.jet.compiler.abi.ABI
import com.huawei.excelsior.jet.compiler.cbc.CBCFileGenerator.env
import com.huawei.excelsior.jet.compiler.cbc.CbcSignatureAdapter.toCbc
import com.huawei.excelsior.jet.compiler.options.BoolOption.CbcOnly
import com.huawei.excelsior.jet.compiler.symlevel.MethodReferenceAccessKind.*
import com.huawei.excelsior.jet.compiler.symlevel.*
import com.huawei.excelsior.jet.compiler.symlevel.CallKind.CJ_CFUNC
import com.huawei.excelsior.jet.compiler.symlevel.Type.asClassType
import com.huawei.excelsior.jet.util.Closure

import scala.annotation.tailrec
import scala.collection.immutable.ArraySeq
import scala.collection.mutable

trait CbcSymbolAdapter extends SymbolAdapter {
  implicit val typeProvider: TypeProvider = env.getTypeProvider

  private def genericParams(t: SignatureType): Seq[SignatureType] = t match {
    case t: SignatureType.InstantiatedType => t.instantiatedTypeParameters
    case t: SignatureType.CangjieEnum => t.params
    case _ => Seq.empty
  }

  private def methodRefFlags(mt: MethodType): MethodRefFlags = {
    val flags = mutable.ArrayBuffer.empty[MethodRefFlag]
    if (mt.hasRetByValParameter) flags += MethodRefFlag.SRET
    if (mt.hasOuterTypeInfoParameter) flags += MethodRefFlag.HAS_OUTER_TI
    if (mt.hasThisTypeInfoParameter) flags += MethodRefFlag.HAS_THIS_TI
    if (mt.hasMutRecordParameter) flags += MethodRefFlag.MUT
    if (mt.hasReceiverParameter) {
      import SignatureType.*
      val receiver = mt.parameterType(mt.getReceiverArgIdx)
      flags.addOne(receiver match {
        case Unit => MethodRefFlag.REC_RECEIVER
        case Nothing => MethodRefFlag.PRIM_RECEIVER
        case _: FloatingPoint => MethodRefFlag.FPRIM_RECEIVER
        case x if x.isPrimitive => MethodRefFlag.PRIM_RECEIVER
        case x if x.isRecord => MethodRefFlag.REC_RECEIVER
        case x if x.isReference => MethodRefFlag.REF_RECEIVER
        case _ => shouldNotReachHere(s"Unexpected receiver type $receiver in method $method")
      })
    }
    MethodRefFlags(flags)
  }

  def adaptIntrinsic(methodReference: MethodReference, intrinsicSymbol: String): CbcFileFormat.MethodReference = {
    val aotData = DirectCallAotData(intrinsicSymbol)
    val mt = methodReference.methodType
    val params = mt.parameterTypes
      .slice(mt.startSpecialParamsCount, mt.parameterCount - mt.endSpecialParamsCount).toSeq
    val sig = CbcFileFormat.Functional(params.map(_.toCbc), mt.returnType.toCbc)
    val refType = CbcFileFormat.AotTypeSignature.ref(CbcFileEncoderAdapter.intrinsicsTypeName)
    CbcFileFormat.MethodReference(intrinsicSymbol, refType, sig, methodRefFlags(mt), Some(aotData))
  }

  def adapt(symbol: Symbol): CbcFileFormat.BytecodeReference = symbol match {
    case symbol: CodeSigSymbol => symbol.sig.toCbc
    case symbol: MethodReference =>
      val mt = symbol.methodType
      if (mt.callKind == CJ_CFUNC) {
        val sig = mt.signature.toCbc
        return CbcFileFormat.MethodReference("<cfunc>", CbcFileFormat.BuiltinSignature.Void, sig, methodRefFlags(mt))
      }
      val declaringClass = symbol.method.getDeclaringClass
      val (refType, cparams) = if (declaringClass.isCangjiePackage) {
        val t = if (env.enabled(CbcOnly) || symbol.method.getCHIRDef.nonEmpty || symbol.method.isCangjieForeign) {
          // Force reference to alt definition (see CbcFileEncoderAdapter.TypeWrapper)
          CbcFileFormat.TypeSignature.ref(CbcFileEncoderAdapter.cbcPackageName(declaringClass.getName))
        } else {
          CbcFileFormat.AotTypeSignature.ref(declaringClass.getName)
        }
        (t, Seq.empty)
      } else {
        assert(symbol.accessKind != SPECIAL || asClassType(symbol.refType.sigType) == declaringClass, s"${symbol.refType.sigType} != $declaringClass")
        val t = symbol.refType.sigType
        (t.toCbc, genericParams(t))
      }
      val aotData = if (env.enabled(CbcOnly)) None else symbol.accessKind match {
        case STATIC | SPECIAL | MUT => Option.when(symbol.method.getCHIRDef.isEmpty && !symbol.method.isCangjieForeign)(DirectCallAotData(symbol.method.getExportedName.toString))
        case VIRTUAL | STATIC_VIRTUAL => Option.when(refType.isInstanceOf[CbcFileFormat.AotTypeSignature])(InterfaceCallAotData(symbol.explicitVNum.get)) // TODO: improve if needed
        case _ => notImplemented(symbol.accessKind)
      }
      val signature = if (symbol.methodType.areVarArgsInitialized) {
        val vaLabel = CbcFileFormat.BuiltinSignature.VarArgLabel
        val sig = symbol.methodType.signature
        val abiSig = sig.copy(returnType = ABI.makeABISigType(sig.returnType), parameterTypes = sig.parameterTypes.map(ABI.makeABISigType))
          .instantiate(cparams, Seq.empty)
        val params  = abiSig.parameterTypes.take(mt.firstVarArg).map(_.toCbc)
          ++ Seq(vaLabel)
          ++ abiSig.parameterTypes.drop(mt.firstVarArg).map(_.toCbc)
        CbcFileFormat.Functional(params, abiSig.returnType.toCbc)
      } else {
        val sig = symbol.method.getSignature
        sig.copy(returnType = ABI.makeABISigType(sig.returnType), parameterTypes = sig.parameterTypes.map(ABI.makeABISigType))
          .instantiate(cparams, Seq.empty).toCbc
      }
      val typeVars = symbol match {
        case imr: InstantiatedMethodReference =>
          imr.instantiatedTypeParameters.map(_.toCbc)
        case _ => Seq.empty
      }
      CbcFileFormat.MethodReference(symbol.method.getName, refType, signature, methodRefFlags(mt), aotData, typeVars = typeVars)
    case symbol: CangjieFieldReference => // Field reference
      symbol.field match {
        case None => CbcFileFormat.NoneFieldReference(symbol.fieldType.toCbc)
        case Some(field) =>
          val aot = Option.when(!env.enabled(CbcOnly) && field.getCHIRDef.isEmpty) {
            if (field.isStatic) {
              StaticFieldAotData(field.getExportedName.toString)
            } else {
              InstanceFieldAotData(symbol.idx.toInt)
            }
          }
          val declaringClass = field.getDeclaringClass
          val refType = if (declaringClass.isCangjiePackage) {
            if (env.enabled(CbcOnly) || field.getCHIRDef.nonEmpty) {
              // Force reference to alt definition (see CbcFileEncoderAdapter.TypeWrapper)
              CbcFileFormat.TypeSignature.ref(CbcFileEncoderAdapter.cbcPackageName(declaringClass.getName))
            } else {
              CbcFileFormat.AotTypeSignature.ref(declaringClass.getName)
            }
          } else {
            symbol.refType.toCbc
          }
          CbcFileFormat.SingleFieldReference(name = field.getName,
            refType = refType, fieldType = symbol.fieldType.toCbc, aotData = aot)
      }
    case symbol: CangjieIndexReference => // Indexed element reference
      val refType = symbol.refType.toCbc
      val fieldType = symbol.fieldType.toCbc
      CbcFileFormat.ConstIndexFieldReference(idx = symbol.idx.toInt,
        refType = refType, fieldType = fieldType)
    case symbol: ConstStringSymbol => StringLiteral(symbol.value.toString)
    case symbol: RawData => CbcFileFormat.RawData(ArraySeq.from(symbol.data))
  }
}

object CbcSignatureAdapter {
  extension (s: Signature) {
    def toCbc: CbcFileFormat.Signature = adaptSignature(s)
  }

  implicit private val typeProvider: TypeProvider = env.getTypeProvider

  private def shouldGenerateFst(sig: SignatureType): Boolean = !sig.isVariableSizeType && !sig.isReference

  private def adaptSignature(signature: Signature): CbcFileFormat.Signature = signature match {
    case SignatureType.Void          => CbcFileFormat.BuiltinSignature.Void
    case SignatureType.Unit          => CbcFileFormat.BuiltinSignature.Unit
    case SignatureType.Nothing       => CbcFileFormat.BuiltinSignature.Nothing
    case SignatureType.Boolean       => CbcFileFormat.BuiltinSignature.Boolean
    case SignatureType.Int8          => CbcFileFormat.BuiltinSignature.I8
    case SignatureType.UInt8         => CbcFileFormat.BuiltinSignature.U8
    case SignatureType.Int16         => CbcFileFormat.BuiltinSignature.I16
    case SignatureType.UInt16        => CbcFileFormat.BuiltinSignature.U16
    case SignatureType.Int32         => CbcFileFormat.BuiltinSignature.I32
    case SignatureType.UInt32        => CbcFileFormat.BuiltinSignature.U32
    case SignatureType.UnicodeChar32 => CbcFileFormat.BuiltinSignature.UChar32
    case SignatureType.Int64         => CbcFileFormat.BuiltinSignature.I64
    case SignatureType.UInt64        => CbcFileFormat.BuiltinSignature.U64
    case SignatureType.AddrInt       => CbcFileFormat.BuiltinSignature.IAddr
    case SignatureType.AddrUInt      => CbcFileFormat.BuiltinSignature.UAddr
    case SignatureType.BString       => CbcFileFormat.BuiltinSignature.BString
    case SignatureType.Float16       => CbcFileFormat.BuiltinSignature.F16
    case SignatureType.Float32       => CbcFileFormat.BuiltinSignature.F32
    case SignatureType.Float64       => CbcFileFormat.BuiltinSignature.F64

    case SignatureType.ThisTypeInfo => CbcFileFormat.BuiltinSignature.IAddr

    case mt: MethodSignature => CbcFileFormat.Functional(mt.parameterTypes.map(_.toCbc), mt.returnType.toCbc)

    case sig: SignatureType.Record =>
      assert(!asClassType(sig).isUniversalGeneric, s"erased signature type: ${sig.toJETSignature}")
      if (env.enabled(CbcOnly) || sig.symType.isCHIRDef) CbcFileFormat.TypeSignature.rec(sig.name, shouldGenerateFst(sig))
      else CbcFileFormat.AotTypeSignature.rec(sig.name, shouldGenerateFst(sig))

    case sig: SignatureType.CangjieReference =>
      assert(!asClassType(sig).isUniversalGeneric, s"erased signature type: ${sig.toJETSignature}")
      adaptFunctional(sig).getOrElse {
        if (env.enabled(CbcOnly) || sig.symType.isCHIRDef) CbcFileFormat.TypeSignature.ref(sig.name)
        else CbcFileFormat.AotTypeSignature.ref(sig.name)
      }

    case sig: SignatureType.InstantiatedType   =>
      adaptFunctional(sig).getOrElse {
        if (env.enabled(CbcOnly) || sig.symType.isCHIRDef) CbcFileFormat.TypeSignature(sig.name, sig.instantiatedTypeParameters.map(_.toCbc), sig.isReference, shouldGenerateFst(sig))
        else CbcFileFormat.AotTypeSignature(sig.name, sig.instantiatedTypeParameters.map(_.toCbc), sig.isReference, shouldGenerateFst(sig))
      }

    case sig: SignatureType.CangjieArray       => CbcFileFormat.CangjieArray(sig.elemType.toCbc)
    case sig: SignatureType.CPointer           => CbcFileFormat.CPointer(sig.pointee.toCbc)
    case sig: SignatureType.VArray             => CbcFileFormat.VArray(sig.elemType.toCbc, sig.length)
    case sig: SignatureType.LocalTypeVariable  => CbcFileFormat.FuncTypeVariable(sig.idx)
    case sig: SignatureType.ClassTypeVariable  => CbcFileFormat.ClassTypeVariable(sig.idx)

    case sig: SignatureType.Tuple => CbcFileFormat.Tuple(sig.params.map(_.toCbc))
    case sig: SignatureType.PackedTuple => CbcFileFormat.PackedTupleHack(sig.params.map(_.toCbc))
    case sig: SignatureType.Box => CbcFileFormat.Box(sig.base.toCbc)

    case sig: SignatureType.ZeroSizedEnum => CbcFileFormat.PrimitiveEnum(sig.name, sig.params.map(_.toCbc))
    case sig: SignatureType.PrimitiveBasedEnum => CbcFileFormat.PrimitiveEnum(sig.name, sig.params.map(_.toCbc))
    case sig: SignatureType.UnionBasedEnum => CbcFileFormat.UnionEnum(sig.name, sig.params.map(_.toCbc))
    case sig: SignatureType.ClassBasedEnum =>
      if (env.enabled(CbcOnly) || sig.symType.isCHIRDef) CbcFileFormat.TypeSignature(sig.name, sig.params.map(_.toCbc), sig.isReference, shouldGenerateFst(sig))
      else CbcFileFormat.AotTypeSignature(sig.name, sig.params.map(_.toCbc), sig.isReference, shouldGenerateFst(sig))
    case sig: SignatureType.OptionLikeEnum =>
      CbcFileFormat.OptionSignature(sig.name, sig.params.map(_.toCbc), sig.isReference, shouldGenerateFst(sig))

    case sig: SignatureType.ArraySlice => notImplemented(sig)
    case sig: SignatureType.JavaArray => notImplemented(sig)
    case sig: SignatureType.CangjieEnumWrapper => shouldNotReachHere(sig)
    case sig: SignatureType.NullableWrapper    => shouldNotReachHere(sig)
    case sig: SignatureType.NonNullableWrapper => shouldNotReachHere(sig)
  }

  @tailrec
  private def adaptFunctional(sig: SignatureType): Option[CbcFileFormat.Functional] = sig match {
    case sig: SignatureType.CangjieReference if sig.isCangjieLambdaSuper => // $Ci
      adaptFunctional(asClassType(sig).getSuperClassSig)
    case sig: SignatureType.InstantiatedReference if sig.isCangjieLambdaSuper => // $Cg
      Some(CbcFileFormat.Functional(sig.instantiatedTypeParameters.init.map(_.toCbc), sig.instantiatedTypeParameters.last.toCbc))
    case _ =>
      None
  }
}
