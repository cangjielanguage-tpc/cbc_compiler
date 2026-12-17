/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.compiler.cbc

import java.io.IOException
import java.nio.file.{Files, Path as NativePath, Paths, StandardCopyOption}

import com.huawei.excelsior.common.CodeHelpers.shouldNotReachHere
import com.huawei.excelsior.jet.compiler.TypeProvider
import com.huawei.excelsior.jet.compiler.abi.cbc.PlatformCBC
import com.huawei.excelsior.jet.compiler.symlevel.{Method, MethodSignature, SignatureType}
import com.huawei.excelsior.jet.compiler.symlevel.Type.asClassType
import xscala.io.{Path, TextOutput}

import scala.collection.mutable
import scala.util.Using

private[cbc] object CFuncWrapperGenerator {

  def generate(methods: Seq[Method], output: Path, platform: PlatformCBC, cangjieHome: Option[String], keepSource: Boolean)
              (implicit typeProvider: TypeProvider): Option[String] = {
    if (methods.isEmpty) {
      return None
    }

    val extension = if (platform.isDarwin) ".dylib" else ".so"
    val name = Paths.get(output.toString).toAbsolutePath
    val stem = name.getFileName.toString.stripSuffix(".cbc") + ".wrappers"
    val libraryName = s"lib$stem$extension"

    val temp = Files.createTempDirectory(name.getParent, ".cbc-wrappers-")
    val source = temp.resolve(s"$stem.c")
    val objectFile = temp.resolve(s"$stem.o")
    val library = temp.resolve(libraryName)

    try {
      generateSource(methods, source, platform)
      if (keepSource) {
        Files.copy(source, name.resolveSibling(source.getFileName), StandardCopyOption.REPLACE_EXISTING)
      }

      compile(source, objectFile, library, platform, extension, cangjieHome)

      Files.move(objectFile, name.resolveSibling(objectFile.getFileName), StandardCopyOption.REPLACE_EXISTING)
      Files.move(library, name.resolveSibling(libraryName), StandardCopyOption.REPLACE_EXISTING)
      Some(stem)
    } finally {
      Files.deleteIfExists(library)
      Files.deleteIfExists(objectFile)
      Files.deleteIfExists(source)
      Files.deleteIfExists(temp)
    }
  }

  private def generateSource(methods: Seq[Method], source: NativePath, platform: PlatformCBC)
                            (implicit typeProvider: TypeProvider): Unit = {
    val types = new CTypeDeclarations
    for (m <- methods; t <- m.getSignature.parameterTypes :+ m.getSignature.returnType) {
      types.register(t)
    }
    Using.resource(TextOutput.from(Path(source.toString))) { out =>
      new Emitter(types, out, platform).emit(methods)
    }
  }

  private def compile(source: NativePath, objectFile: NativePath, library: NativePath, platform: PlatformCBC, extension: String,
                      cangjieHome: Option[String]): Unit = {
    val home = cangjieHome
      .orElse(Option(System.getenv("CANGJIE_HOME"))
      .filter(_.nonEmpty))
      .getOrElse(throw new IOException("Building C wrappers requires -cangjiehome or CANGJIE_HOME"))
    val sdk = Paths.get(home).toAbsolutePath

    runCc(Seq("cc", "-fPIC", "-fvisibility=hidden", "-I", sdk.resolve("include").toString,
      "-c", source.toString, "-o", objectFile.toString), objectFile)

    val linkFlags = if (platform.isDarwin)
      Seq("-dynamiclib", "-Wl,-undefined,error")
    else
      Seq("-shared", "-Wl,-z,defs")

    val engine = sdk.resolve(s"tools/lib/libcbcengine$extension")
    runCc(Seq("cc") ++ linkFlags ++ Seq("-o", library.toString, objectFile.toString, engine.toString), library)
  }

  private def runCc(command: Seq[String], output: NativePath): Unit = {
    val status = new ProcessBuilder(command*).inheritIO().start().waitFor()
    if (status != 0) {
      throw new IOException(s"cc failed to build ${output.getFileName} (exit $status)")
    }
  }

  private class Emitter(types: CTypeDeclarations, out: TextOutput, platform: PlatformCBC) {
    import SignatureType.*

    private def quoted(value: String): String = {
      "\"" + value.flatMap {
        case '\\' => "\\\\"
        case '"'  => "\\\""
        case '\n' => "\\n"
        case '\r' => "\\r"
        case c    => c.toString
      } + "\""
    }

    def emit(methods: Seq[Method]): Unit = {
      out.println("""#include <cbc_engine.h>
                    |#include <stdatomic.h>
                    |#include <stdint.h>
                    |#include <stdlib.h>
                    |""".stripMargin)
      types.emit(out)
      emitHandleResolver()
      for ((m, i) <- methods.zipWithIndex) { emitWrapper(m, i) }
      emitRegistration(methods)
    }

    private def methodOwner(method: Method): String = {
      quoted(CbcFileEncoderAdapter.cbcPackageName(method.getDeclaringClass, hasDefinition = true))
    }

    private def localWrapperName(index: Int): String = s"cbc_cfunc_local_$index"

    private def emitRegistration(methods: Seq[Method]): Unit = {
      out.println("""static __attribute__((constructor)) void cbc_cfunc_register(void)
                    |{
                    |    static const CbcCFuncWrapper wrappers[] = {""".stripMargin)
      for ((method, i) <- methods.zipWithIndex) {
        val owner = methodOwner(method)
        val name = quoted(method.getName)
        out.println(s"        { $owner, $name, (CbcCFuncWrapperAddress)${localWrapperName(i)} },")
      }
      out.println("""    };
                    |    if (engine_register_cfunc_wrappers(wrappers, sizeof(wrappers) / sizeof(wrappers[0])) != CBC_OK) {
                    |        abort();
                    |    }
                    |}""".stripMargin)
    }

    private def emitWrapper(method: Method, index: Int): Unit = {
      val sig = method.getSignature
      val indexedParams = sig.parameterTypes.zipWithIndex
      val params = indexedParams.map { case (t, i) => s"${types.typeName(t)} arg_$i" }
      val parameters = if (params.isEmpty) "void" else params.mkString(", ")

      val resultType = types.typeName(sig.returnType)
      val returnsValue = resultType != "void"
      val local = localWrapperName(index)

      out.println(s"static $resultType $local($parameters)")
      out.println("{")

      if (returnsValue) {
        out.println(s"    $resultType result = {0};")
      }

      emitHandleLookup(method)

      val result = if (returnsValue) "&result" else "NULL"
      val arguments = indexedParams.map { case (t, i) => invocationArgument(t, i) }
      val invocation = (Seq("fuh", result) ++ arguments).mkString(", ")
      out.println(s"    engine_invoke_function($invocation);")

      if (returnsValue) {
        out.println("    return result;")
      }
      out.println("}\n")

      val declaration = s"$resultType cbc_cfunc_wrapper_$index($parameters)"
      val symbol = (if (platform.isDarwin) "_" else "") + method.getName
      val forwardedArgs = indexedParams.map { case (_, i) => s"arg_$i" }.mkString(", ")
      val returnPrefix = if (returnsValue) "return " else ""

      emitExport(declaration, symbol)
      out.println(declaration)
      out.println("{")
      out.println(s"    $returnPrefix$local($forwardedArgs);")
      out.println("}\n")
    }

    private def emitExport(declaration: String, symbol: String): Unit = {
      val exportedDeclaration = s"__attribute__((visibility(\"default\"))) $declaration"

      if (!platform.isDarwin && symbol.contains(':')) {
        // GCC passes the label through to the assembler; Clang quotes it itself.
        out.println(s"""#if defined(__ELF__) && defined(__GNUC__) && !defined(__clang__)
                       |$exportedDeclaration __asm__(${quoted(quoted(symbol))});
                       |#else
                       |$exportedDeclaration __asm__(${quoted(symbol)});
                       |#endif""".stripMargin)
      } else {
        out.println(s"$exportedDeclaration __asm__(${quoted(symbol)});")
      }
    }

    private def emitHandleLookup(method: Method): Unit = {
      val owner = methodOwner(method)
      val name = quoted(method.getName)
      out.println(s"""    static _Atomic(struct FunctionHandle*) cached_fuh = NULL;
                     |    struct FunctionHandle* fuh = atomic_load(&cached_fuh);
                     |    if (__builtin_expect(fuh == NULL, 0)) {
                     |        fuh = cbc_cfunc_resolve(&cached_fuh, $owner, $name);
                     |    }""".stripMargin)
    }

    private def emitHandleResolver(): Unit = {
      out.println("""static __attribute__((cold, noinline)) struct FunctionHandle* cbc_cfunc_resolve(
                    |    _Atomic(struct FunctionHandle*)* cache, const char* owner, const char* name)
                    |{
                    |    CbcFunction function = {0};
                    |    if (engine_query_function(&function, owner, name, 0) != CBC_OK || function.fuh == NULL) {
                    |        abort();
                    |    }
                    |    atomic_store(cache, function.fuh);
                    |    return function.fuh;
                    |}
                    |""".stripMargin)
    }

    // Match the engine's va_arg types where C's default promotions differ.
    private def invocationArgument(t: SignatureType, index: Int): String = t match {
      case _: CPointer | BString | _: VArray => s"(void*)arg_$index"
      case _ if t.isRecord                   => s"(void*)&arg_$index"
      case Boolean | UInt8 | UInt16          => s"(unsigned)arg_$index"
      case AddrInt                           => s"(int64_t)arg_$index"
      case AddrUInt                          => s"(uint64_t)arg_$index"
      case Float16                           => s"(double)arg_$index"
      case _                                 => s"arg_$index"
    }
  }

  private class CTypeDeclarations(implicit typeProvider: TypeProvider) {
    import SignatureType.*

    private val names = mutable.LinkedHashMap.empty[SignatureType, String]
    private val declarations = mutable.ArrayBuffer.empty[String]

    def register(t: SignatureType): Unit = t match {
      case CPointer(t: SignatureType) => register(t)
      case CPointer(s: MethodSignature) => registerFunctionPointer(t, s)
      case t: Record => registerRecord(t)
      case t: VArray => registerArray(t)
      case _ => typeName(t)
    }

    private def registerFunctionPointer(t: SignatureType, signature: MethodSignature): Unit = {
      registerNamedType(t) {
        register(signature.returnType)
        signature.parameterTypes.foreach(register)

        val params = parameters(signature.parameterTypes.map(typeName))
        s"typedef ${typeName(signature.returnType)} (*${typeName(t)})($params);"
      }
    }

    private def registerRecord(t: Record): Unit = {
      registerNamedType(t) {
        declarations += s"typedef struct ${typeName(t)} ${typeName(t)};"

        val fields = asClassType(t.symType).getFields.filterNot(_.isStatic).toSeq
        fields.foreach(f => register(f.getType))

        val body = fields.zipWithIndex.map { case (f, i) => s"    ${typeName(f.getType)} field_$i;" }.mkString("\n")
        s"struct ${typeName(t)} {\n$body\n};"
      }
    }

    private def registerArray(t: VArray): Unit = {
      registerNamedType(t) {
        register(t.elemType)
        s"typedef ${typeName(t.elemType)} ${typeName(t)}[${t.length}];"
      }
    }

    private def registerNamedType(t: SignatureType)(declaration: => String): Unit = {
      if (!names.contains(t)) {
        names(t) = s"cbc_cfunc_type_${names.size}"
        declarations += declaration
      }
    }

    def typeName(t: SignatureType): String = t match {
      case Void | Unit | Nothing      => "void"
      case Boolean                    => "_Bool"
      case Int8                       => "int8_t"
      case UInt8                      => "uint8_t"
      case Int16                      => "int16_t"
      case UInt16                     => "uint16_t"
      case Int32                      => "int32_t"
      case UInt32 | UnicodeChar32     => "uint32_t"
      case Int64                      => "int64_t"
      case UInt64                     => "uint64_t"
      case AddrInt                    => "intptr_t"
      case AddrUInt                   => "uintptr_t"
      case Float16                    => "_Float16"
      case Float32                    => "float"
      case Float64                    => "double"
      case BString                    => "char*"
      case CPointer(t: SignatureType) => s"${typeName(t)}*"
      case _                          => names.getOrElse(t, shouldNotReachHere(s"Unsupported or unregistered CFunc wrapper type: $t"))
    }

    def emit(out: TextOutput): Unit = {
      declarations.foreach(out.println)
      out.println()
    }

    private def parameters(types: Seq[String]): String = if (types.isEmpty) "void" else types.mkString(", ")
  }
}
