/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.common.Arch
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.*
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import xscala.io.ByteBuffer

class CbcFileEncoderSuite extends AnyFunSuite with Matchers {

  private def encodedConstraints(constraints: Seq[Signature]): Seq[Int] = {
    val builder = CbcFileFormat.newBuilder()
    val extension = builder.newExtensionBuilder()
    extension.setExtendedType(BuiltinSignature.I32)
    extension.setGenericConstraints(constraints)
    val buffer = ByteBuffer()
    CbcFileEncoder(builder.build()).generate(buffer)
    val bytes = buffer.toByteArray
    val header = java.nio.ByteBuffer.wrap(bytes).order(java.nio.ByteOrder.LITTLE_ENDIAN)
    var position = header.getInt(32)
    def uleb(): Int = {
      var result = 0
      var shift = 0
      var value = 0
      while ({
        value = bytes(position) & 0xff
        position += 1
        result |= (value & 0x7f) << shift
        shift += 7
        (value & 0x80) != 0
      }) {}
      result
    }
    uleb() should be > 0
    val offset = uleb()
    position = header.getInt(8) + offset
    uleb() shouldBe BuiltinSignature.I32.ordinal
    uleb() shouldBe 0
    val values = scala.collection.mutable.ArrayBuffer.empty[Int]
    if (constraints.nonEmpty) {
      values += uleb()
      values += uleb()
      if (constraints.exists(_ != BuiltinSignature.Nil)) {
        values += uleb()
        val size = uleb()
        values += size
        val end = position + size
        while (position < end) {
          values += uleb()
        }
      }
    }
    values += uleb()
    values.toSeq
  }

  test("Extension constraints encode arity and include bounds only when needed") {
    encodedConstraints(Seq.empty) shouldBe Seq(0)
    encodedConstraints(Seq.fill(3)(BuiltinSignature.Nil)) shouldBe Seq(5, 3, 0)
    encodedConstraints(Seq(BuiltinSignature.I64)) shouldBe Seq(5, 1, 10, 1, BuiltinSignature.I64.ordinal, 0)
    encodedConstraints(Seq(BuiltinSignature.Nil, BuiltinSignature.I64, BuiltinSignature.Nil)) shouldBe
      Seq(5, 3, 10, 3, 0, BuiltinSignature.I64.ordinal, 0, 0)
  }

  test("Extension parser preserves positional constraints in either order") {
    for (lines <- Seq(
      Seq("@type_vars 2", "@constraints Nil I[%0] @ref"),
      Seq("@constraints Nil I[%0] @ref", "@type_vars 2"),
      Seq("@constraints Nil I[%0] @ref"))) {
      val builder = CbcFileFormat.newBuilder()
      NewAsmParser(builder, Seq("@extension Container[%0, %1] @ref") ++ lines ++ Seq("@end"), Arch.AMD64).parse() shouldBe true
      builder.build().extensions.head.genericConstraints shouldBe
        Seq(BuiltinSignature.Nil, TypeSignature("I", Seq(ClassTypeVariable(0)), true))
    }
  }

  test("Extension parser rejects mismatched arity in either order") {
    for (lines <- Seq(
      Seq("@type_vars 2", "@constraints I @ref"),
      Seq("@constraints I @ref", "@type_vars 2"))) {
      val builder = CbcFileFormat.newBuilder()
      NewAsmParser(builder, Seq("@extension Container[%0] @ref") ++ lines ++ Seq("@end"), Arch.AMD64).parse() shouldBe false
    }
  }


  test("Single type") {
    val builder = CbcFileFormat.newBuilder()
    val typeBuilder = builder.newTypeBuilder()
    typeBuilder.setName("default")

    val methodBuilder = typeBuilder.newMethodBuilder()
    methodBuilder.setName("foo")
    methodBuilder.setSignature(Functional(Seq(BuiltinSignature.I32), BuiltinSignature.I64))

    val buffer = ByteBuffer()
    CbcFileEncoder(builder.build()).generate(buffer)
    buffer.toByteArray
  }
}
