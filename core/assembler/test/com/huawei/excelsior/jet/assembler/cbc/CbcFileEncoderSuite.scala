/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.{BuiltinSignature, Functional, SynchronizationKind, SynchronizationLayout}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import xscala.io.ByteBuffer

class CbcFileEncoderSuite extends AnyFunSuite with Matchers {

  test("Single type") {
    val builder = CbcFileFormat.newBuilder()
    val typeBuilder = builder.newTypeBuilder()
    typeBuilder.setName("default")

    val methodBuilder = typeBuilder.newMethodBuilder()
    methodBuilder.setName("foo")
    methodBuilder.setSignature(Functional(Seq(BuiltinSignature.I32), BuiltinSignature.I64))

    val buffer = ByteBuffer()
    CbcFileEncoder(builder.build()).generate(buffer)
    buffer.toByteArray(3) shouldBe CbcFileEncoder.FILE_VERSION
  }

  test("Synchronization layout uses the extended file version") {
    val builder = CbcFileFormat.newBuilder()
    val typeBuilder = builder.newTypeBuilder()
    typeBuilder.setName("std.sync:Monitor")
    typeBuilder.setSynchronizationLayout(SynchronizationLayout(SynchronizationKind.Monitor, slotSize = 168))

    val buffer = ByteBuffer()
    CbcFileEncoder(builder.build()).generate(buffer)
    val bytes = buffer.toByteArray
    bytes(3) shouldBe CbcFileEncoder.SYNC_LAYOUT_FILE_VERSION
    bytes.containsSlice(Array[Byte](0x0a, 3, 0xa8.toByte, 1, 0)) shouldBe true
  }
}
