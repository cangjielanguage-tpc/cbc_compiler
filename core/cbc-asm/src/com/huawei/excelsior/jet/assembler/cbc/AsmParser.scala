/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.assembler.cbc

import com.huawei.excelsior.common.Environment.TARGET_CPU_ARCH
import com.huawei.excelsior.jet.assembler.cbc.CbcFileFormat.*
import com.huawei.excelsior.jet.assembler.objfile.AotObjectWriter
import com.huawei.excelsior.jet.assembler.cbc.isa12.Assembler
import com.huawei.excelsior.objfile.elf.Elf64Writer
import xscala.io.{DataOutput, stderr, stdout}

import java.nio.file.{Files, Paths}
import scala.jdk.CollectionConverters.*
import scala.util.Using

object AsmParser {
  def main(args: Array[String]): Unit = {
    try {
      sys.exit(run(args))
    } catch {
      case e: Throwable =>
        stderr.println()
        stderr.println("Unexpected internal error:")
        stderr.printStackTrace(e)
        sys.exit(1)
    }
  }

  private def printHelp(): Unit = {
    stdout.println("CBC Assembler Proto")
    stdout.println("Usage: java -jar cbc-asm.jar <asm-file>")
  }

  private def constructOutputPath(str: String): String = {
    var outputPath = str
    if (outputPath.endsWith(".asm")) {
      outputPath = outputPath.stripSuffix(".asm")
    }
    outputPath + ".cbc"
  }

  /** The object file sits beside the `.cbc` and shares its base name. */
  private def constructObjectPath(str: String): String = constructOutputPath(str).stripSuffix(".cbc") + ".o"
  
  private def run(args: Array[String]): Int = {
    if (args.isEmpty || args.head == "--help") {
      printHelp()
      return if (args.isEmpty) 1 else 0
    }

    val inputPath = Paths.get(args(0)).normalize()

    val builder = CbcFileFormat.newBuilder()
    builder.setBytecodeVersion(Assembler.BYTECODE_VERSION)
    builder.setFingerprint(fingerprint(inputPath))

    stdout.println(s"Assembling $inputPath")
    val lines = Files.readAllLines(inputPath)
    val parser = NewAsmParser(builder, lines.asScala.toSeq, TARGET_CPU_ARCH)
    if (!parser.parse()) {
      return 2
    }
    val cbcFile = builder.build()

    // Both artifacts describe the same unit and share the numbering of its
    // reference tables, so the numbering is collected once, from the built
    // file, and handed to both writers.
    val unitRefs = cbcFile.aotUnitRefs

    Using.resource(DataOutput.fromFile(constructOutputPath(inputPath.toString))) { out =>
      CbcFileEncoder.gen(cbcFile, unitRefs, out)
    }

    // The two files are written by two writers, in that order, rather than by
    // one orchestrator: the object is an addition to the `.cbc`, not a
    // replacement, and folding them together is a later cleanup.
    if (hasAotMethods(cbcFile)) {
      val objectFile = AotObjectWriter.write(unitRefs, parser.foreignSymbols, TARGET_CPU_ARCH)
      Using.resource(DataOutput.fromFile(constructObjectPath(inputPath.toString))) { out =>
        Elf64Writer.writeTo(objectFile, out)
      }
    }
    0
  }

  private def hasAotMethods(file: CbcFile): Boolean = {
    val fromTypes = file.types.exists(_.methods.exists(_.aotCode.isDefined))
    val fromExtensions = file.extensions.exists(_.methods.exists(_.aotCode.isDefined))
    fromTypes || fromExtensions
  }

  /** The fingerprint of the unit, recorded both in the `.cbc` header and in the
    * object's descriptor.
    *
    * It is the input file's base name, which is what the harness names the
    * library after.
    */
  private def fingerprint(path: java.nio.file.Path): String = {
    val name = path.getFileName.toString
    if (name.endsWith(".asm")) name.stripSuffix(".asm") else name
  }
}
