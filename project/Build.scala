/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package build

import build.Utils.{ProjectOps, directorySize, showAllFiles}
import sbt.*
import sbt.Keys.*
import sbt.plugins.JUnitXmlReportPlugin
import sbtassembly.*
import sbtassembly.AssemblyKeys.*

import java.io.{File, FileInputStream}
import java.security.MessageDigest
import scala.sys.process._

object Build {

  lazy val projectRoot = file(".")

  lazy val env = Env.load(projectRoot / "env.properties", projectRoot / "core" / "chir-lib" / "schema")

  lazy val thisBuildSettings = Def.settings(
    scalaVersion := "3.3.3",
    organization := "com.huawei.excelsior",

    scalacOptions ++= Seq(
      "-release", "8",
      "-source", "3.0",
      "-explain",
      "-explain-types",
      "-deprecation",
      "-unchecked",
      "-Werror",
    ),

    javacOptions ++= {
      val javaVersion = System.getProperty("java.version")
      if (javaVersion != null && javaVersion.startsWith("1.")) {
        Seq.empty
      } else {
        Seq("--release", "8")
      }
    },

    // Setup `env` setting to observe environment settings from SBT REPL session
    Env.settingKey.withRank(KeyRanks.Invisible) := env,
  )

  lazy val javaTestSettings = Def.settings(
    libraryDependencies ++= Seq(
      "junit" % "junit" % "4.12" % Test,
      "org.easymock" % "easymock" % "5.1.0" % Test,
    ),
  )

  lazy val commonTestSettings = Seq(
    libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.14" % Test,
    libraryDependencies += "org.scalatestplus" %% "scalacheck-1-17" % "3.2.14.0" % Test,
    Test / testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-oIC"),
    Test / run / javaOptions += "-ea",
    Test / parallelExecution := false,
  )

  lazy val flatbuffersVersion: String = {
    val versionLine = s"${env.flatc} --version".!!.trim
    val version = versionLine.stripPrefix("flatc version ").trim
    println(s"[info] Flatbuffers version detected from flatc: $version")
    version
  }

  lazy val flatbuffersSettings = Def.settings(
    libraryDependencies += "com.google.flatbuffers" % "flatbuffers-java" % flatbuffersVersion,
  )

  private def nativeImageBinary: Option[String] = {
    def usable(path: String): Boolean = {
      val file = new File(path)
      file.isFile && file.canExecute
    }
    Some(env.graalvm).filter(usable)
  }

  private def md5Hex(file: File): String = {
    val digest = MessageDigest.getInstance("MD5")
    val in = new FileInputStream(file)
    try {
      val buffer = new Array[Byte](64 * 1024)
      var read = 0
      while ({ read = in.read(buffer); read >= 0 }) digest.update(buffer, 0, read)
    } finally in.close()
    digest.digest().map(b => f"${b & 0xff}%02x").mkString
  }

  private def writeNativeInfo(jar: File, native: File, log: Logger): Unit = {
    val base = native.getName.stripSuffix("-native")
    val info = new File(native.getParentFile, s"$base-native.info")
    val content =
      s"""$base-jar.md5 = ${md5Hex(jar)}
         |$base-native.md5 = ${md5Hex(native)}
         |""".stripMargin
    IO.write(info, content)
    log.info(s"Wrote $info")
  }

  lazy val copyAotJar = taskKey[File]("Copies the assembled aot.jar to cbc-compiler.jar")

  private val staticNolibcFlags = Seq("--static-nolibc")

  private lazy val staticMuslFlags: Seq[String] = {
    if (env.arch == "amd64") {
      // Fully static executable linked against musl libc
      //   https://www.graalvm.org/jdk25/reference-manual/native-image/guides/build-static-executables/
      // at the time of writing glibc is not supported
      Seq("--static", "--libc=musl")
    } else {
      // GraalVM does not support --libc=musl on aarch64 (https://github.com/oracle/graal/pull/14623)
      println("[warn] GraalVM does not support --libc=musl on aarch64; falling back to --static-nolibc")
      staticNolibcFlags
    }
  }

  private def nativeImageSettings(outputName: String, jarTask: TaskKey[File] = assembly) = Def.settings(
    nativeImageTask(outputName, jarTask, fullyStatic = false),
    nativeImageTask(outputName, jarTask, fullyStatic = true),
  )

  private def nativeImageTask(outputName: String, jarTask: TaskKey[File], fullyStatic: Boolean) = {
    val (name, flags) = if (fullyStatic) ("nativeImageStatic", staticMuslFlags)
                        else             ("nativeImage"      , staticNolibcFlags)
    TaskKey[Unit](name,
      s"Builds target/$outputName using GraalVM Native Image (${flags.mkString(" ")})") := {
      val jar = jarTask.value
      val output = target.value / outputName
      val log = streams.value.log

      nativeImageBinary match {
        case None => throw new MessageOnlyException(s"native-image not found for graalvm=${env.graalvm}")

        case Some(binary) =>
          log.info(s"Building $outputName with $binary")
          val command = Seq(
            binary,
            "-J-Xmx5g",
            "-O3",
            // JEP 498 (JDK 24+): scala.runtime.LazyVals$ (scala3-library <= 3.3.x)
            // calls sun.misc.Unsafe::objectFieldOffset, which warns at image runtime.
            // Remove together with the scala 3.8 upgrade (https://github.com/scala/scala3/pull/24109).
            "--sun-misc-unsafe-memory-access=allow",
          ) ++ flags ++ Seq(
            s"-J-XX:ActiveProcessorCount=${env.graalvmParallelism}",
            "-jar", jar.absolutePath,
            "-o", output.absolutePath,
          )
          if (command.! != 0) {
            throw new MessageOnlyException(s"native-image failed: ${command.mkString(" ")}")
          }
          writeNativeInfo(jar, output, log)
      }
    }
  }

  lazy val commonSourceLayout = Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "src")
  lazy val commonTestLayout   = Test    / unmanagedSourceDirectories := Seq(baseDirectory.value / "test")

  lazy val commonSourceTestLayout = Seq(commonSourceLayout, commonTestLayout)

  lazy val chirLibTest = taskKey[Unit]("Run CHIR library unit tests")

  lazy val all = (project in projectRoot)
    .settings(
      chirLibTest := {
        (chirLib / Test / test).value
        (chirLib / Test / packageBin).value
        ()
      },
      chirLibTest / aggregate := false,
      addCommandAlias("test", "tests/test"),
      addCommandAlias("jar", "compiler/copyAotJar"),
      addCommandAlias("compile", "compiler/compile"),
      addCommandAlias("clean", "all/clean;all/cleanAll"),

      TaskKey[Unit]("cleanAll") := Def.task {
        val log = streams.value.log
        val baseDir = baseDirectory.value

        log.info("Removing all target dirs")
        val targetDirs = (baseDir ** "target").get.filter(_.isDirectory)
        for (dir <- targetDirs if !dir.getAbsolutePath.contains("project")) {
          log.info(s"Removing $dir")
          IO.delete(dir)
        }
      }.value,
    )

  lazy val tests = (project in (projectRoot / "target/tests"))
    .aggregate(assembler, commonJavaLib, commonRtCompiler, compilerCommon, opt, cbcAsm, objfile)

  private def compilerAssemblySettings(alwaysExcludeScalaStdLib: Boolean = false, keepTasty: Boolean = false) =
    Def.settings(
      Compile / packageBin / packageOptions := Seq(),
      assembly / assemblyExcludedJars := {
        val classpath = (assembly / fullClasspath).value
        val excludeList = Seq("jdk8_rt") ++ (if (alwaysExcludeScalaStdLib) Seq("scala-library", "scala3-library") else Seq.empty)
        classpath.filter { entry =>
          val absolutePath = entry.data.absolutePath
          excludeList exists (absolutePath.contains(_))
        }
      },

      assembly / assemblyMergeStrategy := {
        case PathList(ps *) if !keepTasty && {
          val lastEntry = ps.last
          lastEntry.endsWith(".tasty") || lastEntry == "module-info.class"
        } =>
          MergeStrategy.discard

        case x =>
          val oldStrategy = (assembly / assemblyMergeStrategy).value
          oldStrategy(x)
      },
    )

  lazy val compiler = (project in file("core/compiler"))
    .dependsOn(starterAOT)
    .dependsOn(xscalaVMDependent)
    .settings(
      compilerAssemblySettings(),
      target := baseDirectory.value / "target/aot",
      assembly / mainClass := Some("com.huawei.excelsior.jet.compiler.starter.AOTStarter"),
      assembly / assemblyOutputPath := target.value / "aot.jar",
      nativeImageSettings("cbc-compiler-native", copyAotJar),
      copyAotJar := {
        val jar = assembly.value
        val copy = target.value / "cbc-compiler.jar"
        IO.copyFile(jar, copy)
        val script = (ThisBuild / baseDirectory).value / "scripts" / "cbc-compiler"
        val launcher = target.value / script.getName
        IO.copyFile(script, launcher)
        streams.value.log.info(s"Copied $jar to $copy, $script to $launcher")
        copy
      },
    )

  lazy val xscalaVMDependent = (project in file("core/xscala-vm-dependent"))
    .settings(
      Compile / unmanagedSourceDirectories := Seq(
        baseDirectory.value / "src" / "jdk",
        baseDirectory.value / "src" / "share",
      )
    )

  lazy val chirLib = (project in file("core/chir-lib"))
    .dependsOn(commonJavaLib)
    .settings(flatbuffersSettings)
    .settings(Test / packageBin / artifactPath := target.value / "chir-lib-tests.jar")
    .settings(commonSourceTestLayout)
    .settings(commonTestSettings)
    .settings(
      // Supported CHIR versions and the default one (configurable via `chir.defaultVersion`
      // in env.properties or `-Dchir.defaultVersion=<n>`) are collected from the schema dirs.
      Compile / sourceGenerators += Def.task {
        val versions = env.chirVersions
        val file = (Compile / sourceManaged).value / "com/huawei/excelsior/jet/compiler/chir/CHIRConfig.scala"
        val matchCases = versions.map(v => s"    case $v => v$v.PackageImpl.fromBytes(bytes)").mkString("\n")
        val mutatorCases = versions.map(v => s"    case $v => v$v.PackageImpl.fromBytes(bytes)").mkString("\n")
        val emptyCases = versions.map(v => s"    case $v => v$v.PackageImpl.empty(name)").mkString("\n")
        val content =
          s"""// Generated by the build from the core/chir-lib/schema/v<n> dirs. Do not edit.
             |package com.huawei.excelsior.jet.compiler.chir
             |
             |import com.huawei.excelsior.common.CodeHelpers.*
             |
             |private[chir] object CHIRConfig {
             |  val defaultVersion = ${env.chirDefaultVersion}
             |
             |  def newPackage(bytes: Array[Byte], version: Int): CHIR.Package = version match {
             |$matchCases
             |    case _ => notImplemented("unsupported CHIR version", version)
             |  }
             |
             |  def newEditable(bytes: Array[Byte], version: Int): EditableCHIR.Package = version match {
             |$mutatorCases
             |    case _ => notImplemented("unsupported CHIR version", version)
             |  }
             |
             |  def newEditable(name: String, version: Int): EditableCHIR.Package = version match {
             |$emptyCases
             |    case _ => notImplemented("unsupported CHIR version", version)
             |  }
             |}
             |""".stripMargin
        if (!(file.exists() && IO.read(file) == content)) {
          IO.write(file, content)
        }
        Seq(file)
      }.taskValue,
      Compile / sourceGenerators += Def.task {
        val versionsDirs: Seq[File] = (file("core/chir-lib/schema") * DirectoryFilter).get()

        val cache = streams.value.cacheDirectory / "chir-lib-cache"
        val generatedRoot = (Compile / sourceManaged).value

        versionsDirs.flatMap { versionDir =>
          // v1203 / v13002 use the legacy name; v13008+ follows the upstream rename
          val schema = versionDir / "StdxChirFormat.fbs"
          val schemaFile = if (schema.exists()) schema else versionDir / "PackageFormat.fbs"
          val version = versionDir.getName

          val cached = FileFunction.cached(cache / (version + "-object-api"), FilesInfo.hash, FilesInfo.exists) { _ =>
            val chirPackage = s"com.huawei.excelsior.jet.compiler.chir.$version"
            val generated = generatedRoot / s"com/huawei/excelsior/jet/compiler/chir/$version"

            IO.delete(generated / "PackageFormat")
            IO.delete(generated / "CHIRFormat")

            Seq(env.flatc,
              "--no-warnings", "--java", "--gen-object-api",
              "-o", generatedRoot.toString,
              "--java-package-prefix", chirPackage,
              schemaFile.toString
            ).!!

            showAllFiles(generated.toPath).toSet
          }

          cached(Set(schemaFile)).toSeq
        }
      }.taskValue,
    )

  lazy val patchGen = (project in file("core/cbc-patchgen"))
    .dependsOn(chirLib)
    .settings(commonSourceLayout)
    .settings(compilerAssemblySettings())
    .settings(
      assembly / mainClass := Some("com.huawei.excelsior.jet.compiler.patchgen.Main"),
      assembly / assemblyOutputPath := target.value / "patch-gen.jar",
      copyPatchGenWrapper := {
        val jar = assembly.value
        val script = (ThisBuild / baseDirectory).value / "scripts" / "patch-gen"
        val launcher = target.value / script.getName
        IO.copyFile(script, launcher)
        streams.value.log.info(s"Copied $script to $launcher")
        jar
      },
      nativeImageSettings("patch-gen-native", copyPatchGenWrapper),
    )

  lazy val copyPatchGenWrapper = taskKey[File]("Copies the patch-gen wrapper next to patch-gen.jar")

  lazy val objfile = (project in file("core/objfile"))
    .dependsOn(xscalaVMDependent, commonJavaLib)
    .settings(commonSourceTestLayout, commonTestSettings)
    .disablePlugins(JUnitXmlReportPlugin)

  lazy val assembler = (project in file("core/assembler"))
    .dependsOn(objfile, xscalaVMDependent, commonJavaLib)
    .settings(commonSourceTestLayout, commonTestSettings)
    .disablePlugins(JUnitXmlReportPlugin)

  lazy val cbcAsm = (project in file("core/cbc-asm"))
    .dependsOn(assembler % "test->test;compile->compile", commonJavaLib % "test->test;compile->compile", xscalaVMDependent, chirLib)
    .settings(commonSourceTestLayout, commonTestSettings, javaTestSettings)
    .settings(
      compilerAssemblySettings(),
      assembly / mainClass := Some("com.huawei.excelsior.jet.assembler.cbc.AsmParser"),
      assembly / assemblyOutputPath := target.value / "cbc-asm.jar",
      copyAsmWrapper := {
        val jar = assembly.value
        val script = (ThisBuild / baseDirectory).value / "scripts" / "cbc-asm"
        val launcher = target.value / script.getName
        IO.copyFile(script, launcher)
        streams.value.log.info(s"Copied $script to $launcher")
        jar
      },
      nativeImageSettings("cbc-asm-native", copyAsmWrapper),
    )
    .disablePlugins(JUnitXmlReportPlugin)

  lazy val copyAsmWrapper = taskKey[File]("Copies the cbc-asm wrapper script next to the assembled cbc-asm.jar")

  lazy val commonJavaLib = (project in file("core/common-java-lib"))
    .dependsOn(xscalaVMDependent)
    .settings(commonTestSettings)
    .settings(
      Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "share" / "src"),
      Compile / sourceManaged := baseDirectory.value / "generated" / "src",
      Test    / unmanagedSourceDirectories := Seq(baseDirectory.value / "share" / "test"),

      Compile / sourceGenerators += Def.task {
        val file = (Compile / sourceManaged).value / "com/huawei/excelsior/common/JETConfig.scala"
        val content =
          s"""package com.huawei.excelsior.common
             |
             |private[common] object JETConfig {
             |  val targetOS = "${env.os}"
             |  val targetCPU = "${env.arch}"
             |  val buildMode = "${env.mode}"
             |  val languagePack = "${env.languagePack}"
             |}
             |""".stripMargin

        if (!(file.exists() && IO.read(file) == content)) {
          IO.write(file, content)
        }
        Seq(file)
      }.taskValue,
    )
    .disablePlugins(JUnitXmlReportPlugin)

  lazy val commonRtCompiler = (project in file("core/common-rt-compiler"))
    .dependsOn(commonJavaLib, xscalaVMDependent)
    .settings(commonSourceTestLayout, commonTestSettings)
    .disablePlugins(JUnitXmlReportPlugin)

  lazy val compilerCommon = (project in file("core/compiler/src/common"))
    .dependsOn(
      assembler % "test->test;compile->compile", commonRtCompiler,
      commonJavaLib % "test->test;compile->compile", xscalaVMDependent, chirLib)
    .settings(commonSourceTestLayout, commonTestSettings, javaTestSettings)
    .disablePlugins(JUnitXmlReportPlugin)

  lazy val lambdaTypeGenImpl = (project in file("core/compiler/src/lambda-type-gen-impl"))
    .dependsOn(compilerCommon, commonJavaLib, commonRtCompiler, assembler, o2Lib, xscalaVMDependent)
    .settings(commonSourceLayout)

  lazy val newbaselineCodeGenerator = (project in file("core/compiler/src/newbaseline-code-generator"))
    .dependsOn(assembler, compilerCommon, commonRtCompiler, commonJavaLib, xscalaVMDependent)
    .settings(commonSourceLayout)

  lazy val o2Lib = (project in file("core/compiler/src/o2-lib"))
    .dependsOn(
      assembler, compilerCommon, commonRtCompiler, commonJavaLib, xscalaVMDependent,
      xpackii, xminizip, chirLib)
    .settings(
      Compile / unmanagedSourceDirectories := Seq(
        baseDirectory.value / "src",
      )
    )

  lazy val opt = (project in file("core/compiler/src/opt"))
    .dependsOn(compilerCommon % "test->test;compile->compile", assembler, commonRtCompiler, commonJavaLib, xscalaVMDependent, xminizip)
    .settings(commonSourceTestLayout, commonTestSettings, javaTestSettings)
    .disablePlugins(JUnitXmlReportPlugin)

  private def starter(component: String) = {
    require(component == "aot")

    Project(s"starter${component.toUpperCase}", file("core/compiler/src/starter") / component)
      .dependsOnWhen(component == "aot" && (env.languagePack.contains("java") || env.languagePack == "scala"))(lambdaTypeGenImpl)
      .dependsOnWhen(component == "aot")(
        o2Lib, opt, xpackii, xminizip
      )
      .dependsOn(
        compilerCommon, commonJavaLib, commonRtCompiler, assembler,
        wrapperCompiler, xscalaVMDependent
      )
      .settings(
        Compile / unmanagedSourceDirectories := Seq(
          baseDirectory.value / "share" / "src",
          baseDirectory.value / "language-pack" / env.languagePack / "src",
          baseDirectory.value / env.arch / "src",
        )
      )
  }

  lazy val starterAOT = starter("aot")

  lazy val wrapperCompiler = (project in file("core/compiler/src/wrapper-compiler"))
    .dependsOn(assembler, commonRtCompiler, compilerCommon, commonJavaLib, newbaselineCodeGenerator, xscalaVMDependent)
    .settings(commonSourceLayout)

  lazy val xminizip = (project in file("core/compiler/src/xminizip"))
    .dependsOn(commonJavaLib, xscalaVMDependent)
    .settings(commonSourceLayout)

  lazy val xpackii = (project in file("core/compiler/src/xpackii"))
    .dependsOn(commonJavaLib, commonRtCompiler, compilerCommon, xminizip, xscalaVMDependent)
    .settings(commonSourceLayout)

}
