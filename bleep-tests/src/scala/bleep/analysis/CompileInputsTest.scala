package bleep.analysis

import bleep.{PathsByUsage, ResolvedProject}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.nio.file.Paths

/** Regression test for finding 2 (the compiled-state-distribution plan): the BSP dispatch-level noop pre-check used to classify a project via
  * `config.language match { case sl: ProjectLanguage.ScalaJava => ...; case _ => None }`, which dropped every Java-only (and therefore every ECJ, since ECJ is
  * just a `java.ecjVersion` setting on either language) project on the floor — `None` meant "not Zinc-backed, skip the fast path", when a Java-only project is
  * in fact compiled through Zinc too (via `JavacProjectCompiler`'s own synthetic-`ScalaJava` conversion). `CompileInputs.language` (and the pure core it
  * delegates to, [[CompileInputs.languageFor]]) is the fix: it applies that same conversion, so a Java-only or ECJ project classifies as `Some` here exactly as
  * a genuinely mixed Scala/Java project does, and can take the ordinary fast noop path the dispatch layer now checks.
  *
  * Tested directly against a hand-built [[ResolvedProject]] rather than through a full BSP compile, so the one thing finding 2 was actually about —
  * classification, not the compile result — is pinned without depending on `ZincBridge`'s own internal (and redundant) noop check masking the difference.
  */
class CompileInputsTest extends AnyFunSuite with Matchers {

  private def javaOnly(options: List[String]): ResolvedProject.Language.Java =
    ResolvedProject.Language.Java(options = options)

  private def mixedScalaJava: ResolvedProject.Language.Scala =
    ResolvedProject.Language.Scala(
      organization = "org.scala-lang",
      name = "scala3-compiler_3",
      version = "3.3.3",
      options = List("-deprecation"),
      compilerJars = Nil,
      analysisFile = None,
      setup = None,
      javaOptions = List("--release", "17"),
      compilerProject = None
    )

  private def kotlin: ResolvedProject.Language.Kotlin =
    ResolvedProject.Language.Kotlin(version = "2.0.0", options = Nil, compilerJars = Nil, javaOptions = Nil)

  private def resolvedWith(language: ResolvedProject.Language): ResolvedProject =
    ResolvedProject(
      name = "p",
      directory = Paths.get("/does/not/matter"),
      workspaceDir = Paths.get("/does/not/matter"),
      sources = Nil,
      classpath = PathsByUsage.empty,
      classesDir = Paths.get("/does/not/matter/classes"),
      resources = PathsByUsage.empty,
      language = language,
      platform = None,
      isTestProject = false,
      dependencies = Nil,
      testFrameworks = Nil,
      resolution = None,
      boms = Nil
    )

  test("a Java-only project classifies as a synthetic ScalaJava, not None — the fix for finding 2") {
    val result = CompileInputs.languageFor(resolvedWith(javaOnly(List("--release", "17"))), ecjVersion = None, apFlags = Nil)

    val sl = result.getOrElse(fail("a Java-only project must classify as Some(ScalaJava), so it can take the Zinc-backed fast noop path"))
    sl.scalaOptions shouldBe Nil
    sl.javaOptions shouldBe List("--release", "17")
    sl.ecjVersion shouldBe None
  }

  test("an ECJ-compiled Java-only project carries its real ecjVersion through, not None") {
    val result = CompileInputs.languageFor(resolvedWith(javaOnly(Nil)), ecjVersion = Some("3.40.0"), apFlags = Nil)

    val sl = result.getOrElse(fail("an ECJ project must still classify as Some(ScalaJava)"))
    sl.ecjVersion shouldBe Some("3.40.0")
  }

  test("a genuinely mixed Scala/Java project classifies the same way it always did, ecjVersion included") {
    val result = CompileInputs.languageFor(resolvedWith(mixedScalaJava), ecjVersion = Some("3.40.0"), apFlags = Nil)

    val sl = result.getOrElse(fail("a mixed Scala/Java project must still classify as Some(ScalaJava)"))
    sl.scalaVersion shouldBe "3.3.3"
    sl.scalaOptions shouldBe List("-deprecation")
    sl.ecjVersion shouldBe Some("3.40.0")
  }

  test("a Kotlin project is still None — it has its own compiler and its own incremental state, not Zinc's") {
    CompileInputs.languageFor(resolvedWith(kotlin), ecjVersion = None, apFlags = Nil) shouldBe None
  }

  test("apFlags reach javaOptions on both the Java-only and the mixed branch") {
    val javaOnlyResult = CompileInputs.languageFor(resolvedWith(javaOnly(Nil)), ecjVersion = None, apFlags = List("-Amapstruct.suppress=true"))
    javaOnlyResult.getOrElse(fail("expected Some")).javaOptions shouldBe List("-Amapstruct.suppress=true")

    val mixedResult = CompileInputs.languageFor(resolvedWith(mixedScalaJava), ecjVersion = None, apFlags = List("-Amapstruct.suppress=true"))
    mixedResult.getOrElse(fail("expected Some")).javaOptions shouldBe List("--release", "17", "-Amapstruct.suppress=true")
  }
}
