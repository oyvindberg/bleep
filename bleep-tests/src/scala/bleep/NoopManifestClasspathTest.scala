package bleep

import bleep.analysis.*
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}

/** Regression test for a real gap found while testing the digest/sourcegen/remote-cache/copy-state rewrite on a production monorepo: `ZincBridge.isNoop`'s
  * ctime-based fast path had no signal at all for a project's own `dependencies:` changing. Swapping one Maven coordinate for another (same project, no source
  * file touched) resolves to a completely different classpath, but:
  *   - no source file changed (source stats still match)
  *   - no OTHER project's analysis changed (depAnalysisStats only covers `dependsOn:`, not external coordinates)
  *   - no compiler option changed (`optionsHash` covers scalac/javac flags, not the classpath)
  *
  * So the fast path kept declaring the project unchanged and returning classfiles compiled against the OLD classpath — Zinc itself would have caught this via
  * its own `MiniSetup.classpathHash`, but the whole point of the fast path is skipping Zinc entirely. Found via `remote-cache push`'s separate, independent
  * `.zinc/compiled-from` content-digest check (D4) refusing to publish a project whose recorded digest didn't match its current one — that digest DOES include
  * the full project config, including `dependencies:`, so it caught what this fast path couldn't.
  *
  * Exercises `ZincBridge.isNoop` directly against a manifest `NoopManifestStore.regenerateFromLocal` actually wrote — no real Zinc/BSP compile needed, since
  * the bug and the fix both live entirely in this fast-path decision, never in Zinc's own (already-correct) invalidation.
  */
class NoopManifestClasspathTest extends AnyFunSuite with Matchers {

  private val scalaJava: ProjectLanguage.ScalaJava =
    ProjectLanguage.ScalaJava(
      scalaVersion = "3.4.0",
      scalaOptions = Nil,
      javaOptions = Nil,
      ecjVersion = None,
      compileOrder = model.CompileOrder.Mixed,
      compilerProject = None
    )

  private def writeFile(path: Path, content: String): Path = {
    Files.writeString(path, content)
    path
  }

  private def deleteRecursively(path: Path): Unit =
    if (Files.exists(path)) {
      if (Files.isDirectory(path))
        scala.util.Using(Files.list(path))(it => it.forEach(deleteRecursively(_))).get
      Files.delete(path)
    }

  test("a classpath entry swapped for a different jar, with no source change, declines the noop fast path") {
    if (!NoopManifestStore.ctimeAvailable) cancel("noop-manifest mechanism is disabled on this platform (ctimeAvailable = false)")

    val root = Files.createTempDirectory("noop-classpath-swap-test-")
    try {
      val srcDir = root.resolve("src")
      Files.createDirectories(srcDir)
      val srcFile = writeFile(srcDir.resolve("Foo.scala"), "class Foo")

      val outputDir = root.resolve("classes")
      Files.createDirectories(outputDir)
      val analysisDir = root.resolve(".zinc")
      Files.createDirectories(analysisDir)
      val analysisFile = writeFile(analysisDir.resolve("analysis.zip"), "fake analysis — isNoop never parses this, only checks it exists")

      // Standing in for junit.jar and assertj-core.jar: different paths, same shape as a real dependency swap.
      val jarA = writeFile(root.resolve("junit-4.13.2.jar"), "junit bytes")
      val jarB = writeFile(root.resolve("assertj-core-3.26.3.jar"), "assertj bytes")

      def config(classpath: Seq[Path]): ProjectConfig = ProjectConfig(
        name = "foo",
        sources = Set(srcDir),
        classpath = classpath,
        outputDir = outputDir,
        language = scalaJava,
        analysisDir = Some(analysisDir),
        buildDir = root,
        determinants = OutputDeterminants.none
      )

      val result = ProjectCompileSuccess(outputDir, Set.empty, Some(analysisFile))

      val written = NoopManifestStore.regenerateFromLocal(
        analysisFile,
        Set(srcDir),
        Array(srcFile),
        Map.empty,
        Seq(jarA),
        scalaJava,
        None,
        OutputDeterminants.none,
        result,
        root
      )
      written shouldBe a[Some[?]]

      withClue("sanity: nothing changed since the manifest was written, so the fast path must recognize this as a noop: ") {
        ZincBridge.isNoop(config(Seq(jarA)), scalaJava, Map.empty, None) shouldBe a[Some[?]]
      }

      withClue(
        "LOAD-BEARING: the classpath entry was swapped for a different jar — no source file changed, no dependent project's analysis changed, no " +
          "compiler option changed — and the fast path must still decline rather than serve classfiles compiled against the jar this project no longer " +
          "declares: "
      ) {
        ZincBridge.isNoop(config(Seq(jarB)), scalaJava, Map.empty, None) shouldBe None
      }
    } finally deleteRecursively(root)
  }

  test("a classpath entry's content changing in place at the same path, with no source change, declines the noop fast path") {
    if (!NoopManifestStore.ctimeAvailable) cancel("noop-manifest mechanism is disabled on this platform (ctimeAvailable = false)")

    val root = Files.createTempDirectory("noop-classpath-republish-test-")
    try {
      val srcDir = root.resolve("src")
      Files.createDirectories(srcDir)
      val srcFile = writeFile(srcDir.resolve("Foo.scala"), "class Foo")

      val outputDir = root.resolve("classes")
      Files.createDirectories(outputDir)
      val analysisDir = root.resolve(".zinc")
      Files.createDirectories(analysisDir)
      val analysisFile = writeFile(analysisDir.resolve("analysis.zip"), "fake analysis")

      // Standing in for a locally-published SNAPSHOT jar: same path, rewritten content on every `publish local-ivy`.
      val snapshotJar = writeFile(root.resolve("my-lib-1.0.0-SNAPSHOT.jar"), "v1 bytes")

      val config = ProjectConfig(
        name = "foo",
        sources = Set(srcDir),
        classpath = Seq(snapshotJar),
        outputDir = outputDir,
        language = scalaJava,
        analysisDir = Some(analysisDir),
        buildDir = root,
        determinants = OutputDeterminants.none
      )
      val result = ProjectCompileSuccess(outputDir, Set.empty, Some(analysisFile))

      NoopManifestStore.regenerateFromLocal(
        analysisFile,
        Set(srcDir),
        Array(srcFile),
        Map.empty,
        Seq(snapshotJar),
        scalaJava,
        None,
        OutputDeterminants.none,
        result,
        root
      ) shouldBe a[Some[?]]

      withClue("sanity: nothing changed yet, so the fast path must recognize this as a noop: ") {
        ZincBridge.isNoop(config, scalaJava, Map.empty, None) shouldBe a[Some[?]]
      }

      // Rewrite the SAME path with different content and a later mtime — exactly what `bleep publish local-ivy` does to a SNAPSHOT jar on every run.
      Thread.sleep(10) // ensure a strictly later mtime on filesystems with coarse timestamp resolution
      writeFile(snapshotJar, "v2 bytes, different size")

      withClue("LOAD-BEARING: the jar at this exact path was rewritten in place — the fast path must notice via (ctime, mtime, size), not trust the path: ") {
        ZincBridge.isNoop(config, scalaJava, Map.empty, None) shouldBe None
      }
    } finally deleteRecursively(root)
  }
}
