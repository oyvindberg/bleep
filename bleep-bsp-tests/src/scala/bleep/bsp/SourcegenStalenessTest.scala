package bleep.bsp

import bleep.*
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.nio.file.attribute.FileTime
import java.nio.file.{Files, Path}
import java.time.Instant
import scala.collection.immutable.SortedSet
import scala.jdk.StreamConverters.*

/** Pins D2: sourcegen staleness is decided by content digest ([[SourcegenState]]/[[Digests.generator]]) and NEVER by mtime.
  *
  * It used to be mtime comparison (`SourceGenRunner.projectsNeedingRegeneration`/`mostRecentFile`, now gone). `git worktree add` resets every file's mtime to
  * checkout time, and `CloneDir`'s copy strategies preserve the *source's* old mtimes — so a worktree's freshly-cloned generated output could look older, or
  * newer, than the real sources that produced it, with no relationship to whether the content actually changed (#724-B). These tests set mtimes to deliberately
  * misleading values and assert the decision only ever tracks content.
  */
class SourcegenStalenessTest extends AnyFunSuite with Matchers {

  private def cpn(name: String): model.CrossProjectName =
    model.CrossProjectName(model.ProjectName(name), None)

  private val testJvm: model.Jvm = model.Jvm("temurin:17", None)

  private def replacementsFor(buildPaths: BuildPaths): model.Replacements = model.Replacements.paths(buildPaths.buildDir, UserPaths.fromAppDirs)

  private def digestsOf(build: model.Build, buildPaths: BuildPaths): Digests = Digests.of(build, buildPaths, replacementsFor(buildPaths))

  private def makeBuild(projects: (String, model.Project)*): model.Build.Exploded =
    model.Build.Exploded(
      $version = model.BleepVersion("test"),
      explodedProjects = projects.map { case (name, p) => cpn(name) -> p }.toMap,
      resolvers = model.JsonList.empty,
      jvm = Some(testJvm),
      scripts = Map.empty,
      remoteCache = None
    )

  private def scriptDef(scriptProject: String, globs: String*): model.ScriptDef.Main =
    model.ScriptDef.Main(cpn(scriptProject), "gen.Main", model.JsonSet(SortedSet.from(globs.map(RelPath.force))), model.JsonSet.empty, None)

  private def deleteRecursively(path: Path): Unit =
    if (Files.exists(path)) {
      if (Files.isDirectory(path))
        scala.util.Using(Files.list(path))(_.toScala(List)).get.foreach(deleteRecursively)
      else path.toFile.setWritable(true).discard()
      Files.delete(path)
    }

  private def withWorkspace(f: (Path, BuildPaths) => Unit): Unit = {
    val workspace = Files.createTempDirectory("bleep-sourcegen-staleness-")
    try f(workspace, BuildPaths(workspace, BuildLoader.inDirectory(workspace), model.BuildVariant.Normal))
    finally deleteRecursively(workspace)
  }

  private def writeAt(file: Path, content: String, at: Instant): Unit = {
    Files.createDirectories(file.getParent)
    Files.writeString(file, content)
    Files.setLastModifiedTime(file, FileTime.from(at)): Unit
  }

  private val old = Instant.parse("2020-01-01T00:00:00Z")
  private val recent = Instant.parse("2030-01-01T00:00:00Z")

  /** Simulates what a real [[BleepCodegenScript]] run would have left behind: real file content under the consumer's generated-output directory for `script`,
    * so [[SourcegenState.outputPresent]] sees it exactly the way it would after a genuine run — not a directory this test fabricated by other means.
    */
  private def writeGeneratedOutput(buildPaths: BuildPaths, consumer: model.CrossProjectName, script: model.ScriptDef.Main, at: Instant): Path = {
    val dir = buildPaths.generatedSourcesDir(consumer, script.folderName)
    writeAt(dir.resolve("Generated.scala"), "object Generated", at)
    dir
  }

  test("the literal #724-B repro: output older than every input, or newer than every input, never changes a Fresh verdict") {
    withWorkspace { (workspace, buildPaths) =>
      val s = scriptDef("scripts")
      val scripts = model.Project.empty.copy(sources = model.JsonSet(SortedSet(RelPath.force("src/scala"))))
      val myapp = model.Project.empty.copy(sourcegen = model.JsonSet(SortedSet(s: model.ScriptDef)))
      val build = makeBuild("scripts" -> scripts, "myapp" -> myapp)
      val projectPaths = buildPaths.project(cpn("myapp"), myapp, Set.empty, replacementsFor(buildPaths))
      val ref = SourcegenRef(cpn("myapp"), s)

      writeAt(workspace.resolve("scripts/src/scala/Main.scala"), "object Main", old)
      val outDir = writeGeneratedOutput(buildPaths, cpn("myapp"), s, at = old.plusSeconds(60))

      val digest = digestsOf(build, buildPaths).generator(ref).getOrElse(fail("expected a digest"))
      SourcegenState.record(buildPaths, ref, digest, hadOutput = true)

      // Output "looks" far older than the input — the exact shape of a `CloneDir`-copied generated dir sitting next to a freshly checked-out worktree.
      Files.setLastModifiedTime(outDir.resolve("Generated.scala"), FileTime.from(Instant.parse("1990-01-01T00:00:00Z")))
      SourcegenState.read(buildPaths, projectPaths, digestsOf(build, buildPaths), ref) shouldBe Right(SourcegenState.Fresh(digest))

      // Output "looks" far newer than the input, and the input itself gets touched (mtime only, not content) too — the exact shape of `git worktree add`
      // resetting every mtime to checkout time.
      Files.setLastModifiedTime(outDir.resolve("Generated.scala"), FileTime.from(recent.plusSeconds(1)))
      Files.setLastModifiedTime(workspace.resolve("scripts/src/scala/Main.scala"), FileTime.from(recent))
      SourcegenState.read(buildPaths, projectPaths, digestsOf(build, buildPaths), ref) shouldBe Right(SourcegenState.Fresh(digest))
    }
  }

  test("content that actually changed is caught even when its mtime is set to look older than the recorded output") {
    withWorkspace { (workspace, buildPaths) =>
      val s = scriptDef("scripts")
      val scripts = model.Project.empty.copy(sources = model.JsonSet(SortedSet(RelPath.force("src/scala"))))
      val myapp = model.Project.empty.copy(sourcegen = model.JsonSet(SortedSet(s: model.ScriptDef)))
      val build = makeBuild("scripts" -> scripts, "myapp" -> myapp)
      val projectPaths = buildPaths.project(cpn("myapp"), myapp, Set.empty, replacementsFor(buildPaths))
      val ref = SourcegenRef(cpn("myapp"), s)

      writeAt(workspace.resolve("scripts/src/scala/Main.scala"), "object Main", old)
      writeGeneratedOutput(buildPaths, cpn("myapp"), s, at = recent)

      val before = digestsOf(build, buildPaths).generator(ref).getOrElse(fail("expected a digest"))
      SourcegenState.record(buildPaths, ref, before, hadOutput = true)

      // Real content change, but mtime set OLDER than the recorded output's — under the old mtime-comparison scheme this would have been judged fresh.
      writeAt(workspace.resolve("scripts/src/scala/Main.scala"), "object Main { val x = 1 }", old.minusSeconds(1000))

      val after = digestsOf(build, buildPaths).generator(ref).getOrElse(fail("expected a digest"))
      after should not be before
      SourcegenState.read(buildPaths, projectPaths, digestsOf(build, buildPaths), ref) shouldBe Right(SourcegenState.InputsChanged(before, after))
    }
  }

  test("bumping a dependency's version on the script project reruns the generator even though no file's mtime (or content) changed") {
    withWorkspace { (_, buildPaths) =>
      val s = scriptDef("scripts")
      val myapp = model.Project.empty.copy(sourcegen = model.JsonSet(SortedSet(s: model.ScriptDef)))

      val scriptsV1 = model.Project.empty.copy(dependencies = model.JsonSet(SortedSet(model.Dep.Java("com.example", "codegen-lib", "1.0.0"): model.Dep)))
      val scriptsV2 = model.Project.empty.copy(dependencies = model.JsonSet(SortedSet(model.Dep.Java("com.example", "codegen-lib", "1.0.1"): model.Dep)))

      val buildV1 = makeBuild("scripts" -> scriptsV1, "myapp" -> myapp)
      val buildV2 = makeBuild("scripts" -> scriptsV2, "myapp" -> myapp)
      val projectPaths = buildPaths.project(cpn("myapp"), myapp, Set.empty, replacementsFor(buildPaths))
      val ref = SourcegenRef(cpn("myapp"), s)

      writeGeneratedOutput(buildPaths, cpn("myapp"), s, at = recent)
      val before = digestsOf(buildV1, buildPaths).generator(ref).getOrElse(fail("expected a digest"))
      SourcegenState.record(buildPaths, ref, before, hadOutput = true)

      // No file anywhere under the workspace changed — only `bleep.yaml`'s own `dependencies:` field, which this test represents directly as a different
      // exploded `Project`, the same way a real `bleep.yaml` edit would re-explode to one.
      val after = digestsOf(buildV2, buildPaths).generator(ref).getOrElse(fail("expected a digest"))
      after should not be before
      SourcegenState.read(buildPaths, projectPaths, digestsOf(buildV2, buildPaths), ref) shouldBe Right(SourcegenState.InputsChanged(before, after))
    }
  }

  test("no record at all reads as NoRecord, not as some other kind of stale") {
    withWorkspace { (_, buildPaths) =>
      val s = scriptDef("scripts")
      val myapp = model.Project.empty.copy(sourcegen = model.JsonSet(SortedSet(s: model.ScriptDef)))
      val build = makeBuild("scripts" -> model.Project.empty, "myapp" -> myapp)
      val projectPaths = buildPaths.project(cpn("myapp"), myapp, Set.empty, replacementsFor(buildPaths))

      SourcegenState.read(buildPaths, projectPaths, digestsOf(build, buildPaths), SourcegenRef(cpn("myapp"), s)) shouldBe Right(SourcegenState.NoRecord)
    }
  }

  test("a record matching the current digest, whose output REGRESSED from present to empty, reads as OutputMissing") {
    withWorkspace { (_, buildPaths) =>
      val s = scriptDef("scripts")
      val myapp = model.Project.empty.copy(sourcegen = model.JsonSet(SortedSet(s: model.ScriptDef)))
      val build = makeBuild("scripts" -> model.Project.empty, "myapp" -> myapp)
      val projectPaths = buildPaths.project(cpn("myapp"), myapp, Set.empty, replacementsFor(buildPaths))
      val ref = SourcegenRef(cpn("myapp"), s)

      // Record a digest with hadOutput=true (as if a previous run had really produced output), but no file actually exists under the declared output
      // directory right now — the version-skew shape D6 exists to catch: the forked script's bleep-core and the daemon's disagree about where output
      // belongs, so real files that DID land somewhere on an earlier run now land nowhere the daemon will look.
      val digest = digestsOf(build, buildPaths).generator(ref).getOrElse(fail("expected a digest"))
      SourcegenState.record(buildPaths, ref, digest, hadOutput = true)

      SourcegenState.read(buildPaths, projectPaths, digestsOf(build, buildPaths), ref) shouldBe Right(SourcegenState.OutputMissing)
    }
  }

  test("a script that NEVER produces output under its declared directories (writes elsewhere by design) is Fresh, not OutputMissing") {
    withWorkspace { (_, buildPaths) =>
      // The real shape of `bleep.plugin.quarkus.QuarkusTestModelGen`: every successful run writes its real output somewhere else entirely under the
      // project's own build directory, never touching `Target.sources`/`Target.resources`. A blanket "output must be non-empty" rule would report every
      // single compile of such a project as OutputMissing, forever — a permanent false positive, not a version-skew finding.
      val s = scriptDef("scripts")
      val myapp = model.Project.empty.copy(sourcegen = model.JsonSet(SortedSet(s: model.ScriptDef)))
      val build = makeBuild("scripts" -> model.Project.empty, "myapp" -> myapp)
      val projectPaths = buildPaths.project(cpn("myapp"), myapp, Set.empty, replacementsFor(buildPaths))
      val ref = SourcegenRef(cpn("myapp"), s)

      val digest = digestsOf(build, buildPaths).generator(ref).getOrElse(fail("expected a digest"))
      SourcegenState.record(buildPaths, ref, digest, hadOutput = false)

      SourcegenState.read(buildPaths, projectPaths, digestsOf(build, buildPaths), ref) shouldBe Right(SourcegenState.Fresh(digest))
    }
  }

  test("two consumers of one script are judged separately, because sourceGlobs resolves against each consumer's own folder") {
    withWorkspace { (workspace, buildPaths) =>
      val s = scriptDef("scripts", "../schema")
      // Two different parent folders, NOT two sibling directories of the workspace root: `../schema` resolves relative to each consumer's OWN folder
      // (`ProjectInputs.declaredSourcegenInputs`), so two consumers directly under the workspace root would both resolve `../schema` to the SAME shared
      // `<workspace>/schema` — this nesting is what actually gives them two different directories to disagree about.
      val staleApp = model.Project.empty.copy(folder = Some(RelPath.force("group-a/stale-app")), sourcegen = model.JsonSet(SortedSet(s: model.ScriptDef)))
      val freshApp = model.Project.empty.copy(folder = Some(RelPath.force("group-b/fresh-app")), sourcegen = model.JsonSet(SortedSet(s: model.ScriptDef)))
      val build = makeBuild("scripts" -> model.Project.empty, "stale-app" -> staleApp, "fresh-app" -> freshApp)

      writeAt(workspace.resolve("group-a/schema/users.sql"), "original", old)
      writeAt(workspace.resolve("group-b/schema/users.sql"), "original", old)

      val staleRef = SourcegenRef(cpn("stale-app"), s)
      val freshRef = SourcegenRef(cpn("fresh-app"), s)
      writeGeneratedOutput(buildPaths, cpn("stale-app"), s, at = recent)
      writeGeneratedOutput(buildPaths, cpn("fresh-app"), s, at = recent)

      val d0 = digestsOf(build, buildPaths)
      SourcegenState.record(buildPaths, staleRef, d0.generator(staleRef).getOrElse(fail("expected a digest")), hadOutput = true)
      SourcegenState.record(buildPaths, freshRef, d0.generator(freshRef).getOrElse(fail("expected a digest")), hadOutput = true)

      // Only stale-app's schema (group-a) changes.
      writeAt(workspace.resolve("group-a/schema/users.sql"), "changed", old)

      val staleAppPaths = buildPaths.project(cpn("stale-app"), staleApp, Set.empty, replacementsFor(buildPaths))
      val freshAppPaths = buildPaths.project(cpn("fresh-app"), freshApp, Set.empty, replacementsFor(buildPaths))

      SourceGenRunner.staleConsumers(
        buildPaths,
        digestsOf(build, buildPaths),
        s,
        Set(cpn("stale-app"), cpn("fresh-app")),
        {
          case n if n == cpn("stale-app") => staleAppPaths
          case _                          => freshAppPaths
        }
      ) shouldBe Right(Set(cpn("stale-app")))
    }
  }
}
