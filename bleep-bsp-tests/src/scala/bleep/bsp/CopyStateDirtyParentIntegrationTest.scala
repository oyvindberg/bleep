package bleep.bsp

import bleep.ProjectLock
import bleep.analysis.{deleteRecursively, BspTestBuild, BspTestHarness, CompilerResolver, ScalaConfig}
import bleep.bsp.protocol.{BleepServerAdmin, CopyStateResponse}
import bleep.model
import cats.effect.unsafe.implicits.global
import org.scalatest.concurrent.TimeLimits
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.{Seconds, Span}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeoutException
import scala.concurrent.duration._
import scala.concurrent.{Await, ExecutionContext, Future}

/** `bleep/copyState` with a DIRTY parent, end-to-end through real compiles.
  *
  * The scenario copy-state exists for is seeding a fresh worktree from its parent — but the parent workspace is a working tree, and its compiled state can be
  * ahead of what git (and therefore the fresh worktree) has: an uncommitted edit that was compiled. Copy-state clones that state as-is, dirty output included.
  * The whole design rests on zinc then reconciling the target's ACTUAL sources against the inherited analysis on the target's first compile: recompile what
  * differs, noop what doesn't, and never trust inherited classfiles it cannot vouch for.
  *
  * Concretely: workspace A compiles `core` and `app`, then `app` gets an uncommitted marker method ([[Marker]]) and is recompiled — A's classfiles and analysis
  * now contain the marker. Workspace B is created with the ORIGINAL (pre-edit) sources, copy-state clones A's state into B (the marker is now sitting in B's
  * classfiles), and B compiles. Assertions:
  *
  *   1. `app` — whose source differs from the inherited analysis — actually recompiles, while `core` — whose source matches — noops (classfile untouched).
  *   1. after B's compile the marker is GONE from B's classfiles. This is the load-bearing assertion: the inherited `App.class` byte-for-byte contains a method
  *      B's sources never declared, and code compiled against stale inherited output would link against phantom API. Zinc must reconcile to B's sources, never
  *      trust inherited output.
  *   1. B's compile succeeds.
  *
  * Driven the way production is driven: real `build/initialize` + `buildTarget/compile` through [[BspTestHarness]], and `bleep/copyState` as a raw JSON-RPC
  * admin request (it needs no BSP handshake — see CopyStateEndpointTest for the endpoint's own contract tests).
  */
class CopyStateDirtyParentIntegrationTest extends AnyFunSuite with Matchers with TimeLimits {

  private val Marker = "copyStateDirtyMarker12345"
  private val ApiMarker = "coreApiMarker67890"
  private val ScalaV = "3.3.3"

  private lazy val scalaLib: List[Path] = CompilerResolver.resolveScalaLibrary(ScalaV).toList

  private val coreSource =
    """package corelib
      |
      |class Core {
      |  def coreValue: Int = 1
      |}
      |""".stripMargin

  private val appSourceOriginal =
    """package applib
      |
      |class App(val c: corelib.Core) {
      |  def appValue: Int = c.coreValue
      |}
      |""".stripMargin

  /** Dirty variant of `core` with an API change `app` is sensitive to: an added overload of `coreValue`, the very name `app` calls. Zinc's name-hashing
    * invalidation only invalidates dependents that USE an affected name, so a marker method alone would recompile `core` without touching `app` — the overload
    * is what makes the edit propagate.
    */
  private val coreSourceDirty =
    s"""package corelib
       |
       |class Core {
       |  def coreValue: Int = 1
       |  def coreValue(bump: Int): Int = $ApiMarker + bump
       |  def $ApiMarker: Int = 2
       |}
       |""".stripMargin

  private val appSourceDirty =
    s"""package applib
       |
       |class App(val c: corelib.Core) {
       |  def appValue: Int = c.coreValue
       |  def $Marker(): Int = 42
       |}
       |""".stripMargin

  /** A workspace with the original (pre-edit) sources on disk. The stub bleep.yaml marks the directory as a workspace root for copy-state's `BuildLoader.find`;
    * the harness itself is payload-driven and never reads it.
    */
  private def createWorkspace(prefix: String): Path = {
    val ws = Files.createTempDirectory(prefix).toRealPath()
    Files.writeString(ws.resolve("bleep.yaml"), "$schema: fake\n")
    Files.createDirectories(ws.resolve("core/src"))
    Files.createDirectories(ws.resolve("app/src"))
    Files.writeString(ws.resolve("core/src/Core.scala"), coreSource)
    Files.writeString(ws.resolve("app/src/App.scala"), appSourceOriginal)
    ws
  }

  private def configs(ws: Path): List[BspTestHarness.ProjectConfig] = List(
    BspTestHarness.ProjectConfig(
      name = "core",
      sources = Set(ws.resolve("core/src")),
      classpath = scalaLib,
      languageConfig = ScalaConfig(ScalaV, Nil),
      dependsOn = Set.empty,
      isTest = false
    ),
    BspTestHarness.ProjectConfig(
      name = "app",
      sources = Set(ws.resolve("app/src")),
      classpath = BspTestBuild.classesDirFor(ws, "core", isTest = false) :: scalaLib,
      languageConfig = ScalaConfig(ScalaV, Nil),
      dependsOn = Set("core"),
      isTest = false
    )
  )

  /** Same shape as [[configs]], but with `-sourceroot <ws>` on every project — the real `-sourceroot` injection `ResolveProjects.sourceRoot` does for every
    * Scala 3 project, unconditionally, pointing at that build's own workspace root. Kept as a separate helper rather than changing [[configs]] itself, so the
    * two tests above (which exercise a genuinely DIRTY parent) stay exactly as they were.
    */
  private def configsWithSourceRoot(ws: Path): List[BspTestHarness.ProjectConfig] = List(
    BspTestHarness.ProjectConfig(
      name = "core",
      sources = Set(ws.resolve("core/src")),
      classpath = scalaLib,
      languageConfig = ScalaConfig(ScalaV, List("-sourceroot", ws.toString)),
      dependsOn = Set.empty,
      isTest = false
    ),
    BspTestHarness.ProjectConfig(
      name = "app",
      sources = Set(ws.resolve("app/src")),
      classpath = BspTestBuild.classesDirFor(ws, "core", isTest = false) :: scalaLib,
      languageConfig = ScalaConfig(ScalaV, List("-sourceroot", ws.toString)),
      dependsOn = Set("core"),
      isTest = false
    )
  )

  /** Same shape as [[configs]], but `core` is also given a second source root, `core/src-legacy` — standing in for a source root that one workspace's build
    * still configures and another has dropped, while the directory itself (and its content) physically remains on disk in both.
    */
  private def configsWithExtraSourceRoot(ws: Path): List[BspTestHarness.ProjectConfig] = List(
    BspTestHarness.ProjectConfig(
      name = "core",
      sources = Set(ws.resolve("core/src"), ws.resolve("core/src-legacy")),
      classpath = scalaLib,
      languageConfig = ScalaConfig(ScalaV, Nil),
      dependsOn = Set.empty,
      isTest = false
    ),
    BspTestHarness.ProjectConfig(
      name = "app",
      sources = Set(ws.resolve("app/src")),
      classpath = BspTestBuild.classesDirFor(ws, "core", isTest = false) :: scalaLib,
      languageConfig = ScalaConfig(ScalaV, Nil),
      dependsOn = Set("core"),
      isTest = false
    )
  )

  private val legacySource =
    """package corelib
      |
      |class Legacy {
      |  def legacyValue: Int = 1
      |}
      |""".stripMargin

  /** Same shape as [[configs]], but `core`'s sources also include a directory under `.bleep/projects/core/generated-sources/` — exactly where a real sourcegen
    * step writes, and populated here the same way: a file dropped there before the project ever compiles, standing in for whatever a generator would have
    * produced. The generated file lives outside the git-tracked `core/src` this test otherwise never touches.
    */
  private def configsWithGeneratedSource(ws: Path): List[BspTestHarness.ProjectConfig] = {
    val crossName = model.CrossProjectName.fromString("core").get
    val genDir = bleep.BuildPaths(ws, bleep.BuildLoader.find(ws), model.BuildVariant.Normal).generatedSourcesDir(crossName, "fake-sourcegen")
    List(
      BspTestHarness.ProjectConfig(
        name = "core",
        sources = Set(ws.resolve("core/src"), genDir),
        classpath = scalaLib,
        languageConfig = ScalaConfig(ScalaV, Nil),
        dependsOn = Set.empty,
        isTest = false
      ),
      BspTestHarness.ProjectConfig(
        name = "app",
        sources = Set(ws.resolve("app/src")),
        classpath = BspTestBuild.classesDirFor(ws, "core", isTest = false) :: scalaLib,
        languageConfig = ScalaConfig(ScalaV, Nil),
        dependsOn = Set("core"),
        isTest = false
      )
    )
  }

  private def appClass(ws: Path): Path = BspTestBuild.classesDirFor(ws, "app", isTest = false).resolve("applib/App.class")
  private def coreClass(ws: Path): Path = BspTestBuild.classesDirFor(ws, "core", isTest = false).resolve("corelib/Core.class")
  private def legacyClass(ws: Path): Path = BspTestBuild.classesDirFor(ws, "core", isTest = false).resolve("corelib/Legacy.class")

  /** Method names live in the classfile constant pool as UTF-8, so an ASCII marker is byte-searchable. ISO-8859-1 maps bytes 1:1 to chars. */
  private def classBytesContain(classFile: Path, needle: String): Boolean =
    new String(Files.readAllBytes(classFile), StandardCharsets.ISO_8859_1).contains(needle)

  private def compileAll(client: BspTestHarness.BspClient): Int = {
    val targets = client.buildTargets().targets.map(_.id)
    targets should have size 2
    client.compile(targets).statusCode.value
  }

  private def copyState(client: BspTestHarness.BspClient, from: Path, to: Path): CopyStateResponse = {
    def q(p: Path) = io.circe.Json.fromString(p.toString).noSpaces
    val resultBytes = client.rawRequest(BleepServerAdmin.CopyStateMethod, s"""{"from":${q(from)},"to":${q(to)},"variant":"normal"}""")
    io.circe.parser
      .decode[CopyStateResponse](new String(resultBytes, StandardCharsets.UTF_8))
      .fold(err => fail(s"could not decode CopyStateResponse: $err"), identity)
  }

  test("dirty parent: seeded state recompiles where sources differ, noops where they match, and zinc purges the inherited marker") {
    failAfter(Span(300, Seconds)) {
      val wsA = createWorkspace("copy-state-dirty-a-")
      val wsB = createWorkspace("copy-state-dirty-b-")
      try {
        // Phase A: compile clean, then compile an uncommitted edit — A's state is now "dirty": ahead of what B's sources will say.
        BspTestHarness.withProjects(wsA, configs(wsA)) { client =>
          client.initialize()
          compileAll(client) shouldBe 1

          Files.writeString(wsA.resolve("app/src/App.scala"), appSourceDirty)
          compileAll(client) shouldBe 1
        }
        withClue("precondition: A's recompile must have baked the marker method into App.class: ") {
          classBytesContain(appClass(wsA), Marker) shouldBe true
        }

        // Phase B: a fresh workspace with the ORIGINAL sources inherits A's dirty state, then compiles.
        BspTestHarness.withProjects(wsB, configs(wsB)) { client =>
          copyState(client, wsA, wsB).projects shouldBe List("app", "core")

          withClue("copy-state must clone A's classfiles verbatim, dirty marker included: ") {
            classBytesContain(appClass(wsB), Marker) shouldBe true
          }
          val toPaths = bleep.BuildPaths(wsB, bleep.BuildLoader.find(wsB), model.BuildVariant.Normal)
          withClue(
            "A's own noop-manifest.bin must never be inherited verbatim — it would validate against A's paths and fake a noop. D8 deleted copy-state's " +
              "post-clone manifest regeneration entirely, so NEITHER project gets a fresh one written at this point either — the only thing left that " +
              "writes a manifest is a real compile's own post-success save, which hasn't run yet: "
          ) {
            Files.exists(toPaths.zincDir(model.CrossProjectName.fromString("app").get).resolve("noop-manifest.bin")) shouldBe false
            Files.exists(toPaths.zincDir(model.CrossProjectName.fromString("core").get).resolve("noop-manifest.bin")) shouldBe false
          }

          // Captured AFTER the copy: any rewrite by B's compile moves the mtime past this.
          val coreMtimeAfterCopy = Files.getLastModifiedTime(coreClass(wsB))
          val coreBytesAfterCopy = Files.readAllBytes(coreClass(wsB))

          client.initialize()
          withClue("(3) B's compile over inherited state must succeed: ") {
            compileAll(client) shouldBe 1
          }

          withClue(
            "(2) LOAD-BEARING: zinc must reconcile to B's actual sources — B never declared the marker method, so a compile that leaves it in App.class is trusting inherited output: "
          ) {
            classBytesContain(appClass(wsB), Marker) shouldBe false
          }
          withClue("(1) core's source matches the inherited analysis, so it must noop — classfile untouched by B's compile: ") {
            Files.getLastModifiedTime(coreClass(wsB)) shouldBe coreMtimeAfterCopy
            Files.readAllBytes(coreClass(wsB)) shouldBe coreBytesAfterCopy
          }
        }
      } finally {
        deleteRecursively(wsA)
        deleteRecursively(wsB)
      }
    }
  }

  /** The inverse direction of the test above: the uncommitted edit is in the UPSTREAM project. The first test pins "dirty project recompiles, clean dependency
    * noops"; this one pins that the invalidation PROPAGATES — B's `core` recompile changes `Core`'s API back (the overload disappears), and `app`, whose own
    * source is identical to what the inherited analysis recorded, must be recompiled anyway because the API it was compiled against no longer exists. If the
    * copied analyses did not carry cross-project (external) API hashes correctly, `app` would silently keep linking against the phantom overload.
    *
    * `app`'s recompile is asserted via mtime, not bytes: its source never changed, so a correct recompile produces byte-identical output — the rewrite itself
    * is the observable.
    */
  test("dirty upstream: an API edit in core propagates through the copied dependency analyses and recompiles the dependent in B") {
    failAfter(Span(300, Seconds)) {
      val wsA = createWorkspace("copy-state-dirty-up-a-")
      val wsB = createWorkspace("copy-state-dirty-up-b-")
      try {
        // Phase A: compile clean, then compile an uncommitted API edit in core — app recompiles against the dirty API there too.
        BspTestHarness.withProjects(wsA, configs(wsA)) { client =>
          client.initialize()
          compileAll(client) shouldBe 1

          Files.writeString(wsA.resolve("core/src/Core.scala"), coreSourceDirty)
          compileAll(client) shouldBe 1
        }
        withClue("precondition: A's recompile must have baked the API marker into Core.class: ") {
          classBytesContain(coreClass(wsA), ApiMarker) shouldBe true
        }

        // Phase B: original sources inherit A's dirty state.
        BspTestHarness.withProjects(wsB, configs(wsB)) { client =>
          copyState(client, wsA, wsB).projects shouldBe List("app", "core")

          withClue("copy-state must clone A's dirty core classfiles verbatim: ") {
            classBytesContain(coreClass(wsB), ApiMarker) shouldBe true
          }

          val appMtimeAfterCopy = Files.getLastModifiedTime(appClass(wsB))

          client.initialize()
          withClue("B's compile over inherited state must succeed: ") {
            compileAll(client) shouldBe 1
          }

          withClue("zinc must reconcile core to B's actual sources — the API marker (and the overload) must be purged from Core.class: ") {
            classBytesContain(coreClass(wsB), ApiMarker) shouldBe false
          }
          withClue(
            "app must be recompiled in B even though its own source matches the inherited analysis — the core API it was compiled against changed back: "
          ) {
            Files.getLastModifiedTime(appClass(wsB)) should not be appMtimeAfterCopy
          }
        }
      } finally {
        deleteRecursively(wsA)
        deleteRecursively(wsB)
      }
    }
  }

  /** Regression test for a real bug: `-sourceroot` — the absolute path `ResolveProjects.sourceRoot` injects into every Scala 3 project's scalac options, for
    * Scala 3's TASTy portability — was the one path-bearing field `PortableAnalysisMappers` left as plain identity, never rebased between workspaces. Zinc's
    * `MiniSetup` equivalence check compares scalac options verbatim, so inheriting ANY project's analysis into a workspace at a different absolute path than it
    * was compiled under failed that check unconditionally, discarding the whole previous analysis and forcing a full recompile — regardless of whether anything
    * the project actually depends on changed.
    *
    * This hit copy-state harder than remote-cache: copy-state never ships `noop-manifest.bin` (see the clue above, "the noop manifest must not be inherited"),
    * so there is no fast path to mask it — every single copy-state use, for every Scala 3 project, was affected. The two tests above never caught this because
    * neither passes any scalac options at all (`ScalaConfig(ScalaV, Nil)`), so there was nothing for the broken mapper to get wrong.
    *
    * Unlike the dirty-parent tests, nothing here is actually dirty: A and B have byte-identical sources. The only thing that differs between the two workspaces
    * is their own absolute path — exactly the scenario `copy-state` exists for (a freshly created worktree, same commit as its parent) — so if the fix is doing
    * its job, both projects should noop in B, not just compile successfully.
    */
  test("sourceroot is rebased per workspace: inheriting state at a different absolute path must still noop when nothing actually changed") {
    failAfter(Span(300, Seconds)) {
      val wsA = createWorkspace("copy-state-sourceroot-a-")
      val wsB = createWorkspace("copy-state-sourceroot-b-")
      try {
        // Phase A: compile clean, with -sourceroot pointing at wsA's own path — exactly what a real Scala 3 project's build would inject.
        BspTestHarness.withProjects(wsA, configsWithSourceRoot(wsA)) { client =>
          client.initialize()
          compileAll(client) shouldBe 1
        }

        // Phase B: a fresh workspace with IDENTICAL sources inherits A's state via copy-state, then compiles. Its own -sourceroot points at wsB, not wsA.
        BspTestHarness.withProjects(wsB, configsWithSourceRoot(wsB)) { client =>
          copyState(client, wsA, wsB).projects shouldBe List("app", "core")

          withClue(
            "D8 deleted copy-state's manifest regeneration — neither project has a manifest at this point, regardless of how identical their sources are: "
          ) {
            val toPaths = bleep.BuildPaths(wsB, bleep.BuildLoader.find(wsB), model.BuildVariant.Normal)
            Files.exists(toPaths.zincDir(model.CrossProjectName.fromString("core").get).resolve("noop-manifest.bin")) shouldBe false
            Files.exists(toPaths.zincDir(model.CrossProjectName.fromString("app").get).resolve("noop-manifest.bin")) shouldBe false
          }

          val coreMtimeAfterCopy = Files.getLastModifiedTime(coreClass(wsB))
          val coreBytesAfterCopy = Files.readAllBytes(coreClass(wsB))
          val appMtimeAfterCopy = Files.getLastModifiedTime(appClass(wsB))
          val appBytesAfterCopy = Files.readAllBytes(appClass(wsB))

          client.initialize()
          withClue("B's compile over inherited state must succeed: ") {
            compileAll(client) shouldBe 1
          }

          withClue(
            "LOAD-BEARING: neither source changed between A and B, so both must noop. If -sourceroot's embedded absolute path (A's) is not rebased to B's " +
              "own workspace on load, zinc's MiniSetup equivalence check fails and the whole inherited analysis is discarded, forcing a full recompile of " +
              "everything despite nothing having actually changed: "
          ) {
            Files.getLastModifiedTime(coreClass(wsB)) shouldBe coreMtimeAfterCopy
            Files.readAllBytes(coreClass(wsB)) shouldBe coreBytesAfterCopy
            Files.getLastModifiedTime(appClass(wsB)) shouldBe appMtimeAfterCopy
            Files.readAllBytes(appClass(wsB)) shouldBe appBytesAfterCopy
          }
        }
      } finally {
        deleteRecursively(wsA)
        deleteRecursively(wsB)
      }
    }
  }

  /** Regression test for a real bug, now moot by construction rather than fixed: `copyProject` used to call `regenerateFromCopy` BEFORE cloning
    * `generated-sources`/`generated-resources` into `to`. A project with a sourcegen step records its generated files in the manifest exactly like a
    * hand-written source — so at the moment regeneration ran, those files were not yet on `to`'s disk, the content check saw them as missing, and regeneration
    * declined (never unsafe — it just forced a real Zinc round-trip instead of a noop). D8 deleted the regeneration step entirely, so there is no ordering
    * between "clone generated-sources" and "regenerate a manifest" left to get wrong. What this test still verifies: `cloneProject` clones generated
    * sources/resources for every project regardless of the two dirty-parent tests above never exercising them (neither has generated sources), and zinc's own
    * real invalidation — the only mechanism left — still correctly noops a project whose cloned generated source didn't change.
    *
    * Nothing here is dirty: `core`'s generated source is byte-identical in A and B (copy-state clones it verbatim).
    */
  test("generated sources: a project with sourcegen-style generated sources clones correctly and still noops on B's first real compile") {
    failAfter(Span(300, Seconds)) {
      val wsA = createWorkspace("copy-state-gensrc-a-")
      val wsB = createWorkspace("copy-state-gensrc-b-")
      try {
        val crossName = model.CrossProjectName.fromString("core").get
        val genDirA = bleep.BuildPaths(wsA, bleep.BuildLoader.find(wsA), model.BuildVariant.Normal).generatedSourcesDir(crossName, "fake-sourcegen")
        Files.createDirectories(genDirA)
        Files.writeString(
          genDirA.resolve("Generated.scala"),
          """package corelib
            |
            |object Generated { val value: Int = 1 }
            |""".stripMargin
        )

        // Phase A: compile clean, with the generated source already in place — standing in for a sourcegen step that ran before this compile.
        BspTestHarness.withProjects(wsA, configsWithGeneratedSource(wsA)) { client =>
          client.initialize()
          compileAll(client) shouldBe 1
        }

        // Phase B: a fresh workspace, never sourcegen'd, inherits A's state via copy-state — `generated-sources` only exists on B because the clone put it there.
        BspTestHarness.withProjects(wsB, configsWithGeneratedSource(wsB)) { client =>
          copyState(client, wsA, wsB).projects shouldBe List("app", "core")

          val toPaths = bleep.BuildPaths(wsB, bleep.BuildLoader.find(wsB), model.BuildVariant.Normal)
          withClue("core's generated source must actually have been cloned onto B's disk — not just its classes, which depend on it having been: ") {
            Files.exists(
              toPaths.generatedSourcesDir(crossName, "fake-sourcegen").resolve("Generated.scala")
            ) shouldBe true
          }

          val coreMtimeAfterCopy = Files.getLastModifiedTime(coreClass(wsB))
          val coreBytesAfterCopy = Files.readAllBytes(coreClass(wsB))

          client.initialize()
          withClue("B's compile over inherited state must succeed: ") {
            compileAll(client) shouldBe 1
          }

          withClue(
            "LOAD-BEARING: core's generated source never changed between A and B, so zinc's own real invalidation — the only mechanism left after D8 — " +
              "must still noop it, the same as it would for a hand-written source: "
          ) {
            Files.getLastModifiedTime(coreClass(wsB)) shouldBe coreMtimeAfterCopy
            Files.readAllBytes(coreClass(wsB)) shouldBe coreBytesAfterCopy
          }
        }
      } finally {
        deleteRecursively(wsA)
        deleteRecursively(wsB)
      }
    }
  }

  /** D8 deleted copy-state's own manifest regeneration, which was the one place in this handler that ever read a `from` analysis file's own content before
    * trusting it. `cloneProject` itself (see its doc comment) does not, and deliberately doesn't, validate a `from` analysis file before cloning it — a MISSING
    * one is the ordinary state of an uncompiled or Kotlin project, and the file isn't even a standard zip, so there's no cheap way to detect corruption without
    * re-deserializing it the way `ZincBridge` already does on load.
    *
    * This test proves that's actually safe, not just "probably fine": `core`'s inherited analysis is deleted outright, `app`'s is overwritten with garbage
    * bytes, copy-state still clones both projects without complaint (nothing here is copy-state's problem to catch), and B's first real compile must still (1)
    * succeed — not crash on the corrupt bytes — and (2) actually rewrite BOTH classfiles from scratch, proving `ZincBridge`'s own "no analysis" and "corrupt
    * analysis" recovery paths kicked in — a silently-propagated bad clone would instead either fail the compile outright or, worse, trust the inherited
    * classfile as if it were still valid.
    */
  test("missing or corrupt analysis in `from`: copy-state clones it as-is, and B's first real compile self-heals loudly rather than trusting it") {
    failAfter(Span(300, Seconds)) {
      val wsA = createWorkspace("copy-state-badanalysis-a-")
      val wsB = createWorkspace("copy-state-badanalysis-b-")
      try {
        BspTestHarness.withProjects(wsA, configs(wsA)) { client =>
          client.initialize()
          compileAll(client) shouldBe 1
        }

        val coreName = model.CrossProjectName.fromString("core").get
        val appName = model.CrossProjectName.fromString("app").get
        val fromPaths = bleep.BuildPaths(wsA, bleep.BuildLoader.find(wsA), model.BuildVariant.Normal)
        Files.delete(fromPaths.zincAnalysisFile(coreName))
        Files.write(fromPaths.zincAnalysisFile(appName), "not an analysis, just garbage bytes".getBytes(StandardCharsets.UTF_8))

        BspTestHarness.withProjects(wsB, configs(wsB)) { client =>
          withClue("copy-state itself must not refuse or choke on a missing/corrupt `from` analysis file — that's not its problem to catch: ") {
            copyState(client, wsA, wsB).projects shouldBe List("app", "core")
          }

          // Captured AFTER the copy, BEFORE any compile: a real rebuild must move both past this.
          val coreMtimeAfterCopy = Files.getLastModifiedTime(coreClass(wsB))
          val appMtimeAfterCopy = Files.getLastModifiedTime(appClass(wsB))

          client.initialize()
          withClue("B's compile must succeed despite the inherited corruption/absence — a crash here would mean the bad state propagated, just loudly: ") {
            compileAll(client) shouldBe 1
          }

          withClue(
            "LOAD-BEARING: both classfiles must actually have been rewritten — ZincBridge's own \"no analysis\" (core) and \"corrupt analysis\" (app) " +
              "recovery paths must have kicked in and forced a clean rebuild of each, rather than a noop silently trusting an inherited classfile with no " +
              "(or garbage) analysis behind it: "
          ) {
            Files.getLastModifiedTime(coreClass(wsB)) should not be coreMtimeAfterCopy
            Files.getLastModifiedTime(appClass(wsB)) should not be appMtimeAfterCopy
          }
        }
      } finally {
        deleteRecursively(wsA)
        deleteRecursively(wsB)
      }
    }
  }

  /** Regression test for a real bug: `checkNoopFromDirs`'s source-root check was one-directional — it only verified every CURRENTLY configured root was
    * recorded in the manifest, never the reverse. Copy-state's own premise (seeding a worktree on a different branch than `from`) is exactly the condition that
    * trips this: `core`'s build in A configures two source roots, `core/src` and `core/src-legacy`; B's build only configures `core/src`, even though
    * `core/src-legacy` (and its file, byte-identical to A's) is still physically present on disk — e.g. a branch that stopped compiling a directory without
    * deleting it yet. `regenerateFromCopy` has no visibility into B's actual config, so it verifies and writes a manifest covering both roots regardless; only
    * the real compile-time check, against B's actual resolved sources, can catch the mismatch.
    *
    * Nothing about `core/src`'s own content is dirty here — this isn't the dirty-parent scenario above, it's a config divergence the clone itself cannot see.
    */
  test("dropped source root still present on disk: a noop must not survive a source root removed from config") {
    failAfter(Span(300, Seconds)) {
      val wsA = createWorkspace("copy-state-droproot-a-")
      val wsB = createWorkspace("copy-state-droproot-b-")
      try {
        def addLegacyRoot(ws: Path): Unit = {
          Files.createDirectories(ws.resolve("core/src-legacy"))
          Files.writeString(ws.resolve("core/src-legacy/Legacy.scala"), legacySource)
        }
        addLegacyRoot(wsA)
        addLegacyRoot(wsB)

        // Phase A: core/src AND core/src-legacy are both configured and compiled.
        BspTestHarness.withProjects(wsA, configsWithExtraSourceRoot(wsA)) { client =>
          client.initialize()
          compileAll(client) shouldBe 1
        }
        withClue("precondition: A's core must have actually compiled Legacy.scala too: ") {
          Files.exists(legacyClass(wsA)) shouldBe true
        }

        // Phase B: B's build config for `core` never mentions core/src-legacy — only [[configs]]'s
        // original single root — even though the directory (and its byte-identical file) physically
        // exists on disk, added above. Copy-state clones A's state, Legacy.class included.
        BspTestHarness.withProjects(wsB, configs(wsB)) { client =>
          copyState(client, wsA, wsB).projects shouldBe List("app", "core")

          withClue("copy-state must clone A's core classfiles verbatim, Legacy.class included: ") {
            Files.exists(legacyClass(wsB)) shouldBe true
          }

          client.initialize()
          withClue("B's compile over inherited state must succeed: ") {
            compileAll(client) shouldBe 1
          }

          withClue(
            "LOAD-BEARING: B's build never configures core/src-legacy as a source root for `core`, even though the directory is still physically present " +
              "with content identical to A's. A noop here would trust A's classes — compiled WITH core/src-legacy — as B's correct output, leaving " +
              "Legacy.class behind even though a real compile under B's actual config would never produce it: "
          ) {
            Files.exists(legacyClass(wsB)) shouldBe false
          }
        }
      } finally {
        deleteRecursively(wsA)
        deleteRecursively(wsB)
      }
    }
  }

  /** Same shape as [[configs]], but with a third, standalone project `aaa` — alphabetically first, so copy-state's `.sortBy(_.value)` project order reaches it
    * before `app`/`core`. Exists purely to give the test below a way to freeze copy-state (by holding `aaa`'s own `from`-side lock) at a point that still lets
    * `allToLocks` acquire every project's `to`-side lock up front, exactly as production does.
    */
  private def configsWithDummyFirst(ws: Path): List[BspTestHarness.ProjectConfig] =
    BspTestHarness.ProjectConfig(
      name = "aaa",
      sources = Set(ws.resolve("aaa/src")),
      classpath = scalaLib,
      languageConfig = ScalaConfig(ScalaV, Nil),
      dependsOn = Set.empty,
      isTest = false
    ) :: configs(ws)

  private val aaaSource =
    """package aaalib
      |
      |class Aaa { def aaaValue: Int = 1 }
      |""".stripMargin

  /** Regression test for a real bug — `handleCopyState` used to take a lock only on `from` (Shared, blocking writers there), never on `to`, so the clone ran
    * against the destination with no protection at all, on the sole assumption that "`to` has typically never connected". Nothing enforced that assumption. The
    * fix (predating D8) added an Exclusive `to`-side lock per project.
    *
    * D8 changed how long that lock is held, though: there is no second manifest-regeneration phase left to protect across (see `handleCopyState`'s doc
    * comment), so a project's `to`-lock is now acquired right before, and released right after, THAT project's own clone — not up front for every project, held
    * for the whole call. This test pins the new, narrower guarantee from both directions, using `aaa`/`app`/`core` processed in that alphabetical order:
    *
    *   1. While copy-state is frozen reading `core` from A (the LAST project), `aaa` and `app` — already fully cloned into B — must have their `to`-side locks
    *      FREE again: an external attempt to take `app`'s lock in B must succeed immediately, proving the lock didn't outlive its own project's clone.
    *   1. At that same moment, `core`'s own `to`-side lock in B must still be held: an external attempt to take it must fail outright (not merely wait),
    *      proving the destination is still actively protected while ITS clone is in flight — the original bug this test exists for is still caught.
    */
  test("destination lock: a project's own lock is held only while it's being cloned, then released — not up front for every project") {
    failAfter(Span(300, Seconds)) {
      val wsA = createWorkspace("copy-state-dest-lock-a-")
      val wsB = createWorkspace("copy-state-dest-lock-b-")
      try {
        Files.createDirectories(wsA.resolve("aaa/src"))
        Files.writeString(wsA.resolve("aaa/src/Aaa.scala"), aaaSource)
        Files.createDirectories(wsB.resolve("aaa/src"))
        Files.writeString(wsB.resolve("aaa/src/Aaa.scala"), aaaSource)

        BspTestHarness.withProjects(wsA, configsWithDummyFirst(wsA)) { client =>
          client.initialize()
          val targets = client.buildTargets().targets.map(_.id)
          targets should have size 3
          client.compile(targets).statusCode.value shouldBe 1
        }

        BspTestHarness.withProjects(wsB, configsWithDummyFirst(wsB)) { client =>
          val fromPaths = bleep.BuildPaths(wsA, bleep.BuildLoader.find(wsA), model.BuildVariant.Normal)
          val toPaths = bleep.BuildPaths(wsB, bleep.BuildLoader.find(wsB), model.BuildVariant.Normal)
          val appName = model.CrossProjectName.fromString("app").get
          val coreName = model.CrossProjectName.fromString("core").get

          var releaseFreeze: Option[cats.effect.IO[Unit]] = None
          try {
            // Freeze copy-state reading `core` from A — the LAST project alphabetically, so by the time copy-state
            // is stuck here, `aaa` and `app` have already been fully cloned into B and had their `to`-locks released.
            val (_, freeze) = ProjectLock
              .acquire(
                coreName,
                fromPaths.variantBuildDir(coreName).resolve("classes"),
                ProjectLock.LockMode.Exclusive,
                5.seconds,
                () => (),
                operation = "test: freeze copy-state read"
              )
              .allocated
              .unsafeRunSync()
            releaseFreeze = Some(freeze)

            val copyStateResult: Future[CopyStateResponse] = Future(copyState(client, wsA, wsB))(using ExecutionContext.global)
            Thread.sleep(500)
            withClue("setup check: copy-state must still be frozen reading A's `core`, held externally above: ") {
              intercept[TimeoutException](Await.result(copyStateResult, 50.millis))
            }

            withClue(
              "`app` was already cloned into B before copy-state ever reached `core`, and its `to`-lock must have been released again right after — an " +
                "external attempt to take it now must succeed promptly, not wait out even a short timeout: "
            ) {
              val outcome = ProjectLock
                .acquire(
                  appName,
                  toPaths.variantBuildDir(appName).resolve("classes"),
                  ProjectLock.LockMode.Exclusive,
                  5.seconds,
                  () => (),
                  operation = "test: external attempt"
                )
                .use(_ => cats.effect.IO.unit)
                .attempt
                .unsafeRunSync()
              outcome shouldBe Right(())
            }

            withClue(
              "LOAD-BEARING: `core`'s own `to`-lock in B must still be held right now — its clone is the one copy-state is mid-flight on. An external " +
                "attempt to take it must fail outright (not merely wait past this short timeout), proving the destination is still protected during its " +
                "own clone even though no later phase needs the lock anymore: "
            ) {
              val outcome = ProjectLock
                .acquire(
                  coreName,
                  toPaths.variantBuildDir(coreName).resolve("classes"),
                  ProjectLock.LockMode.Exclusive,
                  300.millis,
                  () => (),
                  operation = "test: external attempt"
                )
                .use(_ => cats.effect.IO.unit)
                .attempt
                .unsafeRunSync()
              outcome.left.map(_.getClass) shouldBe Left(classOf[ProjectLock.LockTimeoutException])
            }

            freeze.unsafeRunSync() // let copy-state proceed
            releaseFreeze = None
            Await.result(copyStateResult, 60.seconds).projects shouldBe List("aaa", "app", "core")
          } finally releaseFreeze.foreach(_.attempt.unsafeRunSync())
        }
      } finally {
        deleteRecursively(wsA)
        deleteRecursively(wsB)
      }
    }
  }
}
