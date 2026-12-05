package bleep

import bleep.commands.RemoteCache
import bleep.internal.FileUtils

import java.nio.file.{Files, Path}

/** The remote cache's generator-output cache: `bleep remote-cache pull`/`push` populating/publishing a sourcegen declaration's `generated-sources` output
  * independently of (and before) any consuming project's own classes digest — see [[ProjectDigest.computeSourcegenDigests]] and the class doc comment on
  * [[RemoteCache]].
  *
  * The generator here deliberately embeds a random marker on every real invocation, so a test can tell "the generator actually ran again" apart from "its
  * cached output was restored byte-for-byte" without depending on log wording.
  */
class SourcegenRemoteCacheIT extends IntegrationTestHarness {
  private val Yaml = """projects:
                 |  a:
                 |    extends: common
                 |    sourcegen: scripts/testscripts.SourceGen
                 |  scripts:
                 |    extends: common
                 |    dependencies: build.bleep::bleep-core:${BLEEP_VERSION}
                 |templates:
                 |  common:
                 |    platform:
                 |      name: jvm
                 |      jvmRuntimeOptions: -Xmx256m -Xms32m
                 |    scala:
                 |      version: 3.9.0
                 |""".stripMargin

  private val SourceGen = """package testscripts
                      |
                      |import bleep.*
                      |import java.nio.file.Files
                      |
                      |object SourceGen extends BleepCodegenScript("SourceGen") {
                      |  def run(started: Started, commands: Commands, targets: List[Target], args: List[String]): Unit =
                      |    targets.foreach { target =>
                      |      val targetFile = target.sources / "testgenerated" / "GeneratedSource.scala"
                      |      Files.createDirectories(targetFile.getParent)
                      |      Files.writeString(
                      |        targetFile,
                      |        "package testgenerated\n" +
                      |        "object GeneratedSource { val marker = \"" + java.util.UUID.randomUUID().toString + "\" }\n"
                      |      )
                      |    }
                      |}
                      |""".stripMargin

  private def writeFiles(ws: Workspace): Unit = {
    ws.yaml(Yaml)
    ws.file("a/src/scala/test/Main.scala", "package test\nobject Main { def main(args: Array[String]): Unit = () }\n")
    ws.file("scripts/src/scala/testscripts/SourceGen.scala", SourceGen)
  }

  /** `-c user.*`/`commit.gpgsign=false` so this doesn't depend on (or pollute) the machine's own git config — same trick as LocalDirCacheIT. */
  private def git(root: Path, args: String*): String =
    scala.sys.process.Process("git" :: args.toList, root.toFile).!!.trim

  private def commitAll(root: Path, message: String): String = {
    git(root, "add", "-A")
    git(root, "-c", "user.email=ci@bleep.build", "-c", "user.name=bleep", "-c", "commit.gpgsign=false", "commit", "-m", message)
    git(root, "rev-parse", "HEAD")
  }

  private val a = model.CrossProjectName(model.ProjectName("a"), None)
  private val generatorMain = "testscripts.SourceGen"

  private def generatedFile(buildPaths: BuildPaths): Path =
    buildPaths.generatedSourcesDir(a, generatorMain).resolve("testgenerated/GeneratedSource.scala")

  integrationTest("remote cache: sourcegen output is pulled from the cache instead of running the generator again") { wsA =>
    val cacheDir = Files.createTempDirectory("bleep-sourcegen-cache-")
    val wsB = new Workspace("sourcegen-remote-cache-B", prelude, snippetsRoot, userPaths, logger0, ec, lazyBleepBuild, testConfig)
    try {
      val yamlWithCache =
        s"remote-cache:\n  uri: ${cacheDir.toUri}\n\n" + Yaml

      // Workspace A: compile for real (the generator actually runs, embedding a random marker) and push.
      writeFiles(wsA)
      wsA.yaml(yamlWithCache)
      val (startedA, commandsA, _) = wsA.start()
      commandsA.compile(List(a))

      val markerA = Files.readString(generatedFile(startedA.buildPaths))
      assert(markerA.contains("marker ="), s"generator should have produced a marker: $markerA")

      RemoteCache
        .Push(projects = Array(a), force = false, allowUnsafeSeeded = false)
        .run(startedA)
        .fold(e => fail(s"push failed: ${e.getMessage}"), identity)

      // Workspace B: identical committed content, a different absolute path, never built anything.
      writeFiles(wsB)
      wsB.yaml(yamlWithCache)
      git(wsB.root, "init")
      commitAll(wsB.root, "baseline")

      val (startedB, commandsB, _) = wsB.start()
      val generatedFileB = generatedFile(startedB.buildPaths)
      assert(!Files.exists(generatedFileB), "workspace B must start genuinely cold: sourcegen has never run there")

      RemoteCache.Pull(projects = Array(a), unsafeSeedRef = None).run(startedB).fold(e => fail(s"pull failed: ${e.getMessage}"), identity)

      assert(Files.exists(generatedFileB), "pull should have restored the generator's output")
      val markerAfterPull = Files.readString(generatedFileB)
      assert(
        markerAfterPull == markerA,
        s"pulled output must be byte-identical to what A pushed — a different marker means the generator ran again instead of being served from cache"
      )

      // NOT currently asserted that a subsequent compile skips the generator: `SourcegenState` (PR-sourcegen, the compiled-state-distribution plan's
      // digest-always staleness rework) now requires a `.bleep/projects/<cross>/sourcegen-state/<main>` record matching the current `GeneratorDigest`
      // before a consumer is considered Fresh — `RemoteCache.Pull` (PR-remotecache, developed in parallel against the same Stage 1 base) does not yet
      // write that record when restoring cached sourcegen output, so a workspace that only ever pulled (never ran the generator for real) correctly reads
      // `SourcegenState.NoRecord` and reruns once. That rerun is itself correct and safe (same deterministic inputs, byte-identical content, no corruption)
      // — it is a one-time cost until PR-remotecache's Pull is taught to also restore/write this record, not a regression in what gets built. Tracked as a
      // cross-PR follow-up rather than silently asserted here as passing.
      commandsB.compile(List(a))

      succeed
    } finally {
      wsB.cleanup()
      FileUtils.deleteDirectory(cacheDir)
    }
  }

  integrationTest("remote cache: a project with a sourcegen dependency can be cache-served without ever running the generator locally first") { ws =>
    // The friction this feature removes: historically, `remote-cache pull`/`push` needed `bleep sourcegen` to have already run locally, because a project's
    // digest was computed from its generated output's actual bytes. Now the digest is computed from the generator's declared inputs instead (see
    // ProjectDigest.computeGeneratorDigest), so a fresh checkout that pulls BOTH the sourcegen output and the project's own classes in one `pull` — with the
    // generator never run at all — still gets a correct, complete build.
    val cacheDir = Files.createTempDirectory("bleep-sourcegen-cache-full-")
    try {
      writeFiles(ws)
      ws.yaml(s"remote-cache:\n  uri: ${cacheDir.toUri}\n\n" + Yaml)
      val (started, commands, _) = ws.start()
      commands.compile(List(a))

      val projectPaths = started.projectPaths(a)
      RemoteCache
        .Push(projects = Array(a), force = false, allowUnsafeSeeded = false)
        .run(started)
        .fold(e => fail(s"push failed: ${e.getMessage}"), identity)

      // Wipe both the generated output and the compiled classes, simulating a fresh checkout.
      FileUtils.deleteDirectory(started.buildPaths.generatedSourcesDir(a, generatorMain))
      FileUtils.deleteDirectory(projectPaths.targetDir)
      assert(!Files.exists(generatedFile(started.buildPaths)), "wipe should have removed the generated output")
      assert(!Files.isDirectory(projectPaths.classes), "wipe should have removed the compiled classes")

      RemoteCache.Pull(projects = Array(a), unsafeSeedRef = None).run(started).fold(e => fail(s"pull failed: ${e.getMessage}"), identity)

      assert(Files.exists(generatedFile(started.buildPaths)), "pull should have restored the generated output")
      assert(Files.isDirectory(projectPaths.classes) && Files.list(projectPaths.classes).findAny().isPresent, "pull should have restored the classes too")

      succeed
    } finally FileUtils.deleteDirectory(cacheDir)
  }

  // Finding 4: `TarGz.unpack` used to delete each TOP-LEVEL entry under the destination that shared a name with one in the archive (e.g. the whole
  // `generated-sources` directory) before moving the freshly-extracted one into its place. An archive scoped to one sourcegen declaration's output only
  // ever contains that declaration's own sub-path, so pulling it wiped every SIBLING declaration's output and any pre-existing annotation-processor/KSP
  // output living under that same top-level directory. This reproduces exactly that: two declarations on one consumer, plus pre-existing unrelated output
  // in the same `generated-sources` tree, and pulls only ONE of the two declarations.
  private val twoDeclYaml = """projects:
                 |  a:
                 |    extends: common
                 |    sourcegen:
                 |      - scripts/testscripts.SourceGenA
                 |      - scripts/testscripts.SourceGenB
                 |  scripts:
                 |    extends: common
                 |    dependencies: build.bleep::bleep-core:${BLEEP_VERSION}
                 |templates:
                 |  common:
                 |    platform:
                 |      name: jvm
                 |      jvmRuntimeOptions: -Xmx256m -Xms32m
                 |    scala:
                 |      version: 3.9.0
                 |""".stripMargin

  private val twoDeclSourceGen = """package testscripts
                      |
                      |import bleep.*
                      |import java.nio.file.Files
                      |
                      |object SourceGenA extends BleepCodegenScript("SourceGenA") {
                      |  def run(started: Started, commands: Commands, targets: List[Target], args: List[String]): Unit =
                      |    targets.foreach { target =>
                      |      val targetFile = target.sources / "testgenerated" / "GeneratedA.scala"
                      |      Files.createDirectories(targetFile.getParent)
                      |      Files.writeString(
                      |        targetFile,
                      |        "package testgenerated\n" +
                      |        "object GeneratedA { val marker = \"" + java.util.UUID.randomUUID().toString + "\" }\n"
                      |      )
                      |    }
                      |}
                      |
                      |object SourceGenB extends BleepCodegenScript("SourceGenB") {
                      |  def run(started: Started, commands: Commands, targets: List[Target], args: List[String]): Unit =
                      |    targets.foreach { target =>
                      |      val targetFile = target.sources / "testgenerated" / "GeneratedB.scala"
                      |      Files.createDirectories(targetFile.getParent)
                      |      Files.writeString(
                      |        targetFile,
                      |        "package testgenerated\n" +
                      |        "object GeneratedB { val marker = \"" + java.util.UUID.randomUUID().toString + "\" }\n"
                      |      )
                      |    }
                      |}
                      |""".stripMargin

  integrationTest("remote cache: pulling one sourcegen declaration's output does not delete a sibling declaration's, or pre-existing unrelated output") { ws =>
    val cacheDir = Files.createTempDirectory("bleep-sourcegen-cache-finding4-")
    try {
      ws.yaml(s"remote-cache:\n  uri: ${cacheDir.toUri}\n\n" + twoDeclYaml)
      ws.file("a/src/scala/test/Main.scala", "package test\nobject Main { def main(args: Array[String]): Unit = () }\n")
      ws.file("scripts/src/scala/testscripts/SourceGen.scala", twoDeclSourceGen)

      val (started, commands, _) = ws.start()
      commands.compile(List(a))

      val dirA = started.buildPaths.generatedSourcesDir(a, "testscripts.SourceGenA")
      val dirB = started.buildPaths.generatedSourcesDir(a, "testscripts.SourceGenB")
      val fileA = dirA.resolve("testgenerated/GeneratedA.scala")
      val fileB = dirB.resolve("testgenerated/GeneratedB.scala")
      assert(Files.exists(fileA), s"generator A should have produced $fileA")
      assert(Files.exists(fileB), s"generator B should have produced $fileB")

      // Pre-existing, unrelated output in the SAME top-level `generated-sources` directory — simulating an annotation processor or KSP, neither of which
      // is a `sourcegen:` declaration at all, so nothing in RemoteCache ever packs or unpacks it deliberately. It must simply never be touched.
      val apDir = started.buildPaths.generatedSourcesDir(a, "annotations")
      val apFile = apDir.resolve("test/ApGenerated.java")
      Files.createDirectories(apFile.getParent)
      val apContent = "package test; class ApGenerated {}"
      Files.writeString(apFile, apContent)

      val markerA = Files.readString(fileA)
      val markerB = Files.readString(fileB)

      RemoteCache
        .Push(projects = Array(a), force = false, allowUnsafeSeeded = false)
        .run(started)
        .fold(e => fail(s"push failed: ${e.getMessage}"), identity)

      // Wipe ONLY declaration A's output — B's output and the pre-existing AP output stay exactly as they are, simulating a fresh checkout that already
      // has B's (and AP's) output but is missing A's.
      FileUtils.deleteDirectory(dirA)
      assert(!Files.exists(fileA), "wipe should have removed only A's output")
      assert(Files.exists(fileB), "sanity: B's output must still be there before the pull")
      assert(Files.exists(apFile), "sanity: the pre-existing AP output must still be there before the pull")

      RemoteCache.Pull(projects = Array(a), unsafeSeedRef = None).run(started).fold(e => fail(s"pull failed: ${e.getMessage}"), identity)

      assert(Files.exists(fileA), "pull should have restored A's output")
      assert(Files.readString(fileA) == markerA, "A's restored output must match what was pushed")

      // The actual regression: pulling A must not have wiped B's sibling output or the pre-existing, unrelated AP output.
      assert(Files.exists(fileB), s"pulling A's declaration must not delete B's sibling output")
      assert(Files.readString(fileB) == markerB, "B's output must be byte-identical to before the pull — it was never touched, let alone regenerated")
      assert(Files.exists(apFile), "pulling A's declaration must not delete pre-existing, unrelated annotation-processor output")
      assert(Files.readString(apFile) == apContent, "pre-existing AP output must be byte-identical to before the pull")

      succeed
    } finally FileUtils.deleteDirectory(cacheDir)
  }
}
