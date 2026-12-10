package bleep

import bleep.analysis.NoopManifestStore
import bleep.commands.RemoteCache
import bleep.internal.FileUtils

import java.nio.file.{Files, Path}
import scala.jdk.StreamConverters.*

/** The `file://` cache backend: same push/pull semantics as the S3 backend, but keys are files under a local directory and no credentials are required.
  *
  * Deliberately does NOT override `testConfig`: the harness default has no `remoteCacheCredentials`, so these tests prove the local backend never asks for them
  * (the S3 path fails hard without credentials).
  */
class LocalDirCacheIT extends IntegrationTestHarness {

  private def listRelativeFiles(dir: Path): List[String] =
    if (!Files.isDirectory(dir)) Nil
    else
      scala.util
        .Using(Files.walk(dir)) { stream =>
          stream
            .toScala(List)
            .filter(Files.isRegularFile(_))
            .map(p => dir.relativize(p).toString.replace('\\', '/'))
            .sorted
        }
        .getOrElse(Nil)

  integrationTest(
    "local dir cache: push writes archive, pull restores classes; the next compile is real and writes its own manifest (D8), no credentials involved"
  ) { ws =>
    val cacheDir = Files.createTempDirectory("bleep-local-cache-")
    try {
      ws.yaml(
        s"""remote-cache:
           |  uri: ${cacheDir.toUri}
           |
           |projects:
           |  greeter:
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |""".stripMargin
      )
      ws.file(
        "greeter/src/scala/com/test/Greeter.scala",
        """package com.test
          |object Greeter { def hello: String = "hi" }
          |""".stripMargin
      )

      val (started, commands, _) = ws.start()
      val greeter = model.CrossProjectName(model.ProjectName("greeter"), None)
      ws.compileAll()

      val projectPaths = started.projectPaths(greeter)
      val analysisFile = projectPaths.targetDir.resolve(".zinc/analysis.zip")
      val classFile = projectPaths.classes.resolve("com/test/Greeter.class")
      val noopManifest = NoopManifestStore.manifestPath(analysisFile)

      assert(Files.exists(classFile), s"compile should have produced $classFile")
      assert(Files.exists(analysisFile), s"compile should have produced $analysisFile")

      // === PUSH ===
      RemoteCache.Push(projects = Array.empty, force = false, allowUnsafeSeeded = false).run(started).fold(e => fail(s"push failed: ${e.getMessage}"), identity)

      // Cache dir should contain exactly one object: <project>/<digest>.tar.gz (no prefix for file backend).
      val cached = listRelativeFiles(cacheDir)
      assert(cached.size == 1, s"expected 1 cached object, got $cached")
      val cacheKey = cached.head
      assert(cacheKey.startsWith("greeter/"), s"unexpected cache key: $cacheKey")
      assert(cacheKey.endsWith(".tar.gz"), s"unexpected cache key extension: $cacheKey")
      assert(!cached.exists(_.endsWith(".tmp")), s"temp files must not survive an atomic put: $cached")

      // Archive must ship classes + analysis but never the per-machine noop manifest.
      val unpackDir = Files.createTempDirectory("bleep-local-cache-inspect-")
      try {
        TarGz.unpack(Files.readAllBytes(cacheDir.resolve(cacheKey)), unpackDir)
        val archived = listRelativeFiles(unpackDir)
        assert(archived.exists(_.endsWith("Greeter.class")), s"archive missing classes: $archived")
        assert(archived.exists(_ == ".zinc/analysis.zip"), s"archive missing analysis: $archived")
        assert(!archived.exists(_.endsWith("noop-manifest.bin")), s"noop-manifest.bin must not be shipped, got $archived")
      } finally FileUtils.deleteDirectory(unpackDir)

      // Second push without --force skips: headObject sees the existing file.
      RemoteCache
        .Push(projects = Array.empty, force = false, allowUnsafeSeeded = false)
        .run(started)
        .fold(e => fail(s"second push failed: ${e.getMessage}"), identity)
      assert(listRelativeFiles(cacheDir) == cached, "second push should not have written new keys")

      // === WIPE LOCAL, PULL ===
      FileUtils.deleteDirectory(projectPaths.targetDir)
      assert(!Files.exists(classFile), "wipe should have removed local classes")

      RemoteCache.Pull(projects = Array.empty, unsafeSeedRef = None).run(started).fold(e => fail(s"pull failed: ${e.getMessage}"), identity)

      assert(Files.exists(classFile), s"pull should have restored $classFile")
      assert(Files.exists(analysisFile), s"pull should have restored $analysisFile")
      // D8: pull no longer regenerates the noop manifest — that mechanism is deleted outright, so the first compile after a pull always runs a real Zinc
      // check instead of a specialized fast-path shortcut.
      if (NoopManifestStore.ctimeAvailable)
        assert(!Files.exists(noopManifest), s"pull must NOT regenerate $noopManifest — that shortcut is deleted (D8)")

      commands.compile(List(greeter)).discard()
      if (NoopManifestStore.ctimeAvailable) {
        assert(Files.exists(noopManifest), s"the real compile that follows a pull should have written $noopManifest itself")
        val loaded = NoopManifestStore.load(analysisFile).getOrElse(fail("the freshly written manifest must load"))
        assert(loaded.cachedResult.outputDir == projectPaths.classes, s"manifest outputDir wrong: ${loaded.cachedResult.outputDir}")
      }
      succeed
    } finally FileUtils.deleteDirectory(cacheDir)
  }

  /** Regression test for #718: Scala encodes every character that isn't a legal JVM identifier char as `$uXXXX` (a space becomes `$u0020`), so a
    * backtick-quoted identifier with a few spaces in it produces a `.class` basename that blows past ustar's 100-byte name field, with no `/` in it to split
    * on. `TarGz.writeTarEntry` used to throw `IllegalArgumentException: Path too long for tar` packing this; it now falls back to a POSIX PAX extended header,
    * which the reader must also understand. This pushes the project to a file-backed cache and pulls it into a wiped-out local state, then checks both the
    * restored filename and the class bytes match the original -- a round-trip through the exact write/read path the bug lived in.
    */
  integrationTest("local dir cache: a class basename over 100 bytes round-trips through a PAX extended header") { ws =>
    val cacheDir = Files.createTempDirectory("bleep-local-cache-pax-")
    try {
      ws.yaml(
        s"""remote-cache:
           |  uri: ${cacheDir.toUri}
           |
           |projects:
           |  probe:
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |""".stripMargin
      )
      ws.file(
        "probe/src/scala/Example.scala",
        """object Example {
          |  object `a b c d e f g h i j k l m n o p`
          |}
          |""".stripMargin
      )

      val (started, _, _) = ws.start()
      val probe = model.CrossProjectName(model.ProjectName("probe"), None)
      ws.compileAll()

      val projectPaths = started.projectPaths(probe)
      val classesDir = projectPaths.classes

      val longClassFile = scala.util
        .Using(Files.walk(classesDir)) { stream =>
          stream.toScala(List).filter(p => Files.isRegularFile(p) && p.getFileName.toString.getBytes("UTF-8").length > 100).sorted
        }
        .getOrElse(Nil)
        .headOption
        .getOrElse(fail(s"expected a compiled class file with a basename over 100 bytes under $classesDir"))

      val relPath = classesDir.relativize(longClassFile)
      val originalBytes = Files.readAllBytes(longClassFile)

      // === PUSH ===
      RemoteCache.Push(projects = Array.empty, force = false, allowUnsafeSeeded = false).run(started).fold(e => fail(s"push failed: ${e.getMessage}"), identity)

      // === WIPE LOCAL, PULL ===
      FileUtils.deleteDirectory(projectPaths.targetDir)
      assert(!Files.exists(longClassFile), "wipe should have removed local classes")

      RemoteCache.Pull(projects = Array.empty, unsafeSeedRef = None).run(started).fold(e => fail(s"pull failed: ${e.getMessage}"), identity)

      val restored = classesDir.resolve(relPath)
      assert(Files.exists(restored), s"pull should have restored $restored with its original (mangled) filename, got contents of $classesDir")
      assert(Files.readAllBytes(restored).sameElements(originalBytes), "restored class bytes must match the original exactly")
      succeed
    } finally FileUtils.deleteDirectory(cacheDir)
  }

  /** `-c user.*`/`commit.gpgsign=false` so this doesn't depend on (or pollute) the machine's own git config — same trick as StampsIT/CiCommandIT. */
  private def git(root: Path, args: String*): String =
    scala.sys.process.Process("git" :: args.toList, root.toFile).!!.trim

  private def commitAll(root: Path, message: String): String = {
    git(root, "add", "-A")
    git(root, "-c", "user.email=ci@bleep.build", "-c", "user.name=bleep", "-c", "commit.gpgsign=false", "commit", "-m", message)
    git(root, "rev-parse", "HEAD")
  }

  integrationTest("local dir cache: --unsafe-seed-ref seeds an exact-digest miss; push refuses until a real compile verifies it") { ws =>
    val cacheDir = Files.createTempDirectory("bleep-local-cache-seed-")
    try {
      ws.yaml(
        s"""remote-cache:
           |  uri: ${cacheDir.toUri}
           |
           |projects:
           |  lib:
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |  app:
           |    dependsOn: lib
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |""".stripMargin
      )
      ws.file("lib/src/scala/Lib.scala", "object Lib { val v = 1 }")
      ws.file("app/src/scala/App.scala", "object App { def main(args: Array[String]): Unit = println(Lib.v) }")

      git(ws.root, "init")
      val commit1 = commitAll(ws.root, "base")

      val (started, _, _) = ws.start()
      val lib = model.CrossProjectName(model.ProjectName("lib"), None)
      val app = model.CrossProjectName(model.ProjectName("app"), None)
      ws.compileAll()

      // Push both under commit1's digest.
      RemoteCache.Push(projects = Array.empty, force = false, allowUnsafeSeeded = false).run(started).fold(e => fail(s"push failed: ${e.getMessage}"), identity)

      // Move `lib` forward. `app` never touches its own source — but depends on `lib`, so `app`'s digest moves too.
      ws.file("lib/src/scala/Lib.scala", "object Lib { val v = 2 }")
      commitAll(ws.root, "lib v2")

      val libPaths = started.projectPaths(lib)
      val appPaths = started.projectPaths(app)
      FileUtils.deleteDirectory(libPaths.targetDir)
      FileUtils.deleteDirectory(appPaths.targetDir)

      // Exact digest misses for both (neither was ever pushed under its post-v2 digest). --unsafe-seed-ref should
      // find commit1's entry for each and seed from it instead.
      RemoteCache
        .Pull(projects = Array.empty, unsafeSeedRef = Some(commit1))
        .run(started)
        .fold(e => fail(s"seeded pull failed: ${e.getMessage}"), identity)

      assert(Files.isDirectory(libPaths.classes) && Files.list(libPaths.classes).findAny().isPresent, "lib should have been seeded")
      assert(Files.isDirectory(appPaths.classes) && Files.list(appPaths.classes).findAny().isPresent, "app should have been seeded")

      // D3: the old, separate `.zinc/unsafe-seed` marker is superseded by `.zinc/compiled-from` — `ProjectCompileState.CompiledFrom.UnsafeSeed` is the
      // same information, folded into the one record `Push` actually reads.
      def unsafeSeedCommit(paths: ProjectPaths): Option[String] =
        bleep.analysis.ProjectCompileState.readCompiledFrom(paths.targetDir) match {
          case bleep.analysis.ProjectCompileState.CompiledFrom.UnsafeSeed(commit, _) => Some(commit)
          case _                                                                     => None
        }
      assert(unsafeSeedCommit(libPaths).contains(commit1), "lib should be recorded as compiled from the unsafe seed")
      assert(unsafeSeedCommit(appPaths).contains(commit1), "app should be recorded as compiled from the unsafe seed")

      // Freshly seeded, never verified against the real current sources: push refuses both without --allow-unsafe-seeded.
      val refusedBeforeCompile = RemoteCache.Push(projects = Array.empty, force = false, allowUnsafeSeeded = false).run(started)
      assert(refusedBeforeCompile.isLeft, "push must refuse projects whose compiled state came from an unsafe seed, never yet verified")
      refusedBeforeCompile.left.foreach(e => assert(e.getMessage.contains("unsafe seed"), s"refusal should name the reason: ${e.getMessage}"))

      // A real compile against the current sources verifies both: lib recompiles for real (its own source changed since the seed), app is a genuine Zinc
      // no-op (its own source and lib's public API are both unchanged) — but either way the compile handler re-derives each project's CURRENT digest and
      // records it as `Verified`, clearing the unsafe-seed status without needing `bleep clean` at all.
      ws.compileAll()
      bleep.analysis.ProjectCompileState.read(started, lib) match {
        case bleep.analysis.ProjectCompileState.Compiled(_, _, bleep.analysis.ProjectCompileState.CompiledFrom.Verified(_)) => succeed
        case other => fail(s"expected lib to read Verified(_) after a real compile, got $other")
      }
      bleep.analysis.ProjectCompileState.read(started, app) match {
        case bleep.analysis.ProjectCompileState.Compiled(_, _, bleep.analysis.ProjectCompileState.CompiledFrom.Verified(_)) => succeed
        case other => fail(s"expected app to read Verified(_) after a real compile, got $other")
      }

      // Push now succeeds without --allow-unsafe-seeded: the compile that followed the seed proved the result against real current inputs.
      RemoteCache
        .Push(projects = Array.empty, force = false, allowUnsafeSeeded = false)
        .run(started)
        .fold(e => fail(s"push should have succeeded once verified by a real compile: ${e.getMessage}"), identity)

      succeed
    } finally FileUtils.deleteDirectory(cacheDir)
  }

  /** Regression test for a real bug found while measuring this feature: the test above never actually crosses an absolute workspace path (`ws.root` is the same
    * directory throughout), so it would pass even with the bug present. This one pushes from workspace A and seeds into an entirely separate workspace B — the
    * actual scenario the feature exists for (CI, a sibling worktree, another machine) — and asserts Zinc's *real* incremental verdict
    * (`BuildSummary.upToDateProjects`, not just "compile succeeded") on the unaffected project.
    */
  integrationTest("local dir cache: --unsafe-seed-ref across two real workspaces lets Zinc no-op the unaffected project") { wsA =>
    val cacheDir = Files.createTempDirectory("bleep-cross-workspace-cache-")
    val wsB = new Workspace("cross-workspace-seed-B", prelude, snippetsRoot, userPaths, logger0, ec, lazyBleepBuild, testConfig)
    try {
      val yaml =
        s"""remote-cache:
           |  uri: ${cacheDir.toUri}
           |
           |projects:
           |  lib:
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |  app:
           |    dependsOn: lib
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |""".stripMargin
      val lib = model.CrossProjectName(model.ProjectName("lib"), None)
      val app = model.CrossProjectName(model.ProjectName("app"), None)

      // Workspace A: compile the baseline and push it.
      wsA.yaml(yaml)
      wsA.file("lib/src/scala/Lib.scala", "object Lib { val v = 1 }")
      wsA.file("app/src/scala/App.scala", "object App { def main(args: Array[String]): Unit = println(Lib.v) }")
      val (startedA, commandsA, _) = wsA.start()
      commandsA.compile(List(lib, app))
      RemoteCache
        .Push(projects = Array.empty, force = false, allowUnsafeSeeded = false)
        .run(startedA)
        .fold(e => fail(s"push failed: ${e.getMessage}"), identity)

      // Workspace B: a different absolute path, never compiled anything of its own. Same baseline content, so its digest-at-the-baseline-commit matches
      // what A pushed, then the "PR": lib moves on, app's own source does not.
      wsB.yaml(yaml)
      wsB.file("lib/src/scala/Lib.scala", "object Lib { val v = 1 }")
      wsB.file("app/src/scala/App.scala", "object App { def main(args: Array[String]): Unit = println(Lib.v) }")
      git(wsB.root, "init")
      val baseline = commitAll(wsB.root, "baseline")
      wsB.file("lib/src/scala/Lib.scala", "object Lib { val v = 2 }")
      commitAll(wsB.root, "lib v2")

      val (startedB, commandsB, _) = wsB.start()
      val libPathsB = startedB.projectPaths(lib)
      assert(!Files.isDirectory(libPathsB.classes) || !Files.list(libPathsB.classes).findAny().isPresent, "workspace B must start genuinely cold")

      RemoteCache
        .Pull(projects = Array.empty, unsafeSeedRef = Some(baseline))
        .run(startedB)
        .fold(e => fail(s"seeded pull failed: ${e.getMessage}"), identity)

      val summary = commandsB.compile(List(lib, app))
      assert(!summary.upToDateProjects.contains(lib), s"lib's own source changed, it must actually recompile: upToDate=${summary.upToDateProjects}")
      assert(
        summary.upToDateProjects.contains(app),
        s"app's own source and lib's public API are both unchanged — Zinc should no-op it. If this fails, the seeded analysis's MiniSetup " +
          s"(e.g. -sourceroot) is carrying workspace A's absolute path into workspace B's equivalence check again. upToDate=${summary.upToDateProjects}"
      )

      succeed
    } finally {
      wsB.cleanup()
      FileUtils.deleteDirectory(cacheDir)
    }
  }

  /** Regression test for a real bug found by adversarially corrupting a pushed cache entry: `TarGz.unpack`'s end-of-archive detection used to treat a SHORT
    * read the exact same way as the real POSIX two-zero-block terminator — stopping immediately, without ever reading the rest of the gzip stream. That meant
    * `GZIPInputStream` never reached its own end-of-stream state, so its CRC32+ISIZE trailer (covering every byte of the whole decompressed payload, every tar
    * header included, not just file content) was never validated. A corrupted archive that still looked structurally plausible past that point unpacked without
    * complaint — `pull` logged a normal hit, exit 0, while silently serving wrong or missing files. Reproduced empirically (a sweep of single-bit flips across
    * a real pushed archive, not kept as a test — too slow and non-deterministic to run routinely) before this fix: some flips threw, some were harmless, and a
    * real, non-trivial fraction were silently served wrong or silently dropped — zero of either after the fix, across the same sweep. This test pins the fix
    * with one deterministic flip directly in the content region, so it exercises exactly the case that used to pass silently.
    */
  integrationTest("local dir cache: a corrupted cache entry makes pull fail loudly instead of silently serving (or dropping) wrong bytes") { ws =>
    val cacheDir = Files.createTempDirectory("bleep-local-cache-corrupt-")
    try {
      ws.yaml(
        s"""remote-cache:
           |  uri: ${cacheDir.toUri}
           |
           |projects:
           |  greeter:
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |""".stripMargin
      )
      ws.file(
        "greeter/src/scala/com/test/Greeter.scala",
        """package com.test
          |object Greeter { def hello: String = "hi" }
          |""".stripMargin
      )

      val (started, _, _) = ws.start()
      val greeter = model.CrossProjectName(model.ProjectName("greeter"), None)
      ws.compileAll()

      val projectPaths = started.projectPaths(greeter)
      val classFile = projectPaths.classes.resolve("com/test/Greeter.class")

      RemoteCache.Push(projects = Array.empty, force = false, allowUnsafeSeeded = false).run(started).fold(e => fail(s"push failed: ${e.getMessage}"), identity)

      val cached = listRelativeFiles(cacheDir)
      assert(cached.size == 1, s"expected exactly 1 cached object, got $cached")
      val entryPath = cacheDir.resolve(cached.head)

      // Flip one bit well past the first entry's 512-byte tar header, inside real file content — the exact region that used to be trusted unconditionally
      // once the (buggy) end-of-archive check had already run past it.
      val bytes = Files.readAllBytes(entryPath)
      val flipAt = 600.min(bytes.length - 1)
      bytes(flipAt) = (bytes(flipAt) ^ 0x01).toByte
      Files.write(entryPath, bytes): Unit

      FileUtils.deleteDirectory(projectPaths.targetDir)
      assert(!Files.exists(classFile), "wipe should have removed local classes")

      // The per-project pull work runs inside an ExecutorService task (RemoteCache.Pull.run), so a thrown exception surfaces wrapped in an
      // ExecutionException when `futures.forEach { f => f.get() }` reports it — same shape as the pre-existing "file vanished mid-digest-walk" throw
      // right next to this code, not a clean Left(_). Matches this codebase's own established idiom for asserting on it (see e.g. KspBasicIT).
      val ex = intercept[Throwable](RemoteCache.Pull(projects = Array.empty, unsafeSeedRef = None).run(started))
      val msg = Option(ex.getMessage).getOrElse("") + Option(ex.getCause).map(_.getMessage).getOrElse("")
      assert(msg.toLowerCase.contains("corrupt"), s"failure should name the reason: $msg")

      // The whole point: no half-written, wrong, or misplaced files land locally just because the archive was corrupt.
      assert(!Files.exists(classFile), "a failed pull must not have written anything, correct or not, under the expected path")
      assert(!Files.isDirectory(projectPaths.classes) || !Files.list(projectPaths.classes).findAny().isPresent, "a failed pull must leave classes/ empty")
      succeed
    } finally FileUtils.deleteDirectory(cacheDir)
  }
}
