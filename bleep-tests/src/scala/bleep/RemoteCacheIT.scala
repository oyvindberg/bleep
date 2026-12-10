package bleep

import bleep.analysis.NoopManifestStore
import bleep.commands.RemoteCache
import bleep.internal.FileUtils

import java.nio.file.{Files, Path}
import scala.jdk.StreamConverters.*

class RemoteCacheIT extends IntegrationTestHarness {

  /** S3 client picks credentials up from `Started.config.remoteCacheCredentials` (or env vars). The local `S3LikeServer` ignores AWS SigV4 entirely, so any
    * non-empty pair works; the value is exercised through the real codepath that builds the Authorization header so cred-plumbing regressions still surface.
    *
    * Reconstructed in full because the harness exposes `testConfig` as a `val` — `super.testConfig` is not a legal Scala expression.
    */
  override val testConfig: model.BleepConfig = model.BleepConfig(
    compileServerMode = Some(model.CompileServerMode.NewEachInvocation),
    authentications = None,
    logTiming = None,
    bspServerConfig = Some(model.BspServerConfig.default.copy(testRunnerHeap = Some("512m"))),
    remoteCacheCredentials = Some(model.RemoteCacheCredentials(accessKeyId = "test-access-key", secretAccessKey = "test-secret-key"))
  )

  /** Read every file under `dir`, returning relative paths sorted. Mirrors HttpMavenRepoServer.storedFiles for archive contents. */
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

  integrationTest("remote cache: push uploads archive without noop-manifest; pull restores classes and the next compile is real, not a shortcut (D8)") { ws =>
    S3LikeServer.withServer("test-bucket") { server =>
      ws.yaml(
        s"""remote-cache:
           |  uri: ${server.baseUri}/cache-prefix
           |  region: us-east-1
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

      // Sanity: compile produced what we expect to ship + a per-machine manifest we expect to NOT ship.
      assert(Files.exists(classFile), s"compile should have produced $classFile")
      assert(Files.exists(analysisFile), s"compile should have produced $analysisFile")
      if (NoopManifestStore.ctimeAvailable)
        assert(Files.exists(noopManifest), s"compile should have produced $noopManifest on macOS/Linux")

      // === PUSH ===
      RemoteCache.Push(projects = Array.empty, force = false, allowUnsafeSeeded = false).run(started).fold(e => fail(s"push failed: ${e.getMessage}"), identity)

      // Server should have exactly one object: <prefix>/<project>/<digest>.tar.gz.
      assert(server.size == 1, s"expected 1 cached object, got ${server.keys}")
      val cacheKey = server.keys.head
      assert(cacheKey.startsWith("cache-prefix/v2/greeter/"), s"unexpected cache key: $cacheKey")
      assert(cacheKey.endsWith(".tar.gz"), s"unexpected cache key extension: $cacheKey")

      // Inspect archive contents: classes + analysis must be present, noop-manifest.bin must NOT be. Stored bytes are checksum-prefixed
      // (CacheStore.putObject/getObject) — strip that layer before handing the rest to TarGz, same as a real getObject call would.
      val uploaded = server.get(cacheKey).getOrElse(fail(s"object missing for $cacheKey"))
      val unpackDir = Files.createTempDirectory("bleep-cache-inspect-")
      try {
        TarGz.unpack(CacheStore.unwrapChecksum(cacheKey, uploaded), unpackDir)
        val archived = listRelativeFiles(unpackDir)
        assert(archived.exists(_.endsWith("Greeter.class")), s"archive missing classes: $archived")
        assert(archived.exists(_ == ".zinc/analysis.zip"), s"archive missing analysis: $archived")
        assert(!archived.exists(_.endsWith("noop-manifest.bin")), s"noop-manifest.bin must not be shipped, got $archived")
      } finally FileUtils.deleteDirectory(unpackDir)

      // === WIPE LOCAL ===
      FileUtils.deleteDirectory(projectPaths.targetDir)
      assert(!Files.exists(classFile), "wipe should have removed local classes")
      assert(!Files.exists(analysisFile), "wipe should have removed local analysis")

      // === PULL ===
      RemoteCache.Pull(projects = Array.empty, unsafeSeedRef = None).run(started).fold(e => fail(s"pull failed: ${e.getMessage}"), identity)

      // Classes + analysis restored. D8: pull no longer regenerates the noop manifest at all — that mechanism (RemoteCache.regenerateManifest) is deleted
      // outright, so the first compile after a pull always runs a real Zinc check instead of a specialized fast-path shortcut.
      assert(Files.exists(classFile), s"pull should have restored $classFile")
      assert(Files.exists(analysisFile), s"pull should have restored $analysisFile")
      if (NoopManifestStore.ctimeAvailable)
        assert(!Files.exists(noopManifest), s"pull must NOT regenerate $noopManifest — that shortcut is deleted (D8)")

      // The compiled-from record now proves what classes were pulled from, immediately — no compile needed to establish that.
      bleep.analysis.ProjectCompileState.read(started, greeter) match {
        case bleep.analysis.ProjectCompileState.Compiled(_, _, bleep.analysis.ProjectCompileState.CompiledFrom.Verified(_)) => succeed
        case other => fail(s"expected Compiled(..., Verified(_)) right after a pull hit, got $other")
      }

      // The next compile must be real (self-heal — same trade already accepted for copy-state in #732), and must write a fresh manifest of its own.
      commands.compile(List(greeter)).discard()
      if (NoopManifestStore.ctimeAvailable) {
        assert(Files.exists(noopManifest), s"the real compile that follows a pull should have written $noopManifest itself")
        val loaded = NoopManifestStore.load(analysisFile).getOrElse(fail("the freshly written manifest must load"))
        assert(loaded.cachedResult.outputDir == projectPaths.classes, s"manifest outputDir wrong: ${loaded.cachedResult.outputDir}")
        assert(loaded.cachedResult.classFiles.exists(_.endsWith("Greeter.class")), s"manifest classFiles missing Greeter: ${loaded.cachedResult.classFiles}")
      }
      succeed
    }
  }

  integrationTest("remote cache: pull skips when classes already present locally") { ws =>
    S3LikeServer.withServer("test-bucket") { server =>
      ws.yaml(
        s"""remote-cache:
             |  uri: ${server.baseUri}/cache-prefix
             |  region: us-east-1
             |
             |projects:
             |  hello:
             |    platform:
             |      name: jvm
             |    scala:
             |      version: 3.3.3
             |""".stripMargin
      )
      ws.file(
        "hello/src/scala/Hello.scala",
        """object Hello { def main(args: Array[String]): Unit = println("hi") }
            |""".stripMargin
      )

      val (started, _, _) = ws.start()
      ws.compileAll()

      // Nothing has been pushed; pull should be a no-op (classes already exist locally).
      RemoteCache.Pull(projects = Array.empty, unsafeSeedRef = None).run(started).fold(e => fail(s"pull failed: ${e.getMessage}"), identity)
      assert(server.size == 0, "no pull traffic should have hit the server when classes are present")
      succeed
    }
  }

  integrationTest("remote cache: push of an already-cached digest is skipped (without --force)") { ws =>
    S3LikeServer.withServer("test-bucket") { server =>
      ws.yaml(
        s"""remote-cache:
             |  uri: ${server.baseUri}/cache-prefix
             |  region: us-east-1
             |
             |projects:
             |  echo:
             |    platform:
             |      name: jvm
             |    scala:
             |      version: 3.3.3
             |""".stripMargin
      )
      ws.file("echo/src/scala/Echo.scala", "object Echo")

      val (started, _, _) = ws.start()
      ws.compileAll()

      // First push uploads.
      RemoteCache
        .Push(projects = Array.empty, force = false, allowUnsafeSeeded = false)
        .run(started)
        .fold(e => fail(s"first push failed: ${e.getMessage}"), identity)
      assert(server.size == 1, s"expected 1 object after first push, got ${server.keys}")
      val firstKeys = server.keys

      // Second push without --force: head returns 200, push skips.
      RemoteCache
        .Push(projects = Array.empty, force = false, allowUnsafeSeeded = false)
        .run(started)
        .fold(e => fail(s"second push failed: ${e.getMessage}"), identity)
      assert(server.keys == firstKeys, "second push should not have written a new key")
      succeed
    }
  }

  // Regression test for #719: a `+` in a project name ended up as a literal `+` in the S3 object-key path, which signed correctly (java.net.URI leaves `+`
  // unescaped, and the client both signs and sends that same unescaped path) but AWS's own SigV4 canonicalization of the path it received did not agree,
  // so the real service rejected the PUT with `SignatureDoesNotMatch`. S3LikeServer doesn't verify signatures, so it can't reproduce the 403 itself — but it
  // can and does verify the one thing under bleep's control: that `S3Client` puts `%2B` on the wire, never a raw `+`, and that the same encoded path is used
  // consistently across PUT, HEAD and GET so a decoded round-trip (push, push again, pull into a clean checkout) behaves exactly as it would without the `+`.
  integrationTest("remote cache: project name containing '+' round-trips through correctly percent-encoded S3 keys") { ws =>
    S3LikeServer.withServer("test-bucket") { server =>
      ws.yaml(
        s"""remote-cache:
           |  uri: ${server.baseUri}/cache-prefix
           |  region: us-east-1
           |
           |projects:
           |  probe+test:
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |""".stripMargin
      )
      ws.file("probe+test/src/scala/Probe.scala", "object Probe")

      val (started, _, _) = ws.start()
      val probe = model.CrossProjectName(model.ProjectName("probe+test"), None)
      ws.compileAll()

      val projectPaths = started.projectPaths(probe)
      val classFile = projectPaths.classes.resolve("Probe.class")
      assert(Files.exists(classFile), s"compile should have produced $classFile")

      // === FIRST PUSH (PUT) ===
      RemoteCache.Push(projects = Array.empty, force = false, allowUnsafeSeeded = false).run(started).fold(e => fail(s"push failed: ${e.getMessage}"), identity)
      assert(server.size == 1, s"expected 1 cached object, got ${server.keys}")

      val cacheKey = server.keys.head
      assert(cacheKey.startsWith("cache-prefix/v2/probe+test/"), s"stored key should contain the decoded literal '+', got: $cacheKey")

      // The wire path must carry the project name's '+' as '%2B', never as a raw '+' — that's the actual bug: a raw '+' signs consistently with itself
      // locally, but not with AWS S3's own canonicalization of what it received.
      val putPaths = server.rawPaths
      assert(putPaths.nonEmpty, "expected at least one request")
      assert(putPaths.forall(p => !p.contains("probe+test")), s"raw wire path must not contain a literal '+' in the project name, got: $putPaths")
      assert(putPaths.exists(_.contains("probe%2Btest")), s"raw wire path must contain the project name's '+' as '%2B', got: $putPaths")

      // === SECOND PUSH: must HEAD the same encoded key and find it already cached, not re-PUT ===
      RemoteCache
        .Push(projects = Array.empty, force = false, allowUnsafeSeeded = false)
        .run(started)
        .fold(e => fail(s"second push failed: ${e.getMessage}"), identity)
      assert(server.keys == List(cacheKey), s"second push should not have written a new key, got ${server.keys}")

      // === WIPE LOCAL (simulate a clean checkout) ===
      val originalBytes = Files.readAllBytes(classFile)
      FileUtils.deleteDirectory(projectPaths.targetDir)
      assert(!Files.exists(classFile), "wipe should have removed local classes")

      // === PULL (HEAD + GET) ===
      RemoteCache.Pull(projects = Array.empty, unsafeSeedRef = None).run(started).fold(e => fail(s"pull failed: ${e.getMessage}"), identity)
      assert(Files.exists(classFile), s"pull should have restored $classFile")

      // Restored bytes must match what the compiler produced originally — not merely "a file exists at that path".
      val restored = Files.readAllBytes(classFile)
      assert(restored.sameElements(originalBytes), "restored class file bytes must match the originally compiled bytes")
      succeed
    }
  }

  // #730 bug 2, pull side: before `ProjectCompileState` existed, a source-less project's `classes/` directory is permanently empty, so the old
  // "does `classes/` have any file in it" idiom always decided such a project was "not compiled" and queried the cache backend on every single pull —
  // forever, for a project that can never produce a hit. Counted here the same way the '+' test above counts raw wire paths: a source-less project must
  // never appear in any request at all, not merely "miss cheaply".
  integrationTest("remote cache: a source-less project is never queried against the cache backend at all") { ws =>
    S3LikeServer.withServer("test-bucket") { server =>
      ws.yaml(
        s"""remote-cache:
           |  uri: ${server.baseUri}/cache-prefix
           |  region: us-east-1
           |
           |projects:
           |  nosources:
           |    platform:
           |      name: jvm
           |  withsource:
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |""".stripMargin
      )
      ws.file("withsource/src/scala/Hello.scala", "object Hello")

      val (started, _, _) = ws.start()
      val nosources = model.CrossProjectName(model.ProjectName("nosources"), None)
      val withsource = model.CrossProjectName(model.ProjectName("withsource"), None)
      // Deliberately never compiled: `withsource` must read as `NotCompiled` (not `NoSources`), so pull actually has to query the cache backend for it —
      // the sanity half of this test, proving the assertion below isn't vacuously true because nothing ever queries the cache at all.

      RemoteCache.Pull(projects = Array.empty, unsafeSeedRef = None).run(started).fold(e => fail(s"pull failed: ${e.getMessage}"), identity)
      assert(
        !server.rawPaths.exists(_.contains(nosources.fileSafeValue)),
        s"a source-less project must never be queried against the remote cache, got ${server.rawPaths}"
      )
      assert(server.rawPaths.exists(_.contains(withsource.fileSafeValue)), s"sanity: a project with sources should have been queried, got ${server.rawPaths}")

      RemoteCache.Push(projects = Array.empty, force = false, allowUnsafeSeeded = false).run(started).fold(e => fail(s"push failed: ${e.getMessage}"), identity)
      assert(
        !server.rawPaths.exists(_.contains(nosources.fileSafeValue)),
        s"a source-less project must never be queried against the remote cache on push either, got ${server.rawPaths}"
      )
      succeed
    }
  }

  // An annotation-processor project (lombok, via `scanForAnnotationProcessors`) must noop correctly on the first real compile after a pull — D8 means that
  // compile is always a genuine Zinc incremental check, never the deleted fast-path shortcut, and this exercises that the AP-specific wrinkles (processor
  // path, auto-discovery) don't break that real check.
  integrationTest("remote cache: an annotation-processor project noops correctly on the first real compile after a pull") { ws =>
    S3LikeServer.withServer("test-bucket") { server =>
      ws.yaml(
        s"""remote-cache:
           |  uri: ${server.baseUri}/cache-prefix
           |  region: us-east-1
           |
           |projects:
           |  apone:
           |    dependencies: org.projectlombok:lombok:1.18.46
           |    source-layout: java
           |    platform:
           |      name: jvm
           |    java:
           |      scanForAnnotationProcessors: true
           |""".stripMargin
      )
      ws.file(
        "apone/src/java/test/Person.java",
        """package test;
          |@lombok.Getter
          |public class Person {
          |    private String name = "a";
          |    public static String nameOf(Person p) { return p.getName(); }
          |}""".stripMargin
      )

      val (started, commands, _) = ws.start()
      val apone = model.CrossProjectName(model.ProjectName("apone"), None)
      ws.compileAll()

      val projectPaths = started.projectPaths(apone)
      val classFile = projectPaths.classes.resolve("test/Person.class")
      assert(Files.exists(classFile), s"compile should have produced $classFile")

      RemoteCache.Push(projects = Array.empty, force = false, allowUnsafeSeeded = false).run(started).fold(e => fail(s"push failed: ${e.getMessage}"), identity)

      FileUtils.deleteDirectory(projectPaths.targetDir)
      assert(!Files.exists(classFile), "wipe should have removed local classes")

      RemoteCache.Pull(projects = Array.empty, unsafeSeedRef = None).run(started).fold(e => fail(s"pull failed: ${e.getMessage}"), identity)
      assert(Files.exists(classFile), s"pull should have restored $classFile")

      val summary = commands.compile(List(apone))
      assert(
        summary.upToDateProjects.contains(apone),
        s"the AP project's own source and inputs are unchanged after the pull — Zinc should noop it for real. upToDate=${summary.upToDateProjects}"
      )
      succeed
    }
  }

  // A chain (a <- b <- c) plus a wider, mutually-independent fan-out: stresses the thread-pool interleaving that #730 bug 1 lived in (regenerateManifest's
  // now-deleted wrong lock-free ordering and wrong direct-vs-transitive dependency set) — there is nothing left of that mechanism to get wrong, but this
  // still proves push/pull handle many projects, with and without a dependency chain between them, correctly under `Parallelism` concurrency.
  integrationTest("remote cache: a dependency chain plus a wide fan-out all push and pull correctly under concurrency") { ws =>
    S3LikeServer.withServer("test-bucket") { server =>
      val fanOutCount = 24 // > Parallelism (16), so the thread pool must actually queue and reuse workers.
      val fanOutProjects = (0 until fanOutCount).map(i => s"fan$i")
      val fanOutYaml = fanOutProjects
        .map(name => s"""  $name:
                         |    platform:
                         |      name: jvm
                         |    scala:
                         |      version: 3.3.3
                         |""".stripMargin)
        .mkString

      ws.yaml(
        s"""remote-cache:
           |  uri: ${server.baseUri}/cache-prefix
           |  region: us-east-1
           |
           |projects:
           |  a:
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |  b:
           |    dependsOn: a
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |  c:
           |    dependsOn: b
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |$fanOutYaml""".stripMargin
      )
      ws.file("a/src/scala/A.scala", "object A { val v = 1 }")
      ws.file("b/src/scala/B.scala", "object B { val v = A.v + 1 }")
      ws.file("c/src/scala/C.scala", "object C { val v = B.v + 1 }")
      fanOutProjects.foreach(name => ws.file(s"$name/src/scala/${name.capitalize}.scala", s"object ${name.capitalize} { val v = 1 }"))

      val (started, _, _) = ws.start()
      val allNames = (Seq("a", "b", "c") ++ fanOutProjects).map(n => model.CrossProjectName(model.ProjectName(n), None))
      ws.compileAll()

      allNames.foreach { name =>
        val classes = started.projectPaths(name).classes
        assert(Files.isDirectory(classes) && Files.list(classes).findAny().isPresent, s"${name.value} should have compiled classes")
      }

      RemoteCache.Push(projects = Array.empty, force = false, allowUnsafeSeeded = false).run(started).fold(e => fail(s"push failed: ${e.getMessage}"), identity)
      assert(server.size == allNames.size, s"expected ${allNames.size} cached objects (one per project), got ${server.keys.size}: ${server.keys}")

      allNames.foreach(name => FileUtils.deleteDirectory(started.projectPaths(name).targetDir))
      allNames.foreach(name => assert(!Files.isDirectory(started.projectPaths(name).classes), s"${name.value} should have been wiped"))

      RemoteCache.Pull(projects = Array.empty, unsafeSeedRef = None).run(started).fold(e => fail(s"pull failed: ${e.getMessage}"), identity)

      allNames.foreach { name =>
        val classes = started.projectPaths(name).classes
        assert(Files.isDirectory(classes) && Files.list(classes).findAny().isPresent, s"${name.value} should have been restored by the pull")
      }
      succeed
    }
  }

  // D3, write side: once a project's own source changes without a recompile in between, its recorded `.zinc/compiled-from` digest no longer matches what
  // push is about to publish under — push must refuse rather than ship classes that don't actually correspond to the digest key they'd be cached under.
  integrationTest("remote cache: push refuses a project compiled, then edited, then never recompiled") { ws =>
    S3LikeServer.withServer("test-bucket") { server =>
      ws.yaml(
        s"""remote-cache:
           |  uri: ${server.baseUri}/cache-prefix
           |  region: us-east-1
           |
           |projects:
           |  edited:
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |""".stripMargin
      )
      ws.file("edited/src/scala/Edited.scala", "object Edited { val v = 1 }")

      val (started, _, _) = ws.start()
      ws.compileAll()

      // Edit the source WITHOUT recompiling: `classes/`/`.zinc/compiled-from` on disk still describe the pre-edit content.
      ws.file("edited/src/scala/Edited.scala", "object Edited { val v = 2 }")

      val refused = RemoteCache.Push(projects = Array.empty, force = false, allowUnsafeSeeded = false).run(started)
      assert(refused.isLeft, "push must refuse a project whose recorded digest no longer matches its current inputs")
      refused.left.foreach(e => assert(e.getMessage.contains("never recompiled"), s"refusal should name the reason: ${e.getMessage}"))
      assert(server.size == 0, "nothing should have been uploaded")

      // --allow-unsafe-seeded is the one override, not just for the seed case it was originally named for.
      RemoteCache
        .Push(projects = Array.empty, force = false, allowUnsafeSeeded = true)
        .run(started)
        .fold(e => fail(s"push with --allow-unsafe-seeded should have succeeded: ${e.getMessage}"), identity)
      assert(server.size == 1, "push with --allow-unsafe-seeded should have uploaded the (unverified) classes")
      succeed
    }
  }

  // D3, read side: local `classes/`/`.zinc/` can be stale relative to the CURRENT digest (compiled at digest A, then the source was edited back and forth
  // without ever recompiling in between) — pull must not trust that local state just because it's non-empty; it must fall through to the real cache check
  // for the current digest and, on a hit, replace the stale local files rather than leaving them in place.
  integrationTest("remote cache: pull replaces stale local classes when local state doesn't match the current digest") { ws =>
    S3LikeServer.withServer("test-bucket") { server =>
      ws.yaml(
        s"""remote-cache:
           |  uri: ${server.baseUri}/cache-prefix
           |  region: us-east-1
           |
           |projects:
           |  stale:
           |    platform:
           |      name: jvm
           |    scala:
           |      version: 3.3.3
           |""".stripMargin
      )
      val v1 = "object Stale { val v = 1 }"
      val v2 = "object Stale { val v = 2 }"
      ws.file("stale/src/scala/Stale.scala", v1)

      val (started, commands, _) = ws.start()
      val stale = model.CrossProjectName(model.ProjectName("stale"), None)
      val projectPaths = started.projectPaths(stale)
      val classFile = projectPaths.classes.resolve("Stale.class")

      // Compile + push v1.
      commands.compile(List(stale)).discard()
      val v1Bytes = Files.readAllBytes(classFile)
      RemoteCache
        .Push(projects = Array.empty, force = false, allowUnsafeSeeded = false)
        .run(started)
        .fold(e => fail(s"push v1 failed: ${e.getMessage}"), identity)

      // Edit to v2, compile + push for real — a genuine second digest, genuinely cached.
      ws.file("stale/src/scala/Stale.scala", v2)
      commands.compile(List(stale)).discard()
      val v2Bytes = Files.readAllBytes(classFile)
      assert(!v2Bytes.sameElements(v1Bytes), "sanity: v1 and v2 must compile to different bytes")
      RemoteCache
        .Push(projects = Array.empty, force = false, allowUnsafeSeeded = false)
        .run(started)
        .fold(e => fail(s"push v2 failed: ${e.getMessage}"), identity)
      assert(server.size == 2, s"expected 2 cached digests (v1 and v2), got ${server.keys}")

      // Edit BACK to v1's exact content, WITHOUT recompiling: local classes/.zinc are still v2's, but the current digest is v1's again.
      ws.file("stale/src/scala/Stale.scala", v1)

      RemoteCache.Pull(projects = Array.empty, unsafeSeedRef = None).run(started).fold(e => fail(s"pull failed: ${e.getMessage}"), identity)

      val restored = Files.readAllBytes(classFile)
      assert(restored.sameElements(v1Bytes), "pull should have replaced the stale (v2) local classes with the current (v1) digest's cached classes")

      bleep.analysis.ProjectCompileState.read(started, stale) match {
        case bleep.analysis.ProjectCompileState.Compiled(_, _, bleep.analysis.ProjectCompileState.CompiledFrom.Verified(d)) =>
          assert(d.hex != "", "digest should be recorded")
        case other => fail(s"expected Compiled(..., Verified(_)) after the replacing pull, got $other")
      }
      succeed
    }
  }
}
