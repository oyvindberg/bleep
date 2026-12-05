package bleep.bsp

import bleep.ProjectLock
import bleep.bsp.protocol.{BleepServerAdmin, CopyStateResponse}
import bleep.model
import cats.effect.unsafe.implicits.global
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import ryddig.{LogPatterns, Loggers}

import java.io.{InputStream, OutputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.atomic.AtomicBoolean

/** bleep/copyState, driven the way a real client drives it: raw JSON-RPC with no BSP handshake, against real directories on the real filesystem.
  *
  * The filesystem part is the point: the clone transport differs per OS (clonefile on macOS, reflink on Linux, a JVM copy elsewhere), so this suite running in
  * CI on all three platforms is what proves each lane actually clones bytes. The lock test proves the other half of the contract — state is never copied out of
  * a project some client is compiling.
  */
class CopyStateEndpointTest extends AnyFunSuite with Matchers {

  /** An in-memory pipe with none of `java.io.Piped*`'s thread-liveness checks. Requests here are dispatched on background fibers, so responses arrive from
    * short-lived cats-effect threads — exactly the situation where PipedInputStream throws spurious "Pipe broken" because the last writer thread has exited.
    */
  private final class InMemoryPipe {
    private val queue = new LinkedBlockingQueue[Integer]()
    private val Eof = Integer.valueOf(-1)
    val out: OutputStream = new OutputStream {
      override def write(b: Int): Unit = queue.put(b & 0xff)
      override def close(): Unit = queue.put(Eof)
    }
    val in: InputStream = new InputStream {
      override def read(): Int = {
        val v = queue.poll(30, java.util.concurrent.TimeUnit.SECONDS)
        if (v == null) throw new java.io.IOException("test pipe: no data within 30s")
        else if (v.intValue() < 0) { queue.put(Eof); -1 }
        else v.intValue()
      }
      override def read(bytes: Array[Byte], off: Int, len: Int): Int =
        if (len == 0) 0
        else {
          val first = read()
          if (first < 0) -1
          else {
            bytes(off) = first.toByte
            var n = 1
            var next = queue.poll()
            while (n < len && next != null)
              if (next.intValue() < 0) { queue.put(Eof); next = null }
              else {
                bytes(off + n) = next.byteValue()
                n += 1
                next = if (n < len) queue.poll() else null
              }
            n
          }
        }
    }
  }

  private class Fixture {
    // Zipped with a storing logger so this suite can assert on completion/failure logging (what a real
    // deploy would read off stderr, we instead read back in memory) without losing the normal stderr
    // output every other test here already relies on for debugging a failure.
    private val storingLogger = Loggers.storing()
    private val logger: ryddig.Logger = Loggers.stderr(LogPatterns.logFile).zipWith(storingLogger)

    /** Plain-text (ANSI stripped) rendering of every message logged during this fixture's lifetime, in order. */
    def loggedMessages: List[String] = storingLogger.underlying.toList.map(_.message.plainText)

    private val toServer = new InMemoryPipe
    private val toClient = new InMemoryPipe
    private val clientToServer = toServer.out
    private val serverInput = toServer.in
    private val serverToClient = toClient.out
    private val clientInput = toClient.in

    private val analysisCache = new bleep.analysis.AnalysisCache

    val daemonInfo: DaemonInfo = DaemonInfo(
      startedAtEpochMs = 1_700_000_000_000L,
      pid = 4242L,
      socketDir = Files.createTempDirectory("copy-state-socket"),
      bleepVersion = "1.2.3-test",
      bootedConfig = bleep.model.BspServerConfig.default,
      connectionRegistry = new ConnectionRegistry(() => System.currentTimeMillis()),
      requestDaemonShutdown = () => new AtomicBoolean(true).set(true)
    )

    private val server = new MultiWorkspaceBspServer(
      serverInput,
      serverToClient,
      logger,
      machine = bleep.MachineResources.forThisMachine(totalCpu = 4, logger = logger),
      heapMonitor = HeapMonitor.system,
      kspMutexes = new KspMutexes,
      buildCache = new BuildCache(4, analysisCache),
      analysisCache = analysisCache,
      daemonInfo = daemonInfo,
      connId = 17,
      configOverride = None
    )

    private val thread = new Thread(() => server.run(), "copy-state-endpoint-test-server")
    thread.setDaemon(true)
    thread.start()

    def shutdown(): Unit = {
      clientToServer.close()
      thread.join(10000)
    }

    def request(params: String): io.circe.Json = {
      val body = s"""{"jsonrpc":"2.0","id":1,"method":"${BleepServerAdmin.CopyStateMethod}","params":$params}"""
      val bytes = body.getBytes(StandardCharsets.UTF_8)
      clientToServer.write(s"Content-Length: ${bytes.length}\r\n\r\n".getBytes(StandardCharsets.UTF_8))
      clientToServer.write(bytes)
      clientToServer.flush()
      readMessage()
    }

    def copyState(from: Path, to: Path): io.circe.Json =
      request(s"""{"from":${quote(from)},"to":${quote(to)},"variant":"normal"}""")

    private def quote(p: Path): String = io.circe.Json.fromString(p.toString).noSpaces

    private def readMessage(): io.circe.Json = {
      // Content-Length counts BYTES; reading that many chars through a Reader hangs forever on any multi-byte character in the response
      def readLine(): String = {
        val sb = new StringBuilder
        var b = clientInput.read()
        while (b != -1 && b != '\n') {
          if (b != '\r') sb.append(b.toChar)
          b = clientInput.read()
        }
        sb.toString
      }

      var contentLength = -1
      var line = readLine()
      while (line.nonEmpty) {
        if (line.startsWith("Content-Length:")) contentLength = line.drop("Content-Length:".length).trim.toInt
        line = readLine()
      }
      if (contentLength < 0) fail("no Content-Length in response")

      val buf = new Array[Byte](contentLength)
      var read = 0
      while (read < contentLength) {
        val n = clientInput.read(buf, read, contentLength - read)
        if (n < 0) fail("stream closed mid-response")
        read += n
      }
      io.circe.parser.parse(new String(buf, 0, contentLength, StandardCharsets.UTF_8)).fold(err => fail(s"malformed response: $err"), identity)
    }
  }

  /** A workspace on disk with compiled-looking state for the given projects, without any build ever having run. */
  private def workspace(projects: String*): Path = {
    val dir = Files.createTempDirectory("copy-state-ws").toRealPath()
    Files.writeString(dir.resolve("bleep.yaml"), "$schema: fake\n")
    projects.foreach { name =>
      val crossName = model.CrossProjectName.fromString(name).getOrElse(fail(s"bad cross name in test: $name"))
      val paths = bleep.BuildPaths(dir, bleep.BuildLoader.find(dir), model.BuildVariant.Normal)
      val classes = paths.variantBuildDir(crossName).resolve("classes")
      Files.createDirectories(classes.resolve("com/example"))
      Files.write(classes.resolve("com/example/Main.class"), s"classbytes-$name".getBytes(StandardCharsets.UTF_8))
      val analysis = paths.zincAnalysisFile(crossName)
      Files.createDirectories(analysis.getParent)
      // Not a real zip — handleCopyState never parses this file's content (it isn't even a standard zip in
      // production either, see cloneProject's doc comment), it only clones the bytes, so a fixture using
      // arbitrary fake content here is faithful to what the handler actually does with it.
      Files.write(analysis, s"analysis-$name".getBytes(StandardCharsets.UTF_8))
      Files.write(analysis.getParent.resolve("noop-manifest.bin"), s"manifest-$name".getBytes(StandardCharsets.UTF_8))
      Files.createDirectories(analysis.getParent.resolve("cache"))
      Files.write(analysis.getParent.resolve("cache/junk.bin"), s"zinc-cache-$name".getBytes(StandardCharsets.UTF_8))
      // A real workspace always has one of these lying around after any compile — not a fixture quirk. Recognizable content so the test below can tell
      // "this is from's own stale lock file, cloned" apart from "this is a lock file copy-state itself took and released on the destination".
      Files.write(classes.getParent.resolve(".bleep-lock"), s"stale-lock-$name".getBytes(StandardCharsets.UTF_8))
      val generated = paths.generatedSourcesBaseDir(crossName).resolve("scripts")
      Files.createDirectories(generated)
      Files.write(generated.resolve("Gen.scala"), s"generated-$name".getBytes(StandardCharsets.UTF_8))
    }
    // workspace-level state: history transcripts describe THIS workspace's runs and must never seed a fork
    val history = bleep.BuildPaths(dir, bleep.BuildLoader.find(dir), model.BuildVariant.Normal).historyDir
    Files.createDirectories(history)
    Files.write(history.resolve("1.json"), "{}".getBytes(StandardCharsets.UTF_8))
    dir
  }

  private def freshWorkspace(): Path = {
    val dir = Files.createTempDirectory("copy-state-fresh").toRealPath()
    Files.writeString(dir.resolve("bleep.yaml"), "$schema: fake\n")
    dir
  }

  private def withServer(body: Fixture => Unit): Unit = {
    val f = new Fixture
    try body(f)
    finally f.shutdown()
  }

  private def result(json: io.circe.Json): CopyStateResponse =
    json.hcursor.downField("result").as[CopyStateResponse].fold(err => fail(s"expected a result, got: ${json.noSpaces} ($err)"), identity)

  private def errorMessage(json: io.circe.Json): String =
    json.hcursor.downField("error").downField("message").as[String].getOrElse(fail(s"expected an error, got: ${json.noSpaces}"))

  test("clones classes, analysis and generated sources; never the noop manifest or the lock file") {
    withServer { f =>
      val from = workspace("proj-a", "proj-b", "nested/main")
      val to = freshWorkspace()

      val response = result(f.copyState(from, to))
      response.projects shouldBe List("nested/main", "proj-a", "proj-b")

      val toPaths = bleep.BuildPaths(to, bleep.BuildLoader.find(to), model.BuildVariant.Normal)
      List("proj-a", "proj-b", "nested/main").foreach { name =>
        val crossName = model.CrossProjectName.fromString(name).get
        val classFile = toPaths.variantBuildDir(crossName).resolve("classes/com/example/Main.class")
        withClue(s"$name classes must be cloned byte-for-byte: ") {
          Files.readAllBytes(classFile) shouldBe s"classbytes-$name".getBytes(StandardCharsets.UTF_8)
        }
        Files.readAllBytes(toPaths.zincAnalysisFile(crossName)) shouldBe s"analysis-$name".getBytes(StandardCharsets.UTF_8)
        Files.readAllBytes(toPaths.generatedSourcesBaseDir(crossName).resolve("scripts/Gen.scala")) shouldBe s"generated-$name".getBytes(StandardCharsets.UTF_8)

        withClue("a copied noop manifest validates against the SOURCE workspace's absolute paths — a false noop pointing at the parent's classes: ") {
          Files.exists(toPaths.zincDir(crossName).resolve("noop-manifest.bin")) shouldBe false
        }
        withClue(
          "a lock file must never be CLONED from `from` — `to` legitimately ends up with its own, since copy-state now holds an exclusive lock on the " +
            "destination too (see MultiWorkspaceBspServer's destination-lock fix); what must never happen is that lock file being `from`'s stale one: "
        ) {
          val toLockFile = toPaths.variantBuildDir(crossName).resolve(".bleep-lock")
          if (Files.exists(toLockFile)) Files.readAllBytes(toLockFile) should not be s"stale-lock-$name".getBytes(StandardCharsets.UTF_8)
        }
        withClue("zinc's cache dir is per-workspace state and regenerates — sharing it is decided by StateSharing's allow-list, not a local deny-list: ") {
          Files.exists(toPaths.zincDir(crossName).resolve("cache")) shouldBe false
        }
      }
      withClue("history transcripts describe the SOURCE workspace's runs; a fork claiming them would be lying: ") {
        Files.exists(toPaths.historyDir) shouldBe false
      }
    }
  }

  test("waits for an in-flight compile of a source project instead of copying mid-write") {
    withServer { f =>
      val from = workspace("proj-a")
      val to = freshWorkspace()
      val fromPaths = bleep.BuildPaths(from, bleep.BuildLoader.find(from), model.BuildVariant.Normal)
      val crossName = model.CrossProjectName.fromString("proj-a").get

      // pose as a compile: hold the exclusive lock copy-state's shared acquisition must wait for
      val (_, release) = ProjectLock
        .acquire(
          project = crossName,
          outputDir = fromPaths.variantBuildDir(crossName).resolve("classes"),
          mode = ProjectLock.LockMode.Exclusive,
          timeout = scala.concurrent.duration.FiniteDuration(5, "seconds"),
          onContention = () => (),
          operation = "test: pose as a compile"
        )
        .allocated
        .unsafeRunSync()

      val done = new AtomicBoolean(false)
      val copyThread = new Thread(() => {
        result(f.copyState(from, to))
        done.set(true)
      })
      copyThread.start()

      Thread.sleep(500)
      withClue("copy-state must be blocked while the exclusive lock is held: ") {
        done.get() shouldBe false
      }

      release.unsafeRunSync()
      copyThread.join(30000)
      withClue("copy-state must complete once the lock is released: ") {
        done.get() shouldBe true
      }
    }
  }

  test("refuses a target that already has state") {
    withServer { f =>
      val from = workspace("proj-a")
      val to = workspace("proj-b")

      errorMessage(f.copyState(from, to)) should include("already has state")
    }
  }

  test("refuses a source with nothing to copy") {
    withServer { f =>
      errorMessage(f.copyState(freshWorkspace(), freshWorkspace())) should include("no compiled state")
    }
  }

  test("refuses from == to") {
    withServer { f =>
      val ws = workspace("proj-a")
      errorMessage(f.copyState(ws, ws)) should include("same workspace")
    }
  }

  test("refuses a directory that is not a workspace root") {
    withServer { f =>
      val from = workspace("proj-a")
      val to = freshWorkspace()
      val inside = Files.createDirectories(from.resolve("sub/dir"))

      errorMessage(f.copyState(inside, to)) should include("not a workspace root")
    }
  }

  /** Regression test for a real bug (#725): a clone failing partway through left `to`'s `.bleep/projects` half-populated — whichever projects, sorted
    * alphabetically, cloned before the one that failed. That tripped the "already has state" freshness check above on every subsequent attempt, forever, even
    * though no attempt had ever actually succeeded. `handleCopyState` must wipe `toPaths.projectsDir` on any failure so a failed attempt leaves `to` exactly as
    * fresh as it found it, and the ORIGINAL error (not a swallowed/replaced one) must still reach the caller.
    */
  test("a failed clone wipes the destination's projects dir so a retry is not permanently blocked") {
    withServer { f =>
      val from = workspace("proj-a", "proj-b")
      val to = freshWorkspace()
      val fromPaths = bleep.BuildPaths(from, bleep.BuildLoader.find(from), model.BuildVariant.Normal)
      val toPaths = bleep.BuildPaths(to, bleep.BuildLoader.find(to), model.BuildVariant.Normal)
      val projB = model.CrossProjectName.fromString("proj-b").get

      // Freeze copy-state right before it reaches proj-b, by holding proj-b's `from`-side lock
      // exclusively: copy-state's own Shared acquisition there (withFromLock) blocks, but only AFTER
      // proj-a — alphabetically first — has already been cloned successfully and had its own `to`-lock
      // released again (copy-state is single-phase and per-project now — see `handleCopyState`'s doc
      // comment). proj-b's `to`-lock, in contrast, IS held at this point: it's acquired right before this
      // project's own clone attempt, which is exactly the real bug's window — proj-a's destination is
      // already genuinely populated, proj-b's is still just that lock's pre-created empty dir.
      val (_, release) = ProjectLock
        .acquire(
          project = projB,
          outputDir = fromPaths.variantBuildDir(projB).resolve("classes"),
          mode = ProjectLock.LockMode.Exclusive,
          timeout = scala.concurrent.duration.FiniteDuration(5, "seconds"),
          onContention = () => (),
          operation = "test: pose as a compile"
        )
        .allocated
        .unsafeRunSync()

      val error = new java.util.concurrent.atomic.AtomicReference[String](null)
      val copyThread = new Thread(() => error.set(errorMessage(f.copyState(from, to))))
      copyThread.start()

      Thread.sleep(500)
      withClue("setup check: copy-state must still be frozen trying to read `from`'s proj-b: ") {
        error.get() shouldBe null
      }

      // Sabotage proj-b's destination WHILE copy-state is frozen there: make its pre-created (empty)
      // classes dir non-empty, so CloneDir.clone's own "must not exist" check throws once copy-state is
      // unblocked and actually reaches it.
      val sabotagedClasses = toPaths.variantBuildDir(projB).resolve("classes")
      Files.write(sabotagedClasses.resolve("pretend.class"), "not a real clone".getBytes(StandardCharsets.UTF_8))

      release.unsafeRunSync() // let copy-state proceed into the sabotaged proj-b
      copyThread.join(30000)

      withClue("setup check: the sabotaged clone must actually fail, not silently succeed: ") {
        error.get() should include("already exists")
      }

      withClue(
        "LOAD-BEARING: a failed copy-state must not leave proj-a's already-cloned state, or the sabotaged proj-b dir, sitting under `to`'s projects dir — " +
          "otherwise every later copy-state attempt trips the \"already has state\" freshness check forever, even though no attempt ever succeeded: "
      ) {
        Files.exists(toPaths.projectsDir) shouldBe false
      }

      withClue("retrying after the cleanup must succeed exactly as if the failed attempt had never happened: ") {
        result(f.copyState(from, to)).projects shouldBe List("proj-a", "proj-b")
      }
    }
  }

  test("logs completion, with project/byte counts, for a normal run") {
    withServer { f =>
      val from = workspace("proj-a", "proj-b")
      val to = freshWorkspace()

      result(f.copyState(from, to)).projects shouldBe List("proj-a", "proj-b")

      withClue(
        "the unsettled copy-state-hangs-behind-running-test report had nothing server-side to read after the fact either way; a successful run must now " +
          s"leave a completion line behind so a future hang (or its absence) is diagnosable. Logged: ${f.loggedMessages.mkString(" | ")}"
      ) {
        f.loggedMessages.exists(_.contains("copy-state completed")) shouldBe true
      }
    }
  }
}
