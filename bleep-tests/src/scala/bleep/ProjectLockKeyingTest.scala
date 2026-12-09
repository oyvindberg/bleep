package bleep

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}
import scala.concurrent.duration._

/** Regression tests for how `ProjectLock` keys its within-JVM bookkeeping, and for the holder sidecar a timeout reads to name who is actually holding the lock.
  *
  * The keying bug: `states`/`locks` were keyed by `CrossProjectName` while the cross-process file lock was keyed by `<targetDir>/.bleep-lock`. A
  * `normal`-variant and a `bsp`-variant compile of the same project write disjoint directories and take disjoint file locks, but contended on a single
  * `ProjectState` — so an IDE compile could stall a CLI compile of the same project for the full timeout.
  *
  * `ProjectLock` moved from `bleep-bsp` to `bleep-core` as part of this test's own move (it tests `bleep.ProjectLock`, now a `bleep-core` type) — see
  * `bleep-core/src/scala/bleep/ProjectLock.scala`.
  */
class ProjectLockKeyingTest extends AnyFunSuite with Matchers {

  private val project = model.CrossProjectName(model.ProjectName("demo"), crossId = None)

  private def outputDirIn(root: Path, variant: String): Path = {
    val dir = root.resolve(variant).resolve("classes")
    Files.createDirectories(dir)
    dir
  }

  private def exclusive(outputDir: Path, timeout: FiniteDuration, operation: String) =
    ProjectLock.acquire(
      project = project,
      outputDir = outputDir,
      mode = ProjectLock.LockMode.Exclusive,
      timeout = timeout,
      onContention = () => (),
      operation = operation
    )

  private def withTempRoot[A](f: Path => A): A = {
    val root = Files.createTempDirectory("project-lock-keying")
    try f(root)
    finally bleep.internal.FileUtils.deleteDirectory(root)
  }

  test("same project in two build variants does not contend") {
    withTempRoot { root =>
      val normal = outputDirIn(root, "normal")
      val bsp = outputDirIn(root, "bsp")

      // Holding the exclusive lock for the `normal` variant must not block the `bsp` variant.
      // Before the fix this timed out, because both mapped to one CrossProjectName-keyed state.
      val bothHeld = exclusive(normal, 5.seconds, "normal-holder")
        .use { _ =>
          exclusive(bsp, 5.seconds, "bsp-holder").use(_ => IO.pure(true))
        }
        .unsafeRunSync()

      bothHeld shouldBe true
    }
  }

  test("same project in the same variant still contends") {
    withTempRoot { root =>
      val normal = outputDirIn(root, "normal")

      // The lock must still do its job: one output directory, one exclusive holder.
      val outcome = exclusive(normal, 300.millis, "outer")
        .use { _ =>
          exclusive(normal, 300.millis, "inner").use(_ => IO.unit)
        }
        .attempt
        .unsafeRunSync()

      outcome.left.map(_.getClass) shouldBe Left(classOf[ProjectLock.LockTimeoutException])
    }
  }

  test("a timeout names the actual holder, not just the project and duration") {
    withTempRoot { root =>
      val normal = outputDirIn(root, "normal")

      // Hold the lock under a distinctive operation name, then let a second waiter time out against
      // it. Before the holder sidecar existed there was nothing on disk to name the holder with — and
      // separately, the server-side event log for this exact situation printed "Compile finished"
      // instead of naming anything at all (see MultiWorkspaceBspServer.consumeCompileEvents).
      val error = exclusive(normal, 10.seconds, "long-running-integration-test-compile")
        .use { _ =>
          exclusive(normal, 300.millis, "waiter").use(_ => IO.unit).attempt
        }
        .unsafeRunSync()

      val message = error match {
        case Left(e: ProjectLock.LockTimeoutException) => e.getMessage
        case other                                     => fail(s"expected a LockTimeoutException, got $other")
      }
      message should include("long-running-integration-test-compile")
      message should include regex "pid \\d+"
    }
  }

  test("a timeout names an unknown holder when no sidecar is on disk") {
    withTempRoot { root =>
      val normal = outputDirIn(root, "normal")

      // Acquire and immediately leak the underlying `.bleep-lock` file handle via a raw FileLock so no
      // holder sidecar is ever written (ProjectLock itself always writes one on acquire) — simulates a
      // stale OS-level lock from a pre-sidecar bleep version, or a holder file that was removed out from
      // under us. The message must still say SOMETHING sane, not blow up trying to read a missing file.
      val lockFile = normal.getParent.resolve(".bleep-lock")
      val raf = new java.io.RandomAccessFile(lockFile.toFile, "rw")
      val channel = raf.getChannel
      val rawLock = channel.tryLock()
      try {
        val error = exclusive(normal, 300.millis, "waiter").use(_ => IO.unit).attempt.unsafeRunSync()
        val message = error match {
          case Left(e: ProjectLock.LockTimeoutException) => e.getMessage
          case other                                     => fail(s"expected a LockTimeoutException, got $other")
        }
        message should include("holder unknown")
      } finally {
        rawLock.release()
        channel.close()
        raf.close()
      }
    }
  }

  /** Regression tests for `ProjectLock.registerAbandonedWriter`/`deregisterAbandonedWriter`: a thread `ZincBridge.runEcj` could not stop (and could not
    * interrupt, see that method's own doc comment) keeps writing into `outputDir` after the cancelled compile's own lock Resource has already released —
    * nothing in `ProjectLock` knew that writer still existed, so the NEXT acquirer of this exact `outputDir` could win the lock and race it. These tests
    * exercise the registry directly, with a plain `Thread` standing in for the abandoned ECJ thread — no real ECJ/cancellation machinery needed, since the fix
    * lives entirely in `ProjectLock`'s own bookkeeping, not in how a writer came to be abandoned.
    */
  test("a registered abandoned writer blocks the next acquirer, even with no cross-process FileLock held at all") {
    withTempRoot { root =>
      val outputDir = outputDirIn(root, "normal")
      val latch = new java.util.concurrent.CountDownLatch(1)
      val writer = new Thread(() => latch.await(), "fake-abandoned-writer")
      writer.setDaemon(true)
      writer.start()
      ProjectLock.registerAbandonedWriter(outputDir, writer)
      try {
        // No FileLock anywhere is held — only the registry says this outputDir still has a live writer. A short timeout must still fail.
        val error = exclusive(outputDir, 300.millis, "waiter").use(_ => IO.unit).attempt.unsafeRunSync()
        val message = error match {
          case Left(e: ProjectLock.LockTimeoutException) => e.getMessage
          case other                                     => fail(s"expected a LockTimeoutException while the writer is still alive, got $other")
        }
        message should include("abandoned")

        // Let the writer finish, then the same outputDir must become acquirable again — the registry entry alone, once the thread is no longer alive,
        // must not keep blocking it forever.
        latch.countDown()
        writer.join(5000)
        writer.isAlive shouldBe false

        val acquiredAfterFinish = exclusive(outputDir, 5.seconds, "after-writer-finished").use(_ => IO.pure(true)).unsafeRunSync()
        acquiredAfterFinish shouldBe true
      } finally ProjectLock.deregisterAbandonedWriter(outputDir, writer)
    }
  }

  test("deregistering a writer that finished normally is a no-op, and does not block the next acquirer") {
    withTempRoot { root =>
      val outputDir = outputDirIn(root, "normal")
      val writer = new Thread(() => (), "fake-writer-that-finishes-immediately")
      writer.start()
      writer.join(5000)
      writer.isAlive shouldBe false

      // Registering an already-finished thread must not block anything — `hasLiveAbandonedWriter` filters on `isAlive`, so this only matters for a
      // thread that is still running at the moment another acquirer checks.
      ProjectLock.registerAbandonedWriter(outputDir, writer)
      try {
        val acquired = exclusive(outputDir, 5.seconds, "normal-acquire").use(_ => IO.pure(true)).unsafeRunSync()
        acquired shouldBe true
      } finally ProjectLock.deregisterAbandonedWriter(outputDir, writer)
    }
  }
}
