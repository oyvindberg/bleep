package bleep

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.nio.file.Files
import scala.concurrent.duration.*

/** Regression tests for [[SourcegenLock]] — the P7 fix for finding 9: before this lock was wired into [[bleep.bsp.SourceGenRunner]], nothing excluded a
  * sourcegen fork writing a consumer's generated output from a concurrent compile reading it, or from a second fork writing the same consumer's output (the
  * `dfmt-version-sourcegen-race`/`worktree-cold-build-sourcegen-ordering` bug report family's best-fit root cause). These tests pin the lock primitive itself
  * in isolation, the same way `ProjectLockKeyingTest` pins `ProjectLock`.
  */
class SourcegenLockTest extends AnyFunSuite with Matchers {

  private def cpn(name: String): model.CrossProjectName = model.CrossProjectName(model.ProjectName(name), None)

  private def withBuildPaths[A](f: BuildPaths => A): A = {
    val root = Files.createTempDirectory("sourcegen-lock-test")
    try f(BuildPaths(root, BuildLoader.inDirectory(root), model.BuildVariant.Normal))
    finally bleep.internal.FileUtils.deleteDirectory(root)
  }

  private def exclusive(buildPaths: BuildPaths, consumer: model.CrossProjectName, timeout: FiniteDuration, operation: String) =
    SourcegenLock.acquire(buildPaths, consumer, ProjectLock.LockMode.Exclusive, timeout, onContention = () => (), operation)

  private def shared(buildPaths: BuildPaths, consumer: model.CrossProjectName, timeout: FiniteDuration, operation: String) =
    SourcegenLock.acquire(buildPaths, consumer, ProjectLock.LockMode.Shared, timeout, onContention = () => (), operation)

  test("a consumer's sourcegen lock excludes a second exclusive acquisition for the SAME consumer") {
    withBuildPaths { buildPaths =>
      val outcome = exclusive(buildPaths, cpn("myapp"), 300.millis, "sourcegen run 1")
        .use { _ =>
          exclusive(buildPaths, cpn("myapp"), 300.millis, "sourcegen run 2").use(_ => IO.unit)
        }
        .attempt
        .unsafeRunSync()

      outcome.left.map(_.getClass) shouldBe Left(classOf[ProjectLock.LockTimeoutException])
    }
  }

  test("a consumer's sourcegen lock also excludes a concurrent SHARED acquisition (a compile reading generated output) while a fork holds it Exclusive") {
    withBuildPaths { buildPaths =>
      val outcome = exclusive(buildPaths, cpn("myapp"), 300.millis, "sourcegen run")
        .use { _ =>
          shared(buildPaths, cpn("myapp"), 300.millis, "compile reading generated output").use(_ => IO.unit)
        }
        .attempt
        .unsafeRunSync()

      outcome.left.map(_.getClass) shouldBe Left(classOf[ProjectLock.LockTimeoutException])
    }
  }

  test("two different consumers in the same workspace never contend with each other") {
    withBuildPaths { buildPaths =>
      val bothHeld = exclusive(buildPaths, cpn("myapp"), 5.seconds, "sourcegen myapp")
        .use { _ =>
          exclusive(buildPaths, cpn("otherapp"), 5.seconds, "sourcegen otherapp").use(_ => IO.pure(true))
        }
        .unsafeRunSync()

      bothHeld shouldBe true
    }
  }

  test("a timeout names the actual holder's operation, the same holder sidecar ProjectLock uses") {
    withBuildPaths { buildPaths =>
      val error = exclusive(buildPaths, cpn("myapp"), 10.seconds, "long-running-sourcegen-fork")
        .use { _ =>
          exclusive(buildPaths, cpn("myapp"), 300.millis, "waiter").use(_ => IO.unit).attempt
        }
        .unsafeRunSync()

      val message = error match {
        case Left(e: ProjectLock.LockTimeoutException) => e.getMessage
        case other                                     => fail(s"expected a LockTimeoutException, got $other")
      }
      message should include("long-running-sourcegen-fork")
    }
  }

  test("the lock file lives next to the consumer's generated output, not inside it, and its holder sidecar is cleared on release") {
    withBuildPaths { buildPaths =>
      val consumer = cpn("myapp")
      exclusive(buildPaths, consumer, 5.seconds, "sourcegen").use(_ => IO.unit).unsafeRunSync()

      val lockFile = buildPaths.crossProjectDir(consumer).resolve(".bleep-sourcegen-lock")
      Files.exists(lockFile) shouldBe true // the lock FILE itself persists across acquisitions, same as ProjectLock's — only the holder sidecar is per-hold
      Files.exists(lockFile.resolveSibling(lockFile.getFileName.toString + ".holder")) shouldBe false
    }
  }
}
