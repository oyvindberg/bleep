package bleep

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{AccessDeniedException, Files, Path}
import scala.collection.immutable.SortedSet
import scala.jdk.StreamConverters.*

/** D4's `Either` path: a file enumerated by the digest walk vanishes before its content is actually read. [[Digests.hashFilesystem]] has exactly one JVM-
  * exception boundary for this — a narrow catch of `NoSuchFileException` around the `Files.readAllBytes` call — so this pins both halves of that contract: the
  * vanished-file case comes back as `Left(DigestError.FileVanished(path))`, not a thrown exception, and nothing broader got absorbed into that same catch along
  * the way.
  *
  * A real (tiny) git repo in the fixture workspace: a dirty directory's digest goes through [[Digests.hashFilesystem]] via two subprocess calls first —
  * `gitDirtyPaths`'s `git status` (once per [[Digests]] instance) and `hashFilesystem`'s own `gitLsFilesUnder`'s `git ls-files` (enumerating what's in the
  * directory, confirming the target still exists) — before a single byte of any file is actually read. Large filler files (read and git-blob-hashed before the
  * target, which sorts last) make that read loop itself take a real, measurable slice of the total time too.
  *
  * The actual "exists, not yet read" window for one specific file is narrow and not something this test can observe directly (it moved between 40% and 90%+ of
  * total elapsed time across different runs during development) — so rather than bet on one fixed delay, a background thread's delete is tried at a dense sweep
  * of delay fractions of a freshly-measured dry-run duration, on a fresh file + fresh [[Digests]] instance each time, and this passes the moment any one of
  * them lands inside the real window.
  */
class DigestVanishedFileTest extends AnyFunSuite with Matchers {

  private def cpn(name: String): model.CrossProjectName =
    model.CrossProjectName(model.ProjectName(name), None)

  private val testJvm: model.Jvm = model.Jvm("temurin:17", None)

  private def makeBuild(projects: (String, model.Project)*): model.Build.Exploded =
    model.Build.Exploded(
      $version = model.BleepVersion("test"),
      explodedProjects = projects.map { case (name, p) => cpn(name) -> p }.toMap,
      resolvers = model.JsonList.empty,
      jvm = Some(testJvm),
      scripts = Map.empty,
      remoteCache = None
    )

  private def replacementsFor(buildPaths: BuildPaths): model.Replacements = model.Replacements.paths(buildPaths.buildDir, UserPaths.fromAppDirs)

  private def deleteRecursively(path: Path): Unit =
    if (Files.exists(path)) {
      if (Files.isDirectory(path))
        scala.util.Using(Files.list(path))(_.toScala(List)).get.foreach(deleteRecursively)
      Files.delete(path)
    }

  private def gitInit(workspace: Path): Unit = {
    scala.sys.process.Process(List("git", "init"), workspace.toFile).!!.discard()
    scala.sys.process.Process(List("git", "config", "user.email", "test@test.com"), workspace.toFile).!!.discard()
    scala.sys.process.Process(List("git", "config", "user.name", "test"), workspace.toFile).!!.discard()
  }

  private def gitCommitAll(workspace: Path): Unit = {
    scala.sys.process.Process(List("git", "add", "."), workspace.toFile).!!.discard()
    scala.sys.process.Process(List("git", "commit", "-m", "init"), workspace.toFile).!!.discard()
  }

  // Sorts last, so every filler file above is read (and hashed) before the walk would reach it.
  private val TargetFileName = "zzzz-target.txt"
  private val FillerFileCount = 20
  // ~1.5MB per filler file: large enough that reading + git-blob-hashing all of them is a real chunk of the whole computation's cost.
  private val FillerFileContent = "x" * (1536 * 1024)

  private def writeFixture(srcDir: Path, dummyFile: Path, targetFile: Path): Unit = {
    Files.writeString(dummyFile, "tracked, committed, then dirtied")
    (0 until FillerFileCount).foreach(i => Files.writeString(srcDir.resolve(f"mmmm-$i%05d.txt"), FillerFileContent))
    Files.writeString(targetFile, "tracked, present throughout this call")
  }

  test("a file that vanishes mid-walk returns Left(FileVanished(path)), not a throw") {
    val workspace = Files.createTempDirectory("bleep-digest-vanish-test-")
    try {
      gitInit(workspace)
      val srcDir = workspace.resolve("a/src")
      Files.createDirectories(srcDir)
      val dummyFile = srcDir.resolve("aaaa-dummy.txt")
      val targetFile = srcDir.resolve(TargetFileName)
      writeFixture(srcDir, dummyFile, targetFile)
      gitCommitAll(workspace)
      // Dirty the directory via a file OTHER than the target, so hashDirectories takes the filesystem-fallback path (hashFilesystem) for it, and
      // gitLsFilesUnder's `git ls-files` still reports the target as present (it's committed, untouched on disk at that point).
      Files.writeString(dummyFile, "now dirty")

      val p = model.Project.empty.copy(sources = model.JsonSet(SortedSet(RelPath.force("src"))))
      val build = makeBuild("a" -> p)
      val buildPaths = BuildPaths(workspace, BuildLoader.inDirectory(workspace), model.BuildVariant.Normal)

      // Calibrate against THIS machine, THIS run, rather than guessing a fixed delay: a dry run (target file present throughout, nothing deleted) times
      // the whole computation once up front. How much of that total duration is spent "enumerating, existence-filtered, about to read" versus "actually
      // reading the already-large filler files" is not something this test can observe directly — so rather than bet on one guessed fraction, it tries
      // a spread of them, recreating the target file before each attempt, and succeeds the moment one lands in the real window. A single fraction that
      // works today could stop working the moment machine speed, disk cache state, or git's own overhead shifts even slightly.
      val dryRunDigests = Digests.of(build, buildPaths, replacementsFor(buildPaths))
      val calibrationStart = System.nanoTime()
      val dryRunResult = dryRunDigests.project(cpn("a"))
      val calibratedNanos = System.nanoTime() - calibrationStart
      dryRunResult.isRight shouldBe true

      val fractions = (1 to 95).map(_ / 100.0).toList
      val attempts = fractions.map { fraction =>
        if (!Files.exists(targetFile)) Files.writeString(targetFile, "tracked, present throughout this call"): Unit
        val digests = Digests.of(build, buildPaths, replacementsFor(buildPaths)) // fresh instance each attempt: memoization would short-circuit a reused one
        val delayNanos = (calibratedNanos * fraction).toLong
        val deleter = new Thread(
          () => {
            val deadline = System.nanoTime() + delayNanos
            while (System.nanoTime() < deadline) () // busy-wait: sub-millisecond precision, Thread.sleep's scheduler granularity is too coarse here
            Files.deleteIfExists(targetFile): Unit
          },
          "digest-vanish-test-deleter"
        )
        deleter.start()
        val result = digests.project(cpn("a"))
        deleter.join()
        fraction -> result
      }

      attempts.collectFirst { case (_, Left(DigestError.FileVanished(path))) => path } match {
        case Some(path) => path shouldBe targetFile
        case None       =>
          fail(
            s"none of ${fractions.size} delay fractions landed the delete inside the real vanished-file window (dry run took ${calibratedNanos / 1000000}ms); " +
              s"results: ${attempts.map { case (f, r) => s"$f->$r" }.mkString(", ")}. If this ever flakes, that's a sign the window genuinely closed on " +
              "this machine for every fraction tried, not something to paper over with a differently-guessed fixed sleep — widen the fraction spread or " +
              "FillerFileCount instead."
          )
      }
    } finally deleteRecursively(workspace)
  }

  private def isPosix(p: Path): Boolean = p.getFileSystem.supportedFileAttributeViews().contains("posix")

  test("an IO exception that is NOT a vanished file (e.g. unreadable, still present) keeps propagating as a real throw, not Left") {
    // A file that exists throughout — never vanishes — but cannot be read for a different reason (no read permission). hashFilesystem's catch is
    // narrowed to NoSuchFileException specifically; anything else, including AccessDeniedException, must propagate out of Digests.project as a real
    // throw rather than being folded into the same Left(FileVanished(_)) channel.
    val workspace = Files.createTempDirectory("bleep-digest-vanish-control-")
    try {
      val srcDir = workspace.resolve("a/src")
      Files.createDirectories(srcDir)
      val unreadable = srcDir.resolve("unreadable.txt")
      Files.writeString(unreadable, "cannot be read, but never vanishes")

      if (isPosix(unreadable)) {
        Files.setPosixFilePermissions(unreadable, PosixFilePermissions.fromString("---------"))
        try {
          val p = model.Project.empty.copy(sources = model.JsonSet(SortedSet(RelPath.force("src"))))
          val build = makeBuild("a" -> p)
          val buildPaths = BuildPaths(workspace, BuildLoader.inDirectory(workspace), model.BuildVariant.Normal)
          val digests = Digests.of(build, buildPaths, replacementsFor(buildPaths))

          the[AccessDeniedException] thrownBy digests.project(cpn("a"))
        } finally Files.setPosixFilePermissions(unreadable, PosixFilePermissions.fromString("rw-------")) // restore, so deleteRecursively can clean up
      } else succeed // no POSIX permissions to deny on this filesystem (Windows) — nothing to pin here
    } finally deleteRecursively(workspace)
  }
}
