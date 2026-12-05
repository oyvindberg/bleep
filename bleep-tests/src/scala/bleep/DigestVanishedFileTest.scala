package bleep

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{AccessDeniedException, Files, Path}
import scala.collection.immutable.SortedSet

/** D4's `Either` path: a file enumerated by the digest walk vanishes before its content is actually read. [[Digests.hashFilesystem]] has exactly one JVM-
  * exception boundary for this — a narrow catch of `NoSuchFileException` around the `Files.readAllBytes` call — so this pins both halves of that contract: the
  * vanished-file case comes back as `Left(DigestError.FileVanished(path))`, not a thrown exception, and nothing broader got absorbed into that same catch along
  * the way.
  *
  * The race is pinned deterministically via [[Digests.testOnlyWithReadHook]] rather than guessed at with wall-clock timing: the hook fires synchronously, on
  * the calling thread, right before `hashFilesystem` reads the target file's content, and deletes it there. An earlier version of this test tried to land a
  * background thread's delete inside a timing window estimated from a dry run — workable on the machine it was developed on, but the window's position relative
  * to total elapsed time is not portable: it depends on where git subprocess spawn overhead, antivirus/indexer interference, and filesystem call latency fall
  * relative to each other, which differs enough between macOS and Windows CI that no fixed sweep of delay fractions reliably landed inside it on both. A hook
  * has no window to miss.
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
        scala.util.Using(Files.list(path))(it => it.forEach(deleteRecursively(_))).get
      Files.delete(path)
    }

  test("a file that vanishes mid-walk returns Left(FileVanished(path)), not a throw") {
    val workspace = Files.createTempDirectory("bleep-digest-vanish-test-")
    try {
      val srcDir = workspace.resolve("a/src")
      Files.createDirectories(srcDir)
      val targetFile = srcDir.resolve("target.txt")
      Files.writeString(targetFile, "present until the hook fires")

      val p = model.Project.empty.copy(sources = model.JsonSet(SortedSet(RelPath.force("src"))))
      val build = makeBuild("a" -> p)
      val buildPaths = BuildPaths(workspace, BuildLoader.inDirectory(workspace), model.BuildVariant.Normal)

      // No git repo here at all, so hashDirectories takes hashFilesystem's plain-filesystem-walk path unconditionally — no need to dirty anything to
      // force it. The hook deletes targetFile the moment hashFilesystem is about to read it, pinning the race deterministically.
      val digests = Digests.testOnlyWithReadHook(
        build,
        buildPaths,
        replacementsFor(buildPaths),
        onBeforeRead = file => if (file == targetFile) Files.delete(file)
      )

      digests.project(cpn("a")) shouldBe Left(DigestError.FileVanished(targetFile))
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
