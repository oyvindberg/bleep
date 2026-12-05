package bleep

import bleep.analysis.ProjectCompileState
import bleep.analysis.ProjectCompileState.CompiledFrom
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}

/** `.zinc/compiled-from` read/write, in isolation from `read(started, p)`'s classification of a real project — that end-to-end path (a project with no sources,
  * one with sources but never compiled, one freshly compiled) is [[ProjectCompileStateIT]].
  */
class ProjectCompileStateTest extends AnyFunSuite with Matchers {

  private def tempTargetDir(): Path = Files.createTempDirectory("bleep-compiled-from-test-")

  test("no record at all reads back as Unrecorded") {
    val dir = tempTargetDir()
    ProjectCompileState.readCompiledFrom(dir) shouldBe CompiledFrom.Unrecorded
  }

  test("Verified round-trips through write/read") {
    val dir = tempTargetDir()
    val digest = ProjectDigest("abc123deadbeef")
    ProjectCompileState.write(dir, CompiledFrom.Verified(digest))
    ProjectCompileState.readCompiledFrom(dir) shouldBe CompiledFrom.Verified(digest)
  }

  test("UnsafeSeed round-trips through write/read, commit and digest both") {
    val dir = tempTargetDir()
    val digest = ProjectDigest("deadbeef00")
    ProjectCompileState.write(dir, CompiledFrom.UnsafeSeed("0123456789abcdef", digest))
    ProjectCompileState.readCompiledFrom(dir) shouldBe CompiledFrom.UnsafeSeed("0123456789abcdef", digest)
  }

  test("Unrecorded round-trips too, even though production code never writes it explicitly today") {
    val dir = tempTargetDir()
    ProjectCompileState.write(dir, CompiledFrom.Unrecorded)
    ProjectCompileState.readCompiledFrom(dir) shouldBe CompiledFrom.Unrecorded
  }

  test("a second write replaces the first — the record describes the LAST real compile, not every one that ever ran") {
    val dir = tempTargetDir()
    ProjectCompileState.write(dir, CompiledFrom.Verified(ProjectDigest("first")))
    ProjectCompileState.write(dir, CompiledFrom.Verified(ProjectDigest("second")))
    ProjectCompileState.readCompiledFrom(dir) shouldBe CompiledFrom.Verified(ProjectDigest("second"))
  }

  test("a malformed record fails loudly rather than silently reading back as Unrecorded") {
    val dir = tempTargetDir()
    Files.createDirectories(dir.resolve(".zinc"))
    Files.writeString(dir.resolve(".zinc").resolve("compiled-from"), "garbage content that matches no known case\n")
    the[BleepException] thrownBy ProjectCompileState.readCompiledFrom(dir)
  }
}
