package bleep

import java.nio.file.Files
import scala.jdk.CollectionConverters.*

/** Finding 9's failure-cleanup half: a sourcegen run that fails partway through must never leave behind a half-written generated directory that a LATER request
  * could mistake for real, complete output — and a failed run's `SourcegenState` record must be gone too, so the next request sees `NoRecord` rather than
  * comparing against a digest describing output that no longer exists.
  *
  * Before `SourcegenLock` was wired in, cleanup after a failed run ran with no lock held at all, so a concurrent reader (or a second fork) could observe a
  * half-deleted directory mid-cleanup. This test exercises the cleanup path itself (sequentially, since orchestrating a real concurrent kill deterministically
  * needs more than one test is worth here — see `SourcegenLockTest` for the lock primitive's own concurrency guarantees) and asserts the END STATE is always
  * one of "nothing" or "complete", never "some files, reported fresh".
  */
class SourcegenFailureCleanupIT extends IntegrationTestHarness {

  private val scriptProject = model.CrossProjectName(model.ProjectName("scripts"), None)
  private val a = model.CrossProjectName(model.ProjectName("a"), None)
  private val scriptDef = model.ScriptDef.Main(scriptProject, "testscripts.PartialThenCrash", model.JsonSet.empty, model.JsonSet.empty, None)

  private val Yaml = """projects:
                       |  a:
                       |    extends: common
                       |    platform:
                       |      mainClass: test.Main
                       |    sourcegen: scripts/testscripts.PartialThenCrash
                       |  scripts:
                       |    extends: common
                       |    dependencies: build.bleep::bleep-core:${BLEEP_VERSION}
                       |    platform:
                       |      jvmRuntimeOptions: -Xmx256m -Xms32m
                       |templates:
                       |  common:
                       |    platform:
                       |      name: jvm
                       |    scala:
                       |      version: 3.9.0
                       |""".stripMargin

  // Writes one real file, THEN crashes — simulating a fork that dies mid-run after partial output already landed on disk.
  private val CrashingGen = """package testscripts
                              |
                              |import bleep.*
                              |import java.nio.file.Files
                              |
                              |object PartialThenCrash extends BleepCodegenScript("PartialThenCrash") {
                              |  def run(started: Started, commands: Commands, targets: List[Target], args: List[String]): Unit = {
                              |    targets.foreach { target =>
                              |      val targetFile = target.sources / "testgenerated" / "GeneratedSource.scala"
                              |      Files.createDirectories(targetFile.getParent)
                              |      Files.writeString(targetFile, "package testgenerated; object GeneratedSource { val result = 999 }")
                              |    }
                              |    sys.exit(1)
                              |  }
                              |}
                              |""".stripMargin

  private val WorkingGen = """package testscripts
                             |
                             |import bleep.*
                             |import java.nio.file.Files
                             |
                             |object PartialThenCrash extends BleepCodegenScript("PartialThenCrash") {
                             |  def run(started: Started, commands: Commands, targets: List[Target], args: List[String]): Unit =
                             |    targets.foreach { target =>
                             |      val targetFile = target.sources / "testgenerated" / "GeneratedSource.scala"
                             |      Files.createDirectories(targetFile.getParent)
                             |      Files.writeString(targetFile, "package testgenerated; object GeneratedSource { val result = 100 }")
                             |    }
                             |}
                             |""".stripMargin

  integrationTest("a crashed run's partial output and state record are both cleaned up; the next run starts clean and succeeds completely") { ws =>
    ws.yaml(Yaml)
    ws.file(
      "a/src/scala/test/Main.scala",
      "package test\nobject Main { def main(args: Array[String]): Unit = println(\"result: \" + testgenerated.GeneratedSource.result) }\n"
    )
    ws.file("scripts/src/scala/testscripts/PartialThenCrash.scala", CrashingGen)

    val (started, commands, _) = ws.start()
    intercept[BleepException](commands.compile(List(a)))

    val genDir = started.buildPaths.generatedSourcesDir(a, "testscripts.PartialThenCrash")
    // Never "some files, reported fresh": either the directory is gone/empty, or — the one thing it must never be — present with the crashed run's
    // content AND a matching SourcegenState record claiming it's Fresh.
    val leftoverFiles =
      if (Files.isDirectory(genDir)) {
        val s = Files.walk(genDir)
        try s.iterator().asScala.count(Files.isRegularFile(_))
        finally s.close()
      } else 0
    assert(leftoverFiles == 0, s"expected the crashed run's partial output to be cleaned up; found $leftoverFiles file(s) under $genDir")

    val record = SourcegenState.recordFile(started.buildPaths, SourcegenRef(a, scriptDef))
    assert(!Files.exists(record), s"expected no SourcegenState record to survive a failed run: $record")

    // Fix the script and compile again: must succeed completely, with the REAL output present — not a leftover of the crash.
    ws.file("scripts/src/scala/testscripts/PartialThenCrash.scala", WorkingGen)
    commands.compile(List(a))
    commands.run(a)
    succeed
  }
}
