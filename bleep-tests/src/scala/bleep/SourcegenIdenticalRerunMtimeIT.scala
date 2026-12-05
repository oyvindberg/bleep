package bleep

import java.nio.file.Files

/** Finding 6: before this, every sourcegen run bumped the generated directory's own mtime even when its output was byte-identical to what was already there —
  * `BleepCodegenScript.syncDir`'s `FileSync.DeleteUnknowns.Yes` deleted the `.sourcegen-stamp` marker (not in the synced file map) and the script then
  * recreated it right after, a delete-then-recreate inside the directory on every single run regardless of content.
  *
  * Fixed by moving the staleness record entirely outside `generated-sources`/`generated-resources` ([[SourcegenState]]) and no longer writing a stamp file
  * there at all. This test forces a REAL rerun (a comment-only edit to the script's own source, which changes its digest without changing what it writes) and
  * asserts the directory's own mtime survives it when the content comes out byte-identical.
  */
class SourcegenIdenticalRerunMtimeIT extends IntegrationTestHarness {

  private val Yaml = """projects:
                       |  a:
                       |    extends: common
                       |    sourcegen: scripts/testscripts.SourceGen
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

  private def sourceGen(extraComment: String): String =
    s"""package testscripts
       |
       |import bleep.*
       |import java.nio.file.Files
       |$extraComment
       |object SourceGen extends BleepCodegenScript("SourceGen") {
       |  def run(started: Started, commands: Commands, targets: List[Target], args: List[String]): Unit =
       |    targets.foreach { target =>
       |      val targetFile = target.sources / "testgenerated" / "GeneratedSource.scala"
       |      Files.createDirectories(targetFile.getParent)
       |      Files.writeString(targetFile, "package testgenerated; object GeneratedSource { val result = 100 }")
       |    }
       |}
       |""".stripMargin

  private val a = model.CrossProjectName(model.ProjectName("a"), None)

  integrationTest("a legitimate rerun with byte-identical output never touches the generated directory's own mtime") { ws =>
    ws.yaml(Yaml)
    ws.file("a/src/scala/test/A.scala", "package test\nobject A\n")
    ws.file("scripts/src/scala/testscripts/SourceGen.scala", sourceGen(extraComment = ""))

    val (started, commands, _) = ws.start()
    commands.compile(List(a))

    val genDir = started.buildPaths.generatedSourcesDir(a, "testscripts.SourceGen")
    assert(Files.isDirectory(genDir), s"expected $genDir to exist after the first compile")
    assert(!Files.exists(genDir.resolve(".sourcegen-stamp")), "no stamp file should be written any more (finding 6's fix)")
    val mtimeAfterFirst = Files.getLastModifiedTime(genDir)

    // A comment-only edit to the SCRIPT's own source: changes its content digest (forcing a real rerun) without changing a single byte of what it writes.
    ws.file("scripts/src/scala/testscripts/SourceGen.scala", sourceGen(extraComment = "// a harmless comment, changes nothing about behavior"))
    commands.compile(List(a))

    val mtimeAfterSecond = Files.getLastModifiedTime(genDir)
    assert(
      mtimeAfterSecond == mtimeAfterFirst,
      s"expected $genDir's own mtime to be untouched by a byte-identical regeneration; was $mtimeAfterFirst, now $mtimeAfterSecond"
    )
    assert(!Files.exists(genDir.resolve(".sourcegen-stamp")))
  }
}
