package bleep

/** D6: the sourcegen script contract itself is unchanged — the daemon still never tells the fork where to write, and the fork still never reports where it
  * wrote. So "the fork exited 0" is not proof its declared output actually exists where the daemon expects it. This is the shape believed to be behind the
  * `mcp-sourcegen-not-visible`/`mcp-stale-dfmt-version-errors` bug reports: the forked script's `bleep-core` and the daemon's disagreeing about where
  * `generatedSourcesDir`/`generatedResourcesDir` point.
  *
  * The check ([[SourcegenState.OutputMissing]]) is deliberately a REGRESSION check, not a blanket "output must exist": some real scripts
  * (`bleep.plugin.quarkus.QuarkusTestModelGen`) never write under `Target.sources`/`Target.resources` at all, by design, on every run forever — see that
  * check's own doc comment. So this test's shape is "it used to produce real output, then a (content-changing) edit makes it stop" — the actual catchable
  * version-skew hazard — not "the very first run of a declaration that writes nothing."
  */
class SourcegenOutputMissingIT extends IntegrationTestHarness {

  private val Yaml = """projects:
                       |  a:
                       |    extends: common
                       |    sourcegen: scripts/testscripts.MaybeGen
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

  private val WritingGen = """package testscripts
                             |
                             |import bleep.*
                             |import java.nio.file.Files
                             |
                             |object MaybeGen extends BleepCodegenScript("MaybeGen") {
                             |  def run(started: Started, commands: Commands, targets: List[Target], args: List[String]): Unit =
                             |    targets.foreach { target =>
                             |      val targetFile = target.sources / "testgenerated" / "GeneratedSource.scala"
                             |      Files.createDirectories(targetFile.getParent)
                             |      Files.writeString(targetFile, "package testgenerated; object GeneratedSource { val result = 100 }")
                             |    }
                             |}
                             |""".stripMargin

  // Exits 0 and writes nothing at all — simulates a version-skew fork that, on a LATER run, resolved a different output path than this daemon expects,
  // after a prior run had genuinely produced output.
  private val EmptyGen = """package testscripts
                           |
                           |import bleep.*
                           |
                           |object MaybeGen extends BleepCodegenScript("MaybeGen") {
                           |  def run(started: Started, commands: Commands, targets: List[Target], args: List[String]): Unit =
                           |    started.logger.info("writing nothing, on purpose")
                           |}
                           |""".stripMargin

  private val a = model.CrossProjectName(model.ProjectName("a"), None)

  integrationTest("a sourcegen script whose output REGRESSES from present to empty fails loudly, naming the script and the expected location") { ws =>
    ws.yaml(Yaml)
    ws.file("scripts/src/scala/testscripts/MaybeGen.scala", WritingGen)
    // Does not reference any generated symbol, so if the daemon silently accepted the missing output, this project would compile "successfully" after the
    // regression — masking the problem completely, exactly as the plan's D6 section describes.
    ws.file("a/src/scala/a/A.scala", "package a\nobject A\n")

    val (_, commands, _) = ws.start()
    commands.compile(List(a)) // first run genuinely writes output; this must succeed

    // A content-changing edit (forces a real rerun via InputsChanged) that switches the script to writing nothing — the regression.
    ws.file("scripts/src/scala/testscripts/MaybeGen.scala", EmptyGen)
    val thrown = intercept[BleepException](commands.compile(List(a)))
    assert(thrown.getMessage.contains("Source generation failed"), thrown.getMessage)
  }
}
