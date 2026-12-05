package bleep

/** D2's owner-mandated cost check: digest-always sourcegen staleness must not add meaningful cost to the interactive edit-compile loop. Not a correctness test
  * — a measurement, printed to stdout so `bleep test --show-output` (or the MCP tool's `showOutput: true`) surfaces the numbers for a human to read. Compares a
  * tight "edit something unrelated to the generator, recompile" loop on a project WITH a sourcegen declaration against an otherwise-identical project WITHOUT
  * one, in the same JVM (so JIT/warmup is shared), reporting the per-iteration delta attributable to the staleness check itself (one `GeneratorDigest`
  * computation — a `git status`-equivalent walk plus content hashing of any locally-dirty files — scoped to the script project's own transitive dependency
  * closure, never the whole build).
  */
class SourcegenDigestCostMeasurement extends IntegrationTestHarness {

  private val Iterations = 12
  private val WarmupIterations = 2

  private val SourceGen = """package testscripts
                            |
                            |import bleep.*
                            |import java.nio.file.Files
                            |
                            |object SourceGen extends BleepCodegenScript("SourceGen") {
                            |  def run(started: Started, commands: Commands, targets: List[Target], args: List[String]): Unit =
                            |    targets.foreach { target =>
                            |      val targetFile = target.sources / "testgenerated" / "GeneratedSource.scala"
                            |      Files.createDirectories(targetFile.getParent)
                            |      Files.writeString(targetFile, "package testgenerated; object GeneratedSource { val result = 100 }")
                            |    }
                            |}
                            |""".stripMargin

  private def yamlWith(sourcegen: Boolean): String = {
    val sourcegenLine = if (sourcegen) "    sourcegen: scripts/testscripts.SourceGen\n" else ""
    "projects:\n" +
      "  a:\n" +
      "    extends: common\n" +
      sourcegenLine +
      "  scripts:\n" +
      "    extends: common\n" +
      "    dependencies: build.bleep::bleep-core:${BLEEP_VERSION}\n" +
      "templates:\n" +
      "  common:\n" +
      "    platform:\n" +
      "      name: jvm\n" +
      "    scala:\n" +
      "      version: 3.9.0\n"
  }

  private val a = model.CrossProjectName(model.ProjectName("a"), None)

  /** Runs `iterations` edit-compile cycles on a fresh workspace, editing only a trailing comment on `a`'s own source (never anything the generator — if present
    * — reads), and returns each iteration's wall-clock nanos.
    */
  private def measure(sourcegen: Boolean): Array[Long] = {
    val ws = new Workspace(s"digest-cost-measurement-sourcegen-$sourcegen", prelude, snippetsRoot, userPaths, logger0, ec, lazyBleepBuild, testConfig)
    try {
      ws.yaml(yamlWith(sourcegen))
      if (sourcegen) ws.file("scripts/src/scala/testscripts/SourceGen.scala", SourceGen)
      ws.file("a/src/scala/test/A.scala", "package test\nobject A\n")
      val (_, commands, _) = ws.start()
      commands.compile(List(a)) // cold compile, not measured

      (1 to (WarmupIterations + Iterations)).map { i =>
        ws.file("a/src/scala/test/A.scala", s"package test\nobject A // edit $i, unrelated to the generator\n")
        val t0 = System.nanoTime()
        commands.compile(List(a))
        System.nanoTime() - t0
      }.toArray
    } finally ws.cleanup()
  }

  private def stats(label: String, nanosAll: Array[Long]): String = {
    val nanos = nanosAll.drop(WarmupIterations) // drop warmup iterations
    val millis = nanos.map(_ / 1000000.0)
    val sorted = millis.sorted
    val median = sorted(sorted.length / 2)
    f"$label: n=${millis.length} min=${millis.min}%.1fms median=$median%.1fms max=${millis.max}%.1fms mean=${millis.sum / millis.length}%.1fms"
  }

  integrationTest("interactive edit-compile loop cost: with vs without a sourcegen declaration in the project's closure") { _ =>
    val withoutSourcegen = measure(sourcegen = false)
    val withSourcegen = measure(sourcegen = true)

    val lineWithout = stats("WITHOUT sourcegen", withoutSourcegen)
    val lineWith = stats("WITH sourcegen (digest-always, this PR)", withSourcegen)

    val meanWithout = withoutSourcegen.drop(WarmupIterations).map(_ / 1000000.0).sum / Iterations
    val meanWith = withSourcegen.drop(WarmupIterations).map(_ / 1000000.0).sum / Iterations
    val deltaMs = meanWith - meanWithout

    // Printed, not asserted on a hard threshold: this is a measurement for a human (and the PR description) to read, not a flaky micro-benchmark gate.
    println(s"[sourcegen-digest-cost] $lineWithout")
    println(s"[sourcegen-digest-cost] $lineWith")
    println(f"[sourcegen-digest-cost] mean delta attributable to the digest-always staleness check: $deltaMs%.2fms per compile")

    succeed
  }
}
