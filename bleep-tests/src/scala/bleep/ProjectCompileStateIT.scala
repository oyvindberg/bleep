package bleep

import bleep.analysis.ProjectCompileState
import bleep.analysis.ProjectCompileState.CompiledFrom

/** `ProjectCompileState.read` against a real build: a project with no sources at all, one with sources that has never been compiled, and one freshly compiled
  * through the real BSP compile handler — the direct fix for #730 bug 2 (a source-less project miscounted as "not compiled"), and the end-to-end proof that a
  * real compile actually writes `.zinc/compiled-from` (`MultiWorkspaceBspServer.compileProject`'s result-mapping, wired in the same change).
  */
class ProjectCompileStateIT extends IntegrationTestHarness {

  private val nosources = model.CrossProjectName(model.ProjectName("nosources"), None)
  private val uncompiled = model.CrossProjectName(model.ProjectName("uncompiled"), None)
  private val compiled = model.CrossProjectName(model.ProjectName("compiled"), None)

  private val Yaml =
    """projects:
      |  nosources:
      |    platform:
      |      name: jvm
      |  uncompiled:
      |    platform:
      |      name: jvm
      |  compiled:
      |    platform:
      |      name: jvm
      |""".stripMargin

  private def setUp(ws: Workspace): Unit = {
    ws.yaml(Yaml)
    // Plain `.java`, not `.scala`: none of these projects declares a `scala:` version, so `src/scala` is never looked at — `src/java` is the one source
    // root a project gets by default with no language config at all (same convention StampsIT relies on).
    // `nosources` declares no project directory with source files at all.
    ws.file("uncompiled/src/java/Uncompiled.java", "public class Uncompiled {}")
    ws.file("compiled/src/java/Compiled.java", "public class Compiled {}")
  }

  integrationTest("a project with no sources reads as NoSources, not NotCompiled") { ws =>
    setUp(ws)
    val (started, _, _) = ws.start()
    assert(ProjectCompileState.read(started, nosources) == ProjectCompileState.NoSources)
  }

  integrationTest("a project with sources that has never been compiled reads as NotCompiled") { ws =>
    setUp(ws)
    val (started, _, _) = ws.start()
    assert(ProjectCompileState.read(started, uncompiled) == ProjectCompileState.NotCompiled)
  }

  integrationTest("a freshly compiled project reads as Compiled(..., Verified(digest)) — the real compile wrote .zinc/compiled-from") { ws =>
    setUp(ws)
    val (started, commands, _) = ws.start()
    commands.compile(List(compiled)).discard()

    ProjectCompileState.read(started, compiled) match {
      case ProjectCompileState.Compiled(outputDir, analysisFile, CompiledFrom.Verified(digest)) =>
        assert(java.nio.file.Files.isDirectory(outputDir))
        assert(java.nio.file.Files.exists(analysisFile))
        assert(digest.hex.nonEmpty)
        succeed
      case other =>
        fail(s"expected Compiled(..., Verified(_)), got $other")
    }
  }

  integrationTest("the uncompiled project's sibling is unaffected: compiling one project does not write a record for another") { ws =>
    setUp(ws)
    val (started, commands, _) = ws.start()
    commands.compile(List(compiled)).discard()

    assert(ProjectCompileState.read(started, uncompiled) == ProjectCompileState.NotCompiled)
  }
}
