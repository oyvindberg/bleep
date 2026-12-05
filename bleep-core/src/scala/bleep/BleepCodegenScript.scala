package bleep

import bleep.rewrites.BuildRewrite

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

abstract class BleepCodegenScript(val scriptName: String) {
  // can override this in subclass
  val rewrites: List[BuildRewrite] = Nil

  val ThisClassName = getClass.getName.split('$').head

  case class Target(project: model.CrossProjectName, sources: Path, resources: Path)

  def main(args: Array[String]): Unit = {
    val (preOpts, restArgs) = PreBootstrapOpts.parse(args.toList)
    val (codegenOpts, restArgs2) = CodegenOpts.parse(restArgs)

    bootstrap.forScript(scriptName, preOpts.toLoggingOpts, rewrites) { (started, commands) =>
      val dotBleepDir = started.buildPaths.dotBleepDir
      // A unique component, not just this process's pid: pids get reused by the OS, and two forks of the SAME script (racing across two daemons, or this
      // daemon and a concurrent `bleep sourcegen` CLI invocation) can be live at once with no process-level way to tell them apart. Before this, both forks'
      // temp dirs collided on `.../generated-sources-tmp/<project>/<ThisClassName>` with no component naming the run at all: fork A's `finally` block below
      // deletes its temp dir on ITS OWN completion, including while fork B (sharing the same path) is still mid-write or about to read it to sync into the
      // real directory — fork B's `readDirFiles(tempDir)` then sees an empty map, and `syncDir`'s `DeleteUnknowns.Yes` deletes every real file it finds,
      // having been told the fork produced nothing. This is finding 9's most concrete failure mode. A per-invocation UUID makes that collision impossible:
      // every fork, however many are concurrently live, owns a temp dir no other fork will ever touch.
      val runId = java.util.UUID.randomUUID().toString

      // Compute real and temp targets for each project
      val realAndTempTargets = codegenOpts.projectNames.map { projectName =>
        val realSources = started.buildPaths.generatedSourcesDir(projectName, ThisClassName)
        val realResources = started.buildPaths.generatedResourcesDir(projectName, ThisClassName)
        val tempSources = dotBleepDir / "generated-sources-tmp" / runId / projectName.value / ThisClassName
        val tempResources = dotBleepDir / "generated-resources-tmp" / runId / projectName.value / ThisClassName
        (projectName, realSources, realResources, tempSources, tempResources)
      }

      // Pass temp targets to script so it writes there instead of real dirs
      val tempTargets = realAndTempTargets.map { case (projectName, _, _, tempSources, tempResources) =>
        Target(projectName, tempSources, tempResources)
      }

      try {
        run(started, commands, tempTargets, restArgs2)

        // Sync temp -> real for each target, preserving timestamps of unchanged files. No stamp file written here any more (finding 6): staleness is
        // decided by content digest (see SourcegenState/Digests.generator), recorded by the daemon outside these directories entirely, never by anything
        // living inside generated-sources/generated-resources. A `.sourcegen-stamp` file left over from an older bleep version is harmless and ignored —
        // it is simply never read.
        realAndTempTargets.foreach { case (_, realSources, realResources, tempSources, tempResources) =>
          syncDir(tempSources, realSources)
          syncDir(tempResources, realResources)
        }
      } finally
        // Clean up temp dirs
        realAndTempTargets.foreach { case (_, _, _, tempSources, tempResources) =>
          deleteIfExists(tempSources)
          deleteIfExists(tempResources)
        }
    }
  }

  private def readDirFiles(dir: Path): Map[RelPath, Array[Byte]] =
    if (Files.isDirectory(dir)) {
      val stream = Files.walk(dir)
      try
        stream
          .iterator()
          .asScala
          .filter(Files.isRegularFile(_))
          .map { file =>
            RelPath.relativeTo(dir, file) -> Files.readAllBytes(file)
          }
          .toMap
      finally
        stream.close()
    } else {
      Map.empty
    }

  private def syncDir(tempDir: Path, realDir: Path): Unit = {
    val fileMap = readDirFiles(tempDir)
    FileSync.syncBytes(realDir, fileMap, FileSync.DeleteUnknowns.Yes(None), soft = true): Unit
  }

  private def deleteIfExists(dir: Path): Unit =
    if (Files.isDirectory(dir)) {
      val stream = Files.walk(dir)
      try
        stream.sorted(java.util.Comparator.reverseOrder[Path]()).forEach(p => Files.deleteIfExists(p): Unit)
      finally
        stream.close()
    }

  def run(started: Started, commands: Commands, targets: List[Target], args: List[String]): Unit
}
