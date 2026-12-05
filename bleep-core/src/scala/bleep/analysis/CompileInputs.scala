package bleep.analysis

import bleep.{model, ResolvedProject, Started, Usage}

import java.nio.file.{Files, Path}
import scala.jdk.StreamConverters.*

/** The one shared source-walk, transitive-dependency-analysis lookup, and language-detection helper for everything downstream of a project's resolved model —
  * used both by the real Zinc compile path and by the BSP dispatch layer's noop pre-check, so the two can never quietly disagree about what counts as "this
  * project's sources" or "this project's language" the way they used to.
  *
  * Replaces `MultiWorkspaceBspServer.computeDependencyAnalyses` and `ZincBridge.collectSources` — both of which are now thin callers of [[dependencyAnalyses]]
  * and [[sourceFiles]] respectively.
  */
object CompileInputs {

  /** A project's source directories, with any directory nested under another dropped (walking the ancestor already covers it) — the same normalization
    * [[ZincBridge.checkNoopFromDirs]] already applies to what it's handed, exposed here so every caller that assembles a project's source set starts from the
    * same, already-deduplicated answer.
    */
  def sourceRoots(started: Started, p: model.CrossProjectName): Set[Path] =
    NoopManifestStore.removeNestedDirs(started.projectPaths(p).sourcesDirs.all(Usage.Compile))

  /** Every `.scala`/`.java` file under `roots` (deduplicating nested roots itself, so a caller may pass raw, undeduplicated directories). Mirrors what
    * `ZincBridge.collectSources` used to do directly, minus the final wrap into a Zinc `VirtualFile` — that stays a `ZincBridge`-local concern, since
    * `bleep-core` has no reason to depend on Zinc's types.
    */
  def sourceFiles(roots: Set[Path]): Array[Path] = {
    val dirs = NoopManifestStore.removeNestedDirs(roots)
    dirs.toArray.flatMap { srcDir =>
      if (Files.isDirectory(srcDir))
        scala.util
          .Using(Files.walk(srcDir)) { stream =>
            stream.toScala(List).filter(p => Files.isRegularFile(p) && (p.toString.endsWith(".scala") || p.toString.endsWith(".java"))).toArray
          }
          .getOrElse(Array.empty[Path])
      else if (Files.exists(srcDir) && (srcDir.toString.endsWith(".scala") || srcDir.toString.endsWith(".java")))
        Array(srcDir)
      else
        Array.empty[Path]
    }
  }

  /** Zinc analysis files for every one of `p`'s transitive compile-time dependencies that has actually compiled at least once — keyed by that dependency's own
    * output directory, which is how Zinc looks a dependency's analysis up to detect cross-project API changes. A dependency with no analysis file yet (never
    * compiled) is left out rather than failing: Zinc treats a missing entry as "no information", not as an error, and the DAG already guarantees a dependency
    * compiles before its dependents are even asked about this.
    */
  def dependencyAnalyses(started: Started, p: model.CrossProjectName): Map[Path, Path] =
    started.build
      .transitiveDependenciesFor(p)
      .keySet
      .flatMap { dep =>
        val depOutputDir = started.projectPaths(dep).classes
        val depAnalysisFile = started.buildPaths.variantBuildDir(dep).resolve(".zinc").resolve("analysis.zip")
        if (Files.exists(depAnalysisFile)) Some(depOutputDir -> depAnalysisFile) else None
      }
      .toMap

  /** The Zinc-facing language `p` presents for compilation, or `None` when `p` isn't Zinc-backed at all (any Kotlin variant — those have their own compiler and
    * their own incremental state, not Zinc's).
    *
    * A genuinely mixed Scala/Java project maps straight through ([[ProjectLanguage.fromResolvedScalaJava]]). A Java-only project is converted to a synthetic
    * `ScalaJava` with no Scala sources and the real toolchain's Scala version — the exact conversion `JavacProjectCompiler.compile` already applies before
    * handing a Java-only project to `ZincBridge.compile`, duplicated here as the one place that conversion happens rather than left to get out of sync a second
    * time. That is what lets a Java-only or ECJ project use the same `ZincBridge.isNoop`/noop-manifest machinery a mixed Scala/Java project does: Zinc does not
    * know or care that there is no Scala source to compile.
    *
    * `apFlags` are appended to `javaOptions` on either branch — the extra `-A<k>=<v>` flags an annotation-processor plan resolved for this project, which the
    * options hash this feeds into (`NoopManifestStore.computeOptionsHash`) must see or a changed `-A` flag would go undetected.
    */
  def language(started: Started, p: model.CrossProjectName, apFlags: List[String]): Option[ProjectLanguage.ScalaJava] = {
    val resolved = started.resolvedProject(p)
    val ecjVersion = started.build.explodedProjects(p).java.flatMap(_.ecjVersion).map(_.version)
    languageFor(resolved, ecjVersion, apFlags)
  }

  /** The pure classification [[language]] delegates to, taking the two pieces of `started` it actually reads rather than `started` itself — exposed so the
    * classification itself (in particular: that a Java-only `ResolvedProject` is converted rather than dropped) can be unit-tested directly against a
    * hand-built [[ResolvedProject]], without needing a full [[Started]].
    */
  private[analysis] def languageFor(resolved: ResolvedProject, ecjVersion: Option[String], apFlags: List[String]): Option[ProjectLanguage.ScalaJava] =
    ProjectLanguage.fromResolvedScalaJava(resolved, ecjVersion) match {
      case Some(scalaJava) => Some(scalaJava.copy(javaOptions = scalaJava.javaOptions ++ apFlags))
      case None            =>
        resolved.language match {
          case javaLang: ResolvedProject.Language.Java =>
            Some(
              ProjectLanguage.ScalaJava(
                scalaVersion = model.Versions.ZincScala,
                scalaOptions = List.empty,
                javaOptions = javaLang.options ++ apFlags,
                ecjVersion = ecjVersion,
                compileOrder = model.CompileOrder.JavaThenScala,
                compilerProject = None
              )
            )
          case _ => None
        }
    }
}
