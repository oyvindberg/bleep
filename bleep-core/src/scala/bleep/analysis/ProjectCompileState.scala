package bleep.analysis

import bleep.{BleepException, ProjectDigest, Started}
import bleep.model.CrossProjectName

import java.nio.file.{Files, Path}

/** What state a project's compiled output is in, and — when compiled — what it was compiled from.
  *
  * Replaces the "does `classes/` have any file in it" idiom that was duplicated three times in `RemoteCache.scala` (`alreadyCompiled`, `notCompiledYet`, and
  * the sourcegen-output use of `hasAnyFile` — that third one stays, since sourcegen output has no compile-state concept at all; only the two *compile*-state
  * checks are this type's job). Those two conflated "never compiled" with "nothing to compile" — a project with zero source files reported as
  * uncompiled/uncacheable forever, since no compile could ever make its `classes/` directory non-empty. Distinguishing [[ProjectCompileState.NoSources]] from
  * [[ProjectCompileState.NotCompiled]] is the direct fix for that (#730 bug 2).
  */
sealed trait ProjectCompileState
object ProjectCompileState {

  /** `p` has no source files at all (after dropping nested roots, see [[CompileInputs.sourceRoots]]) — there is nothing to compile, so "not compiled" would be
    * a category error.
    */
  case object NoSources extends ProjectCompileState

  /** `p` has source files, but no successful compile has ever recorded its result — the `.zinc/analysis.zip` success artifact (Zinc, and ECJ-via-Zinc — see
    * `JavacProjectCompiler`/`CompileInputs.language`) does not exist.
    *
    * Also what a Kotlin project reports today, since Kotlin has no equivalent success artifact yet: its own marker is its own investigation (D7 in the
    * compiled-state-distribution plan — identifying kotlinc's real compile-completion hook in this codebase), deliberately out of scope here. A Kotlin project
    * therefore reads as [[NotCompiled]] even once it has genuinely compiled, until that lands — a known, named gap, not a silent one.
    */
  case object NotCompiled extends ProjectCompileState

  /** `p` has compiled at least once: `outputDir`/`analysisFile` exist on disk, and [[from]] says what — if anything — verified that output against `p`'s
    * current inputs.
    */
  final case class Compiled(outputDir: Path, analysisFile: Path, from: CompiledFrom) extends ProjectCompileState

  /** What a [[Compiled]] project's output was actually compiled from — the `.zinc/compiled-from` record, written by [[write]] after every real (non-noop)
    * compile finishes successfully.
    */
  sealed trait CompiledFrom
  object CompiledFrom {

    /** Compiled locally, by a real compile, from exactly the inputs that produced `digest` — the ordinary, trustworthy case. */
    final case class Verified(digest: ProjectDigest) extends CompiledFrom

    /** No `.zinc/compiled-from` record exists: this output predates the record's introduction, or `bleep clean` ran and nothing has compiled since. Not an
      * error — the honest answer when there is nothing on disk to assert anything from.
      */
    case object Unrecorded extends CompiledFrom

    /** Compiled from `commit`'s digest after an exact-digest remote-cache miss (`bleep remote-cache pull --unsafe-seed-ref`), never verified against `p`'s own
      * current inputs — only against Zinc's incremental invalidation running on top of a real content gap. Folds in what used to be the separate
      * `.zinc/unsafe-seed` marker as one case of this same ADT.
      */
    final case class UnsafeSeed(commit: String, digest: ProjectDigest) extends CompiledFrom
  }

  private def zincDir(targetDir: Path): Path = targetDir.resolve(".zinc")
  private def compiledFromFile(targetDir: Path): Path = zincDir(targetDir).resolve("compiled-from")
  private def analysisFile(targetDir: Path): Path = zincDir(targetDir).resolve("analysis.zip")

  /** Write `targetDir`'s `.zinc/compiled-from` record. Called once per project after every real (non-noop) compile finishes successfully — see
    * `ZincBridge.scala`'s analysis-save point and the BSP compile handler's result-mapping in `MultiWorkspaceBspServer.scala` that calls this right after.
    *
    * One line, space-separated, the same convention [[bleep.commands.RemoteCache]]'s `.zinc/unsafe-seed` marker already used — this supersedes it as of the
    * [[CompiledFrom.UnsafeSeed]] case, but the file format itself is new (`.zinc/compiled-from`, not `.zinc/unsafe-seed`) so a record this writes is never
    * confused with the old marker format by a reader that hasn't been updated yet.
    */
  def write(targetDir: Path, from: CompiledFrom): Unit = {
    val content = from match {
      case CompiledFrom.Verified(digest)           => s"verified ${digest.hex}\n"
      case CompiledFrom.Unrecorded                 => "unrecorded\n"
      case CompiledFrom.UnsafeSeed(commit, digest) => s"unsafe-seed $commit ${digest.hex}\n"
    }
    Files.createDirectories(zincDir(targetDir))
    Files.writeString(compiledFromFile(targetDir), content): Unit
  }

  /** Read `targetDir`'s `.zinc/compiled-from` record, or [[CompiledFrom.Unrecorded]] if none exists. A record that exists but cannot be parsed is a real
    * failure (corrupt state, or a future format this version doesn't know) — it throws rather than silently falling back to [[CompiledFrom.Unrecorded]], which
    * would hide the corruption from whatever reads this to decide if a cache entry can be trusted.
    */
  def readCompiledFrom(targetDir: Path): CompiledFrom = {
    val file = compiledFromFile(targetDir)
    if (!Files.exists(file)) CompiledFrom.Unrecorded
    else {
      val line = Files.readString(file).linesIterator.nextOption().getOrElse("")
      line.split(' ').toList match {
        case "verified" :: hex :: Nil              => CompiledFrom.Verified(ProjectDigest(hex))
        case "unrecorded" :: Nil                   => CompiledFrom.Unrecorded
        case "unsafe-seed" :: commit :: hex :: Nil => CompiledFrom.UnsafeSeed(commit, ProjectDigest(hex))
        case _                                     => throw new BleepException.Text(s"malformed $file: '$line'")
      }
    }
  }

  /** `p`'s current compile state — see the three cases above. Never throws for "ordinary" absence (no sources, never compiled); a malformed `compiled-from`
    * record is the one case this still lets propagate as a real failure, via [[readCompiledFrom]].
    */
  def read(started: Started, p: CrossProjectName): ProjectCompileState = {
    val sourceRoots = CompileInputs.sourceRoots(started, p)
    if (CompileInputs.sourceFiles(sourceRoots).isEmpty) NoSources
    else {
      val projectPaths = started.projectPaths(p)
      val analysis = analysisFile(projectPaths.targetDir)
      if (!Files.exists(analysis)) NotCompiled
      else Compiled(projectPaths.compilerOutput, analysis, readCompiledFrom(projectPaths.targetDir))
    }
  }
}
