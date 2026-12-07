package bleep

import scala.jdk.CollectionConverters.*

import java.nio.file.{Files, Path}

/** Whether a `sourcegen:` declaration's generated output, as consumed by one project, is safe to use as-is — decided purely by content digest (D2 in the
  * compiled-state-distribution plan), never by mtime. See [[Digests.generator]] for exactly what the digest covers.
  *
  * [[Fresh]] means: a digest was recorded for this `(consumer, script)` pair and it matches the generator's current [[GeneratorDigest]], AND whether the
  * declared output directories hold any files hasn't *regressed* since that digest was recorded. That second half is deliberately a comparison against the
  * PREVIOUS observation, not a blanket "must hold at least one file": a `BleepCodegenScript` is free to never touch `Target.sources`/`Target.resources` at all
  * and write its real output somewhere else entirely under the project's own build directory (`bleep.plugin.quarkus.QuarkusTestModelGen` does exactly this —
  * its real output is `<target-dir>/quarkus/test-app-model.dat`, and its declared `generated-sources`/`generated-resources` directories are empty by design,
  * every single run, forever). A rule that required non-empty output unconditionally would report every one of that script's compiles as [[OutputMissing]] from
  * the very first run — not a version-skew finding, a permanent false positive wrongly blocking a correctly-working build. Comparing against the PRIOR
  * observation instead only fires when something that used to produce output stops producing it while its digest says nothing about its declared inputs changed
  * — which is the actual, catchable shape of the version-skew hazard D6 targets (the forked script's `bleep-core` and the daemon's disagreeing about where
  * `generatedSourcesDir`/`generatedResourcesDir` point, so real content lands somewhere the daemon's own path computation will never look). A declaration's
  * FIRST EVER run gets no such baseline to regress from, so a version-skewed setup that has never once worked is not caught by this check — no worse than
  * before this existed, and the project then fails loudly downstream at actual compile time instead ("cannot resolve ...").
  *
  * Every other outcome is a [[Stale]], naming which of the three didn't hold — there is deliberately no single catch-all "needs to run" case, because
  * [[OutputMissing]] and [[InputsChanged]] call for different log messages (one says "nothing happened that should have invalidated this — something is wrong",
  * the other says "this is working as intended").
  *
  * ==Why this replaces mtime entirely (#724-B)==
  *
  * The mechanism this replaces (`SourceGenRunner.projectsNeedingRegeneration`/`mostRecentFile`) compared `lastModifiedTime` across input and output files.
  * `git worktree add` resets every file's mtime to checkout time, and `CloneDir`'s copy strategies preserve the *source's* old mtimes — so a worktree's
  * freshly-cloned generated output could look older, or newer, than the real sources that produced it, with no relationship to whether the content actually
  * changed. Comparing [[GeneratorDigest]] values has no mtime anywhere in it, so this question has one answer regardless of how the files on disk got there.
  */
sealed trait SourcegenState
object SourcegenState {
  final case class Fresh(digest: GeneratorDigest) extends SourcegenState

  sealed trait Stale extends SourcegenState

  /** Never run for this `(consumer, script)` pair — including the common case of a project added to a `sourcegen:` declaration for the first time. */
  case object NoRecord extends Stale

  /** A record exists but does not match the generator's current digest: the script project's own content, one of its declared `inputs` projects, or a
    * `sourceGlobs` directory changed since the record was written.
    */
  final case class InputsChanged(recorded: GeneratorDigest, current: GeneratorDigest) extends Stale

  /** The record matches the generator's current digest, but output that was PRESENT when that record was written is no longer there. The record is therefore
    * not proof the output is actually there any more — either the generator silently wrote somewhere else on a later run (the version-skew hazard D6 exists to
    * catch), or the output was deleted out from under a stale record (a failed run's cleanup, a hand-edit, `bleep clean`). See the class doc comment for why
    * this is a regression check against the prior observation, not a blanket "must be non-empty" rule.
    */
  case object OutputMissing extends Stale

  /** One generator declaration's persisted record: the digest it was last verified against, and whether its declared output held any files at that time — the
    * baseline [[OutputMissing]] compares the current observation against.
    */
  private[bleep] final case class Record(digest: GeneratorDigest, hadOutput: Boolean)

  /** Where one generator declaration's record lives, keyed by the consuming project and the script's main class: `.bleep/projects/<cross>/sourcegen-state/
    * <main>`. Deliberately *outside* `generated-sources`/`generated-resources` (finding 6): [[FileSync.DeleteUnknowns.Yes]] — what [[BleepCodegenScript]]'s
    * `syncDir` runs on every generator run — deletes anything under those directories that isn't in the file map it was just given, which used to include the
    * old `.sourcegen-stamp` marker that lived inside them. Every run therefore deleted and recreated that marker even when the generator's real output was
    * byte-identical, bumping the directory's own mtime for no reason a human would call a change. Living outside the synced directories means `FileSync` never
    * touches this file at all, so there is nothing left to retouch or preserve in place.
    */
  def recordFile(buildPaths: BuildPaths, ref: SourcegenRef): Path =
    buildPaths.crossProjectDir(ref.consumer) / "sourcegen-state" / ref.script.main

  /** The digest-always staleness decision (D2). Computes `ref`'s current [[GeneratorDigest]] via `digests` — which, being [[Digests]], touches only
    * `ref.script.project`'s own transitive dependency closure plus `ref`'s declared `inputs` and `sourceGlobs`, never the rest of the build — and compares it
    * against the on-disk record. See the class doc comment for exactly what counts as [[OutputMissing]].
    *
    * `consumerPaths` is `ref.consumer`'s own [[ProjectPaths]] — not derivable from `ref` alone, since nothing in [[SourcegenRef]] carries path information.
    */
  def read(buildPaths: BuildPaths, consumerPaths: ProjectPaths, digests: Digests, ref: SourcegenRef): Either[DigestError, SourcegenState] =
    digests.generator(ref).map { current =>
      readRecord(buildPaths, ref) match {
        case None                                                                => NoRecord
        case Some(r) if r.digest != current                                      => InputsChanged(r.digest, current)
        case Some(r) if r.hadOutput && !outputPresent(consumerPaths, ref.script) => OutputMissing
        case Some(_)                                                             => Fresh(current)
      }
    }

  /** Whether `script`'s declared output directories, as resolved for one consumer's [[ProjectPaths]], hold at least one file. Used both to decide
    * [[OutputMissing]] (as a comparison against the PRIOR recorded value, see the class doc) and to decide what to record after a run — never on its own as
    * "this run is wrong".
    */
  private[bleep] def outputPresent(consumerPaths: ProjectPaths, script: model.ScriptDef): Boolean = {
    val dirs = List(consumerPaths.sourcesDirs.generated.get(script), consumerPaths.resourcesDirs.generated.get(script)).flatten
    dirs.nonEmpty && dirs.exists(containsAnyFile)
  }

  private def containsAnyFile(dir: Path): Boolean =
    Files.isDirectory(dir) && {
      val stream = Files.walk(dir)
      try stream.iterator().asScala.exists(Files.isRegularFile(_))
      finally stream.close()
    }

  private[bleep] def readRecord(buildPaths: BuildPaths, ref: SourcegenRef): Option[Record] = {
    val f = recordFile(buildPaths, ref)
    if (!Files.isRegularFile(f)) None
    else
      Files.readAllLines(f).asScala.toList match {
        case hexLine :: rest => Some(Record(GeneratorDigest(hexLine.trim), rest.headOption.contains("hadOutput=true")))
        case Nil             => None
      }
  }

  /** The daemon's own process, or another command run from the same `bleep` binary (D6) — never the forked sourcegen script itself, which is exactly the
    * component whose version might disagree about where that output belongs. Records that `ref`'s output now reflects `digest`, and whether it held any files
    * at the moment this was written. Callers must pass the independently-observed [[outputPresent]] value (or an equivalent directory check against the SAME
    * paths the write that produced the output actually used) — never speculatively. [[bleep.bsp.SourceGenRunner]] calls this after a real generator run;
    * [[bleep.commands.RemoteCache.pullSourcegenOutputs]] calls this after unpacking a cache hit, so the pulled output doesn't read as [[NoRecord]] and force an
    * unnecessary rerun on the very next compile.
    */
  def record(buildPaths: BuildPaths, ref: SourcegenRef, digest: GeneratorDigest, hadOutput: Boolean): Unit = {
    val f = recordFile(buildPaths, ref)
    Files.createDirectories(f.getParent)
    Files.writeString(f, s"${digest.hex}\nhadOutput=$hadOutput\n"): Unit
  }

  /** Remove `ref`'s record. Called when a run fails and its generated output is deleted as part of cleanup — leaving the old record in place would describe
    * output that no longer exists, so the next request must see [[NoRecord]] rather than compare against it.
    */
  def deleteRecord(buildPaths: BuildPaths, ref: SourcegenRef): Unit =
    Files.deleteIfExists(recordFile(buildPaths, ref)): Unit
}
