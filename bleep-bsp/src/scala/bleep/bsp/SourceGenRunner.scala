package bleep.bsp

import bleep.*
import bleep.bsp.protocol.KillReason
import bleep.internal.jvmRunCommand
import bleep.model.{CrossProjectName, ScriptDef}
import cats.effect.{Deferred, IO, Resource}
import cats.syntax.all.*

import java.nio.file.{Files, Path}
import java.util.concurrent.ConcurrentHashMap
import scala.collection.mutable
import scala.concurrent.duration.DurationInt

/** Runs sourcegen scripts before compilation.
  *
  * This integrates source generation into bleep-bsp's compilation pipeline:
  *   - Detects which projects have sourcegen scripts
  *   - Compiles script projects (and their dependencies)
  *   - Runs scripts to generate sources
  *   - Decides staleness via content digest, never mtime — see [[SourcegenState]]
  */
object SourceGenRunner {

  /** Lock-wait timeout for [[SourcegenLock]], same value as every other lock in this surface (D9) — see `MultiWorkspaceBspServer.lockTimeout`. */
  private val lockTimeout = 5.minutes

  /** Lines every JVM may print to stderr that say nothing about why a script failed.
    *
    * These appear on successful runs too. A script that emits them and then dies for an unrelated reason had its five-line `sun.misc.Unsafe` preamble reported
    * as the crash, which is both useless and actively misleading — it reads like the cause.
    */
  private val JvmNoise: List[String] =
    List("WARNING: ", "OpenJDK 64-Bit Server VM warning:", "Java HotSpot(TM) ", "Picked up JAVA_TOOL_OPTIONS", "Picked up _JAVA_OPTIONS")

  private[bsp] def meaningfulStderr(stderr: String): Option[String] = {
    val kept = stderr.linesIterator.filterNot(l => JvmNoise.exists(l.trim.startsWith)).map(_.stripTrailing).filter(_.nonEmpty).toList
    if (kept.isEmpty) None else Some(kept.mkString("\n"))
  }

  /** How many trailing lines of each stream a failure message carries.
    *
    * Why a script died is in the last things it said: its final log lines, or the deepest `Caused by:` of a stack trace, which the JVM prints last. Forty lines
    * holds a typical exception with its root cause and a few frames, while keeping the message — which goes into the build summary, the run's history and the
    * server log — bounded for a generator that logs thousands of lines before failing.
    */
  private[bsp] val TailLines = 40

  /** The last [[TailLines]] non-blank lines of `text`, labelled with how much was dropped. None when there is nothing to show. */
  private[bsp] def tail(label: String, text: String): Option[String] = {
    val all = text.linesIterator.map(_.stripTrailing).filter(_.nonEmpty).toVector
    if (all.isEmpty) None
    else {
      val kept = all.takeRight(TailLines)
      val header = if (kept.size < all.size) s"$label (last ${kept.size} of ${all.size} lines):" else s"$label:"
      Some((header +: kept).mkString("\n"))
    }
  }

  /** Describe a signal death WITHOUT claiming to know who sent it.
    *
    * This used to assert "sent by the OS, not by the script or by bleep ... almost always the kernel reclaiming memory under pressure". That was wrong, and
    * confidently wrong: the actual killer was bleep's own daemon-wide `killAllChildProcesses`, reaping other clients' forks on any disconnect. A user measured
    * the victim at a flat 160MB RSS with 8GB free while the message insisted it was memory pressure.
    *
    * SIGKILL is not attributable from the signal alone — bleep's own `destroyForcibly` and the kernel's OOM killer are indistinguishable at this level. So
    * state what is known, list the candidates, and let the reader check rather than sending them somewhere specific on our guess.
    */
  private[bsp] def describeSignal(signal: Int): String =
    signal match {
      case 9 =>
        "killed by SIGKILL — something outside the script terminated it. SIGKILL carries no attribution, so the candidates are: the OS reclaiming memory " +
          "(check the system log for a memory-pressure kill), another process killing it, or bleep itself. If the fork was small and the machine had memory " +
          "free, it was not an OOM"
      case 11    => "killed by SIGSEGV — the JVM crashed; look for an hs_err_pid*.log"
      case other => s"killed by signal $other"
    }

  /** How a failed sourcegen is reported.
    *
    * The *cause* leads — exit code or signal — because that is the one thing we always know and, for a signal death, the only thing that explains anything. The
    * script's own output follows as clearly-labelled context: the tail of stdout, where bleep scripts log, and the tail of stderr with the JVM's routine
    * preamble stripped. Previously only stderr was kept, so a script that logged its reason and exited 1 was reported as failing with no explanation at all;
    * and before that, stderr was preferred over the cause whenever it was non-empty.
    */
  private[bsp] def failureMessage(scriptMain: String, cause: String, stdout: String, stderr: String): String =
    forkFailureMessage(s"Sourcegen $scriptMain", cause, stdout, stderr)

  /** [[failureMessage]] for any forked script, `what` naming it (`Sourcegen x.Main`, `Post-compile x.Main for p`). */
  private[bsp] def forkFailureMessage(what: String, cause: String, stdout: String, stderr: String): String = {
    val sections = List(tail("stdout", stdout), meaningfulStderr(stderr).flatMap(tail("stderr", _))).flatten
    if (sections.isEmpty) s"$what failed: $cause (no output beyond routine JVM warnings)"
    else (s"$what failed: $cause" :: sections).mkString("\n")
  }

  /** Listener for sourcegen progress events */
  trait SourceGenListener {
    def onScriptStarted(scriptMain: String, forProjects: List[String]): Unit
    def onScriptFinished(scriptMain: String, success: Boolean, durationMs: Long, error: Option[String]): Unit
    def onLog(message: String, isError: Boolean): Unit
  }

  object SourceGenListener {
    val noop: SourceGenListener = new SourceGenListener {
      def onScriptStarted(scriptMain: String, forProjects: List[String]): Unit = ()
      def onScriptFinished(scriptMain: String, success: Boolean, durationMs: Long, error: Option[String]): Unit = ()
      def onLog(message: String, isError: Boolean): Unit = ()
    }
  }

  case class ScriptToRun(
      script: ScriptDef.Main,
      forProjects: Set[CrossProjectName]
  )

  case class SourceGenResult(
      scriptsRun: Int,
      scriptsSkipped: Int,
      failures: List[String]
  ) {
    def isSuccess: Boolean = failures.isEmpty
  }

  /** Find all sourcegen scripts for the given projects.
    *
    * @param started
    *   the loaded build
    * @param projects
    *   projects being compiled
    * @return
    *   map of script -> projects that use it
    */
  def findScripts(
      started: Started,
      projects: Set[CrossProjectName]
  ): Map[ScriptDef.Main, Set[CrossProjectName]] = {
    val result = mutable.Map.empty[ScriptDef.Main, Set[CrossProjectName]]

    projects.foreach { projectName =>
      started.build.explodedProjects.get(projectName).foreach { project =>
        project.sourcegen.values.foreach { case script: ScriptDef.Main =>
          val existing = result.getOrElse(script, Set.empty)
          result(script) = existing + projectName
        }
      }
    }

    result.toMap
  }

  /** Get all script projects and their transitive dependencies.
    *
    * These need to be compiled before running scripts.
    */
  def scriptProjectsWithDeps(
      started: Started,
      scripts: Iterable[ScriptDef.Main]
  ): Set[CrossProjectName] = {
    val scriptProjects = scripts.map(_.project).toSet
    val allDeps = scriptProjects.flatMap { scriptProject =>
      started.build.transitiveDependenciesFor(scriptProject).keySet + scriptProject
    }
    allDeps
  }

  /** The digest-always staleness decision (D2): for each of `forProjects`, compares the generator's current [[GeneratorDigest]] (via `digests`, scoped to
    * `script.project`'s own transitive dependency closure plus `script`'s declared `inputs`/`sourceGlobs` — never the rest of the build) against the
    * `.bleep/projects/.../sourcegen-state` record, and confirms the declared output is actually present on disk. See [[SourcegenState]].
    *
    * Returns every project found [[SourcegenState.Stale]] for any reason. A [[DigestError.FileVanished]] while hashing aborts the whole check: a vanished file
    * means the comparison cannot be trusted for ANY of `forProjects` in this request (D4 — the caller decides what this means, rather than it falling through a
    * generic error channel; here it means "don't guess, report and let the next request retry").
    */
  private[bsp] def staleConsumers(
      buildPaths: BuildPaths,
      digests: Digests,
      script: ScriptDef.Main,
      forProjects: Set[CrossProjectName],
      pathsFor: CrossProjectName => ProjectPaths
  ): Either[DigestError, Set[CrossProjectName]] =
    forProjects.toList.foldLeft[Either[DigestError, Set[CrossProjectName]]](Right(Set.empty)) { (acc, p) =>
      acc.flatMap { stale =>
        SourcegenState.read(buildPaths, pathsFor(p), digests, SourcegenRef(p, script)).map {
          case _: SourcegenState.Fresh => stale
          case _: SourcegenState.Stale => stale + p
        }
      }
    }

  /** [[staleConsumers]], resolving paths through `started` — the entry point every production caller uses. */
  def projectsNeedingRegeneration(
      started: Started,
      digests: Digests,
      script: ScriptDef.Main,
      forProjects: Set[CrossProjectName]
  ): Either[DigestError, Set[CrossProjectName]] =
    staleConsumers(started.buildPaths, digests, script, forProjects, started.projectPaths)

  /** Run sourcegen scripts.
    *
    * This:
    *   1. Compiles script projects via the provided compile function
    *   2. Runs each script that needs regeneration
    *   3. Returns result indicating success/failure
    *
    * @param started
    *   the loaded build
    * @param digests
    *   one [[Digests]] instance for this whole request — see its class doc for why it must be shared, not rebuilt per script
    * @param scripts
    *   scripts to run and their target projects
    * @param compileProjects
    *   function to compile a set of projects
    * @param killSignal
    *   signal to abort
    * @param listener
    *   for progress events
    * @return
    *   result of source generation
    */
  def runScripts(
      started: Started,
      digests: Digests,
      scripts: Map[ScriptDef.Main, Set[CrossProjectName]],
      compileProjects: Set[CrossProjectName] => IO[Boolean],
      killSignal: Deferred[IO, KillReason],
      listener: SourceGenListener
  ): IO[SourceGenResult] =
    if (scripts.isEmpty) {
      IO.pure(SourceGenResult(0, 0, Nil))
    } else {
      // Filter to scripts that need to run
      val staleByScript: Either[DigestError, List[ScriptToRun]] =
        scripts.toList.foldLeft[Either[DigestError, List[ScriptToRun]]](Right(Nil)) { case (acc, (script, forProjects)) =>
          acc.flatMap { soFar =>
            projectsNeedingRegeneration(started, digests, script, forProjects).map { stale =>
              if (stale.nonEmpty) soFar :+ ScriptToRun(script, stale) else soFar
            }
          }
        }

      staleByScript match {
        case Left(DigestError.FileVanished(path)) =>
          IO.pure(SourceGenResult(0, 0, List(s"could not determine sourcegen staleness: $path vanished while hashing")))
        case Right(Nil) =>
          listener.onLog("All sourcegen outputs up to date, skipping", false)
          IO.pure(SourceGenResult(0, scripts.size, Nil))
        case Right(scriptsNeedingRun) =>
          // Compile script projects first
          val allScriptProjects = scriptProjectsWithDeps(started, scriptsNeedingRun.map(_.script))

          for {
            compileSuccess <- compileProjects(allScriptProjects)
            result <-
              if (!compileSuccess) {
                IO.pure(SourceGenResult(0, 0, List("Failed to compile sourcegen script projects")))
              } else {
                // Run each script
                runScriptsSequentially(started, digests, scriptsNeedingRun, killSignal, listener).map { failures =>
                  SourceGenResult(scriptsNeedingRun.size, scripts.size - scriptsNeedingRun.size, failures)
                }
              }
          } yield result
      }
    }

  private def runScriptsSequentially(
      started: Started,
      digests: Digests,
      scripts: List[ScriptToRun],
      killSignal: Deferred[IO, KillReason],
      listener: SourceGenListener
  ): IO[List[String]] =
    scripts.foldLeft(IO.pure(List.empty[String])) { case (accIO, scriptToRun) =>
      accIO.flatMap { acc =>
        // Routed through `runOne` (not `runSingleScriptLocked` directly) so this legacy path takes the same semaphore + SourcegenLock + re-check-under-lock
        // discipline as the production `makeSourcegenHandler` path, rather than quietly diverging from it.
        runOne(started, digests, scriptToRun.script, scriptToRun.forProjects, regardless = Set.empty, killSignal, listener).map {
          case None        => acc
          case Some(error) => acc :+ error
        }
      }
    }

  /** Per-script semaphores to prevent concurrent runs of the same sourcegen script.
    *
    * When multiple BSP operations (compile, test) run concurrently and both need the same sourcegen script, the semaphore ensures only one runs it. The second
    * waiter re-checks the digest under the semaphore and skips if the first run already produced fresh outputs.
    *
    * Uses cats-effect Semaphore instead of ReentrantLock because IO fibers can switch threads between lock/unlock, causing IllegalMonitorStateException with
    * ReentrantLock.
    *
    * Keyed on `(workspace, scriptProject, mainClass)`, not `(scriptProject, mainClass)` alone (finding 9's same-process half): two different script projects
    * can legitimately share a main-class name, and two *different workspaces* (two worktrees, two daemons sharing nothing else, or even one daemon serving
    * both) must not serialize on each other just because they happen to declare the same script project name. This semaphore is JVM-local and is pure
    * efficiency — it does nothing across processes, which is exactly what [[SourcegenLock]] (a real file lock) exists to cover below.
    */
  private case class ScriptKey(workspace: Path, scriptProject: CrossProjectName, mainClass: String)

  private val scriptSemaphores = new ConcurrentHashMap[ScriptKey, cats.effect.std.Semaphore[IO]]()

  private def getScriptSemaphore(key: ScriptKey): IO[cats.effect.std.Semaphore[IO]] =
    IO.delay(scriptSemaphores.get(key)).flatMap {
      case null =>
        cats.effect.std.Semaphore[IO](1).flatMap { sem =>
          IO.delay {
            val existing = scriptSemaphores.putIfAbsent(key, sem)
            if (existing != null) existing else sem
          }
        }
      case existing => IO.pure(existing)
    }

  /** Delete generated source/resource directories AND the [[SourcegenState]] record on failure.
    *
    * When sourcegen fails, stale generated sources from a previous successful run can cause confusing compilation errors on the next build attempt (e.g. Java
    * `record` keyword errors when old generated Java sources get fed to kotlinc). Deleting the directories ensures the next build either re-runs sourcegen or
    * fails cleanly with "no sources" — and deleting the record ensures the next staleness check sees [[SourcegenState.NoRecord]] rather than comparing against
    * a digest describing output that no longer exists.
    */
  private def deleteGeneratedSourcesAndRecord(
      started: Started,
      script: ScriptDef.Main,
      forProjects: Set[CrossProjectName]
  ): Unit =
    forProjects.foreach { projectName =>
      val projectPaths = started.projectPaths(projectName)
      val dirs = Array(
        projectPaths.sourcesDirs.generated.get(script),
        projectPaths.resourcesDirs.generated.get(script)
      ).flatten

      dirs.foreach { dir =>
        if (Files.exists(dir)) {
          deleteRecursively(dir)
        }
      }
      SourcegenState.deleteRecord(started.buildPaths, SourcegenRef(projectName, script))
    }

  private def deleteRecursively(path: Path): Unit = {
    import scala.jdk.CollectionConverters.*
    if (Files.isDirectory(path)) {
      val stream = Files.list(path)
      try stream.iterator().asScala.foreach(deleteRecursively)
      finally stream.close()
    }
    Files.deleteIfExists(path): Unit
  }

  /** Run a single sourcegen script as a discrete step (caller provides the script project + its deps already compiled).
    *
    * Digest-based short-circuit (D2): if all target projects are already [[SourcegenState.Fresh]], returns `None` without forking.
    *
    * Guarded by a per-script semaphore so two concurrent DAG executions in this JVM that happen to share a script don't fork it twice. When the second waiter
    * gets the semaphore it re-checks the digest — if the first caller already produced fresh output, the second skips. Across processes (two daemons, or this
    * daemon and a `bleep sourcegen` CLI invocation), [[SourcegenLock]] inside [[runSingleScriptLocked]] is what actually excludes a concurrent run — this
    * semaphore is a same-process optimization only.
    *
    * `regardless` are consumers to regenerate even when up to date — those `bleep sourcegen` named, since asking for it is the way to rerun a generator whose
    * real inputs (git state, the network) a content digest cannot see. The rest of `forProjects` regenerate only when stale. A compile passes none.
    *
    * Returns `None` on success, `Some(error)` on failure. Never throws.
    */
  def runOne(
      started: Started,
      digests: Digests,
      script: ScriptDef.Main,
      forProjects: Set[CrossProjectName],
      regardless: Set[CrossProjectName],
      killSignal: Deferred[IO, KillReason],
      listener: SourceGenListener
  ): IO[Option[String]] =
    getScriptSemaphore(ScriptKey(started.buildPaths.buildDir, script.project, script.main)).flatMap { sem =>
      sem.permit.use { _ =>
        projectsNeedingRegeneration(started, digests, script, forProjects) match {
          case Left(DigestError.FileVanished(path)) =>
            val error = s"Sourcegen ${script.main}: could not determine staleness — $path vanished while hashing; this request should be retried"
            listener.onLog(error, true)
            IO.pure(Some(error))
          case Right(stale) =>
            val stillNeeded = stale ++ forProjects.intersect(regardless)
            if (stillNeeded.isEmpty) {
              listener.onLog(s"Sourcegen ${script.main} already up to date", false)
              IO.pure(None)
            } else {
              runSingleScriptLocked(started, digests, ScriptToRun(script, stillNeeded), killSignal, listener)
            }
        }
      }
    }

  /** One [[SourcegenLock]], Exclusive, per consumer in `consumers` — sorted by project name so two overlapping lock sets can never deadlock against each other,
    * the same discipline [[bleep.bsp.MultiWorkspaceBspServer]]'s own project-lock acquisition uses.
    */
  private def sourcegenLocks(buildPaths: BuildPaths, consumers: Set[CrossProjectName], operation: String): Resource[IO, Unit] =
    consumers.toList.sortBy(_.value).foldLeft(Resource.pure[IO, Unit](())) { (acc, consumer) =>
      acc.flatMap(_ => SourcegenLock.acquire(buildPaths, consumer, ProjectLock.LockMode.Exclusive, lockTimeout, () => (), operation).void)
    }

  /** Run a single sourcegen script by forking a separate JVM. Caller must hold the script semaphore.
    *
    * Forks the script into its own JVM process to avoid classloader conflicts between the BSP server's classpath (which includes zinc/scala-compiler transitive
    * deps like scala-parser-combinators_2.13) and the script's own classpath (which may include scala-parser-combinators_3). The forked JVM runs
    * `BleepCodegenScript.main()` which calls `bootstrap.forScript()` to load the build and execute the script.
    *
    * Takes [[SourcegenLock]] Exclusive on every consumer in `scriptToRun.forProjects` for the ENTIRE run, including the failure-cleanup path (finding 9):
    * before this, nothing excluded a consumer's compile from reading generated output mid-write, and a failed run's cleanup deleted real files with no lock
    * held at all — a second fork (or a consumer's compile) could observe a half-deleted or half-written directory. The lock is released only after either a
    * successful run's output has been verified and recorded, or a failed run's cleanup has finished.
    */
  private def runSingleScriptLocked(
      started: Started,
      digests: Digests,
      scriptToRun: ScriptToRun,
      killSignal: Deferred[IO, KillReason],
      listener: SourceGenListener
  ): IO[Option[String]] = {
    val script = scriptToRun.script
    val forProjectNames = scriptToRun.forProjects.map(_.value).toList
    val startTime = System.currentTimeMillis()

    listener.onScriptStarted(script.main, forProjectNames)
    listener.onLog(s"Running sourcegen: ${script.main} for ${forProjectNames.mkString(", ")}", false)

    buildClasspath(started, script) match {
      case Left(error) =>
        val durationMs = System.currentTimeMillis() - startTime
        listener.onScriptFinished(script.main, success = false, durationMs, Some(error))
        IO.pure(Some(error))

      case Right(cp) =>
        sourcegenLocks(started.buildPaths, scriptToRun.forProjects, operation = s"sourcegen ${script.main}").use { _ =>
          runLockedFork(started, digests, scriptToRun, cp, startTime, killSignal, listener)
        }
    }
  }

  private def runLockedFork(
      started: Started,
      digests: Digests,
      scriptToRun: ScriptToRun,
      cp: List[Path],
      startTime: Long,
      killSignal: Deferred[IO, KillReason],
      listener: SourceGenListener
  ): IO[Option[String]] = {
    val script = scriptToRun.script
    val projectArgs = scriptToRun.forProjects.toList.flatMap(p => List("-p", p.value))
    val dirArgs = List("-d", started.buildPaths.buildDir.toString)
    // Always bound the fork. An unstated -Xmx means HotSpot gives this script a quarter of the
    // machine, which the governor has already reserved against on the assumption it does not.
    val jvmOptions = List(s"-Xmx${bleep.MachineResources.forkHeapMb(started.config.bspServerConfigOrDefault.sourcegenMaxMemory)}m")
    val cmd = jvmRunCommand.cmd(started.resolvedJvm.forceGet, jvmOptions, cp, script.main, dirArgs ++ projectArgs)

    val pb = new ProcessBuilder(cmd*)
    pb.directory(started.buildPaths.buildDir.toFile)

    ProcessRunner.runWithOutput(pb, killSignal).flatMap { outcome =>
      val durationMs = System.currentTimeMillis() - startTime
      outcome match {
        case Outcome.RunOutcome.Completed(0, stdout, _) =>
          if (stdout.nonEmpty) {
            stdout.split("\n").foreach(line => listener.onLog(line, false))
          }
          verifyOutputAndRecord(started, digests, scriptToRun, durationMs, listener)

        case Outcome.RunOutcome.Completed(exitCode, stdout, stderr) =>
          failAndCleanUp(started, scriptToRun, durationMs, stdout, listener, failureMessage(script.main, s"exit code $exitCode", stdout, stderr))

        case Outcome.RunOutcome.Crashed(signal, _, stdout, stderr) =>
          failAndCleanUp(started, scriptToRun, durationMs, stdout, listener, failureMessage(script.main, describeSignal(signal), stdout, stderr))

        case Outcome.RunOutcome.Killed(reason, _, _) =>
          failAndCleanUp(started, scriptToRun, durationMs, "", listener, s"Sourcegen ${script.main} killed: $reason")
      }
    }
  }

  /** D6: the fork exited 0, which is as far as the script's own contract goes — it never reports *where* it wrote anything, so "exit 0" alone is not proof the
    * daemon's expected output actually exists. Checks [[SourcegenState.outputPresent]] for every consumer, but — see the class doc on [[SourcegenState]] — only
    * flags a REGRESSION: a consumer whose PRIOR record said its declared output held files, and now doesn't. A script that has never, on any run, put anything
    * under `Target.sources`/`Target.resources` (`bleep.plugin.quarkus.QuarkusTestModelGen` writes its real output elsewhere under the project's own build
    * directory by design) is not an error; the FIRST run of a declaration that is version-skewed from the start gets no baseline to regress from either, same
    * as before this check existed. What this does catch is a declaration that WAS producing real output and silently stops, which is the actual catchable shape
    * of the version-skew hazard behind `mcp-sourcegen-not-visible`/`mcp-stale-dfmt-version-errors` — the forked script's `bleep-core` and the daemon's
    * disagreeing about where `generatedSourcesDir` points. A regressed consumer's record is left untouched (not overwritten with the bad `hadOutput=false`
    * observation) so the failure keeps being reported on every later check instead of being silently healed by this run's own write. Every other consumer still
    * gets its record written, even if a sibling consumer regressed — a partial success should not be thrown away.
    */
  private def verifyOutputAndRecord(
      started: Started,
      digests: Digests,
      scriptToRun: ScriptToRun,
      durationMs: Long,
      listener: SourceGenListener
  ): IO[Option[String]] = IO {
    val script = scriptToRun.script

    case class Observed(project: CrossProjectName, ref: SourcegenRef, nowPresent: Boolean, previouslyHadOutput: Boolean)
    val observed = scriptToRun.forProjects.toList.map { p =>
      val ref = SourcegenRef(p, script)
      val nowPresent = SourcegenState.outputPresent(started.projectPaths(p), script)
      val previouslyHadOutput = SourcegenState.readRecord(started.buildPaths, ref).exists(_.hadOutput)
      Observed(p, ref, nowPresent, previouslyHadOutput)
    }
    val (regressed, ok) = observed.partition(o => o.previouslyHadOutput && !o.nowPresent)

    ok.foreach { o =>
      digests.generator(o.ref) match {
        case Right(digest)                        => SourcegenState.record(started.buildPaths, o.ref, digest, hadOutput = o.nowPresent)
        case Left(DigestError.FileVanished(path)) =>
          // Best-effort metadata, not the run's own result (D4 — the vanished-file race is real but doesn't undo a run that otherwise produced real output):
          // not recording here just means the next staleness check sees NoRecord instead of Fresh for this one consumer, a wasted rerun, not a correctness
          // problem.
          listener.onLog(s"Sourcegen ${script.main}: not recording ${o.project.value}'s state — $path vanished while hashing", true)
      }
    }

    if (regressed.isEmpty) {
      listener.onLog(s"Sourcegen ${script.main} completed successfully", false)
      listener.onScriptFinished(script.main, success = true, durationMs, None)
      None
    } else {
      val expected = regressed.map { o =>
        val paths = started.projectPaths(o.project)
        val dirs = List(paths.sourcesDirs.generated.get(script), paths.resourcesDirs.generated.get(script)).flatten
        s"  ${o.project.value}: previously produced output here, now empty — expected under ${dirs.mkString(" or ")}"
      }
      val error =
        (s"Sourcegen ${script.main} exited successfully but output that was previously present is now missing for ${regressed.size} of " +
          s"${scriptToRun.forProjects.size} project(s) — this usually means the forked script's bleep-core version disagrees with this daemon's about " +
          "where output belongs:" :: expected).mkString("\n")
      listener.onLog(error, true)
      listener.onScriptFinished(script.main, success = false, durationMs, Some(error))
      Some(error)
    }
  }

  private def failAndCleanUp(
      started: Started,
      scriptToRun: ScriptToRun,
      durationMs: Long,
      stdout: String,
      listener: SourceGenListener,
      error: String
  ): IO[Option[String]] = IO {
    deleteGeneratedSourcesAndRecord(started, scriptToRun.script, scriptToRun.forProjects)
    if (stdout.nonEmpty) {
      stdout.split("\n").foreach(line => listener.onLog(line, false))
    }
    listener.onLog(error, true)
    listener.onScriptFinished(scriptToRun.script.main, success = false, durationMs, Some(error))
    Some(error)
  }

  /** Build classpath for running a script project in a forked JVM. */
  private def buildClasspath(
      started: Started,
      script: ScriptDef.Main
  ): Either[String, List[Path]] =
    started.resolvedProjects.get(script.project) match {
      case None =>
        Left(s"Script project ${script.project.value} not found in build")

      case Some(lazyResolved) =>
        val resolved = lazyResolved.forceGet
        Right(fixedClasspath(resolved))
    }
}
