package bleep
package commands

import bleep.analysis.ProjectCompileState
import bleep.analysis.ProjectCompileState.CompiledFrom
import cats.effect.IO
import cats.effect.unsafe.implicits.global

import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.{Executors, Future as JFuture}
import scala.concurrent.duration.*

/** Build cache: pull pre-compiled classes from a cache backend, push after building. Backends: S3-compatible services and local directories (see
  * [[CacheStore]]).
  *
  * Cache entries are per-project tar.gz archives keyed by content digest. The digest captures project config, source content, resource content, and transitive
  * dependency digests.
  *
  * Resources affect the digest but are NOT included in the archive (they're already on disk and don't need compilation).
  *
  * Zinc analysis IS included so incremental compilation works correctly after pulling. The noop manifest is per-machine state and is excluded from the archive.
  * Pull does NOT regenerate it (D8, the digest/sourcegen/remote-cache/copy-state plan): the first compile after a pull always runs a real Zinc/ECJ incremental
  * check against the real current sources, instead of a specialized fast-path shortcut built from a second, divergent reimplementation of what the real compile
  * already knows how to write (`NoopManifestStore.regenerateFromLocal`, called only from `ZincBridge`'s own post-compile write now).
  *
  * `Pull`/`Push` take `ProjectLock` around each project's own classes/analysis, exclusive while writing (`Pull`) and shared while reading (`Push`) — see D1 in
  * the plan: before this, neither took any lock at all, so a pull could delete `classes/`/`.zinc/` out from under an in-flight compile, and a push could ship a
  * torn pair (half-written classes alongside a stale or half-written analysis).
  *
  * `Pull(..., unsafeSeedRef = Some(ref))` additionally tries, on an exact-digest miss, a digest computed as of `git merge-base ref HEAD` — see
  * [[PullOutcome.HitSeed]] and the `.zinc/compiled-from` record it writes as [[CompiledFrom.UnsafeSeed]] (superseding the old, separate `.zinc/unsafe-seed`
  * marker — see `bleep.analysis.ProjectCompileState`'s doc comment), which [[Push]] checks before publishing.
  *
  * ==Sourcegen output has its own cache, pulled/pushed before anything above==
  *
  * A project's `generated-sources`/`generated-resources` directories are never archived as part of the project's own entry (see [[bleep.StateSharing]]'s doc
  * comment for why they structurally can't be) and, since [[Digests]] folds a generator's output via its own content-addressed [[Digests.generator]] instead of
  * hashing that output directly, computing a project's digest no longer requires the generator to have actually run first. `Pull`/`Push` use that to populate
  * or publish generator output through a second, parallel cache keyed on [[sourcegenCacheKey]], before touching any project's own classes — so a project with a
  * sourcegen dependency can be served by the cache, and the (possibly slow) generator never has to run locally at all, as long as its declared inputs are
  * unchanged.
  */
object RemoteCache {

  /** Transfers at once, pull and push alike: a pool of this many platform threads (bleep targets JDK 17, which has no virtual threads). */
  private val Parallelism = 16

  /** What goes in an archive is decided by [[bleep.StateSharing]] — the same allow-list copy-state uses. Deny by default: this used to be a name-based
    * deny-list (only the noop manifest excluded) and shipped `.zinc/cache`, KSP caches and even lock files. Exposed so tests can verify the same behavior as
    * production.
    */
  private[bleep] def packFilter(variantBuildDir: Path)(p: Path): Boolean =
    bleep.StateSharing.isShareableIn(variantBuildDir)(p)

  /** What happened when [[Pull]] tried to populate one project. */
  sealed trait PullOutcome
  object PullOutcome {

    /** `p` has no source files at all ([[bleep.analysis.ProjectCompileState.NoSources]]) — there is nothing a cache entry could ever populate, so this never
      * even computes a digest or queries the cache backend. Distinguishing this from [[AlreadyCompiled]] is #730 bug 2's fix on the pull side: before, a
      * source-less project's `classes/` directory is permanently empty, so the old "does `classes/` have any file in it" check always decided it was never
      * compiled and queried the cache every single pull, forever, for a project that can never produce a cache hit.
      */
    case object NoSources extends PullOutcome

    /** `p`'s locally compiled state is already verified against its current digest (`.zinc/compiled-from` reads [[CompiledFrom.Verified]] matching the current
      * digest) — skip without even checking the cache backend.
      */
    case object AlreadyCompiled extends PullOutcome
    final case class HitCurrent(bytes: Long) extends PullOutcome

    /** The current digest missed, but a digest computed as of `--unsafe-seed-ref`'s merge-base hit instead. The archive was unpacked, but — unlike
      * [[HitCurrent]] — the noop manifest was deliberately NOT regenerated: the following compile must actually run through Zinc's incremental invalidation
      * against the real current sources, not be treated as already up to date.
      */
    final case class HitSeed(bytes: Long, seedCommit: String, digest: String) extends PullOutcome
    case object MissNoSeedRequested extends PullOutcome // current digest missed; no --unsafe-seed-ref given
    case object MissSeedDigestUnavailable extends PullOutcome // --unsafe-seed-ref given, but this project's digest at that commit couldn't be determined
    case object MissSameDigestAsSeed extends PullOutcome // --unsafe-seed-ref given, but its digest equals the current one — already covered by the miss above
    case object MissSeedAlsoMissed extends PullOutcome // --unsafe-seed-ref given, digest differs from current and was computable, but the cache missed too
  }

  /** Mirrors `MultiWorkspaceBspServer`'s own `lockTimeout` (D9: every lock wait in this codebase uses the same 5-minute value) — defined again here, not
    * imported from there, because `bleep-bsp` depends on `bleep-core`, not the other way around.
    */
  private val LockTimeout: FiniteDuration = 5.minutes

  case class Pull(projects: Array[model.CrossProjectName], unsafeSeedRef: Option[String]) extends BleepBuildCommand {
    override def run(started: Started): Either[BleepException, Unit] = {
      val cacheConfig = started.build.remoteCache
      cacheConfig match {
        case None =>
          Left(
            new BleepException.Text(
              "No remote-cache configured in bleep.yaml. Add:\n  remote-cache:\n    uri: s3://bucket/prefix\n    region: us-east-1\nor for a local directory (shared between checkouts/worktrees on this machine):\n  remote-cache:\n    uri: file:///path/to/cache"
            )
          )
        case Some(config) =>
          val (client, prefix) = storeFor(started, config, started.replacements)
          val buildDir = started.buildPaths.buildDir

          val digests = Digests.of(started.build, started.buildPaths, started.replacements)
          val allProjectNames = started.build.explodedProjects.keySet
          val projectsToPull = withoutUnsupported(started, if (projects.nonEmpty) projects.toSet else allProjectNames)

          // Populate sourcegen output first — see the class doc comment. Computing a project's digest never needed the generator to have run (that's
          // the whole point of folding its output via a digest rather than hashing it directly), but the compile that follows this `pull` still does, so
          // this is the one place that can save it from having to.
          val (sourcegenHit, sourcegenAlready, sourcegenMissed) =
            pullSourcegenOutputs(started, client, prefix, projectsToPull, digests)

          // Resolved once, up front, so every project's seed digest (if any) is known before the parallel pull loop starts — never computed lazily per miss.
          val seedCommit: Option[String] = unsafeSeedRef.map(ref => internal.gitOutput.mergeBase(buildDir, ref, "HEAD"))
          val seedDigestsAt: Option[DigestsAt] = seedCommit.map(commit => Digests.at(started.build, started.buildPaths, commit, started.replacements))

          val outcomes = new java.util.concurrent.ConcurrentLinkedQueue[(model.CrossProjectName, PullOutcome)]()

          val executor = Executors.newFixedThreadPool(Parallelism)
          val futures = new java.util.ArrayList[JFuture[?]]()

          projectsToPull.toList.sorted.foreach { crossName =>
            if (!allProjectNames.contains(crossName)) {
              started.logger.warn(s"Project ${crossName.value} not in build, skipping")
            } else {
              futures.add(executor.submit((() => {
                val projectPaths =
                  started.buildPaths
                    .project(crossName, started.build.explodedProjects(crossName), started.build.crossPlatforms(crossName.name), started.replacements)

                def recordAndLog(outcome: PullOutcome, message: String, level: String): Unit = {
                  outcomes.add(crossName -> outcome): Unit
                  if (level == "info") started.logger.info(message) else started.logger.debug(message)
                }

                // #730 bug 2: a source-less project's `classes/` is permanently empty, so the old "does `classes/` have any file in it" check queried the
                // cache on literally every pull, forever, for a project that can never produce a hit. Checked first, before computing any digest or taking
                // any lock, so it costs nothing beyond a local stat.
                ProjectCompileState.read(started, crossName) match {
                  case ProjectCompileState.NoSources =>
                    recordAndLog(PullOutcome.NoSources, s"${crossName.value}: no sources, nothing to pull", "debug")

                  case localState =>
                    // D1: exclusive for the whole decide-then-maybe-write sequence below, so a pull can never delete/overwrite `classes/`/`.zinc/` out from
                    // under a compile that's reading or writing them concurrently (finding 8).
                    ProjectLock
                      .acquire(
                        project = crossName,
                        outputDir = projectPaths.classes,
                        mode = ProjectLock.LockMode.Exclusive,
                        timeout = LockTimeout,
                        onContention = () => started.logger.info(s"${crossName.value}: remote-cache pull waiting for lock"),
                        operation = "remote-cache pull"
                      )
                      .use { _ =>
                        IO {
                          // A vanished file mid-digest-walk fails the whole pull rather than silently skipping this project: its cache key would otherwise
                          // be unknowable, and guessing wrong here risks serving classes under the wrong digest.
                          val currentDigest = digests.project(crossName) match {
                            case Right(d)                             => d.hex
                            case Left(DigestError.FileVanished(path)) =>
                              throw new BleepException.Text(s"${crossName.value}: file vanished while computing its digest for remote-cache pull: $path")
                          }

                          // D3: trust local state only when it was actually verified against THIS digest. A project compiled from a different digest
                          // (edited since, or never verified at all — `Unrecorded`/`UnsafeSeed`) is not trustworthy proof of anything; fall through to the
                          // real cache check below instead, and if that hits, [[TarGz.unpack]]'s merge semantics overwrite the stale local files in place.
                          val locallyVerified = localState match {
                            case ProjectCompileState.Compiled(_, _, CompiledFrom.Verified(d)) => d.hex == currentDigest
                            case _                                                            => false
                          }

                          if (locallyVerified) {
                            recordAndLog(PullOutcome.AlreadyCompiled, s"${crossName.value}: already compiled, skipping", "debug")
                          } else {
                            val currentKey = cacheKey(prefix, crossName, currentDigest)
                            if (client.headObject(currentKey)) {
                              val archive = client.getObject(currentKey)
                              TarGz.unpack(archive, projectPaths.targetDir)
                              ProjectCompileState.write(projectPaths.targetDir, CompiledFrom.Verified(ProjectDigest(currentDigest)))
                              recordAndLog(
                                PullOutcome.HitCurrent(archive.length),
                                s"${crossName.value}: pulled from cache (${archive.length / 1024}KB)",
                                "info"
                              )
                            } else {
                              (seedCommit, seedDigestsAt.flatMap(_.project(crossName))) match {
                                case (None, _) =>
                                  recordAndLog(PullOutcome.MissNoSeedRequested, s"${crossName.value}: not in cache", "debug")
                                case (Some(_), None) =>
                                  recordAndLog(
                                    PullOutcome.MissSeedDigestUnavailable,
                                    s"${crossName.value}: not in cache (no comparable digest at ${unsafeSeedRef.getOrElse("")})",
                                    "debug"
                                  )
                                case (Some(_), Some(seedDigest)) if seedDigest.hex == currentDigest =>
                                  recordAndLog(PullOutcome.MissSameDigestAsSeed, s"${crossName.value}: not in cache", "debug")
                                case (Some(commit), Some(seedDigest)) =>
                                  val seedKey = cacheKey(prefix, crossName, seedDigest.hex)
                                  if (client.headObject(seedKey)) {
                                    val archive = client.getObject(seedKey)
                                    TarGz.unpack(archive, projectPaths.targetDir)
                                    ProjectCompileState.write(projectPaths.targetDir, CompiledFrom.UnsafeSeed(commit, seedDigest))
                                    recordAndLog(
                                      PullOutcome.HitSeed(archive.length, commit, seedDigest.hex),
                                      s"${crossName.value}: missed current digest, pulled unsafe seed from $commit (${archive.length / 1024}KB) — incremental compile will run",
                                      "info"
                                    )
                                  } else {
                                    recordAndLog(PullOutcome.MissSeedAlsoMissed, s"${crossName.value}: not in cache (also missed seed from $commit)", "debug")
                                  }
                              }
                            }
                          }
                        }
                      }
                      .unsafeRunSync()
                }
              }): Runnable))
            }
          }

          futures.forEach { f => f.get(); () }
          executor.shutdown()

          val results = scala.jdk.CollectionConverters.IterableHasAsScala(outcomes).asScala.toList.map(_._2)
          val hitCurrent = results.count(_.isInstanceOf[PullOutcome.HitCurrent])
          val hitSeed = results.count(_.isInstanceOf[PullOutcome.HitSeed])
          val alreadyCompiled = results.count(_ == PullOutcome.AlreadyCompiled)
          val noSources = results.count(_ == PullOutcome.NoSources)
          val missed = results.size - hitCurrent - hitSeed - alreadyCompiled - noSources

          val summary = seedCommit match {
            case Some(commit) =>
              s"Remote cache pull: $hitCurrent pulled, $hitSeed seeded from $commit, $alreadyCompiled already compiled, $noSources no sources, $missed not cached (${projectsToPull.size} total)"
            case None =>
              s"Remote cache pull: $hitCurrent pulled, $alreadyCompiled already compiled, $noSources no sources, $missed not cached (${projectsToPull.size} total)"
          }
          started.logger.info(summary)
          started.logger.info(s"Remote cache pull (sourcegen output): $sourcegenHit pulled, $sourcegenAlready already generated, $sourcegenMissed not cached")
          Right(())
      }
    }
  }

  case class Push(projects: Array[model.CrossProjectName], force: Boolean, allowUnsafeSeeded: Boolean) extends BleepBuildCommand {

    /** Read portability warnings written by the BSP server after compile. Returns list of absolute paths (empty = portable). */
    private def checkPortability(targetDir: Path): List[String] = {
      val warningsFile = targetDir.resolve(".zinc/portability-warnings")
      if (!Files.exists(warningsFile)) return Nil
      Files.readString(warningsFile).linesIterator.filter(_.nonEmpty).toList
    }

    override def run(started: Started): Either[BleepException, Unit] = {
      val cacheConfig = started.build.remoteCache
      cacheConfig match {
        case None =>
          Left(new BleepException.Text("No remote-cache configured in bleep.yaml"))
        case Some(config) =>
          val (client, prefix) = storeFor(started, config, started.replacements)

          val digests = Digests.of(started.build, started.buildPaths, started.replacements)
          val allProjectNames = started.build.explodedProjects.keySet
          val projectsToPush = withoutUnsupported(started, if (projects.nonEmpty) projects.toSet else allProjectNames)

          // Push sourcegen output first, same reasoning as [[Pull]] pulling it first — no unsafe-seed gate applies here: there is no incremental-trust
          // spectrum for raw generated files, only a generator digest that either matches what's on disk or doesn't.
          val (sourcegenPushed, sourcegenSkipped, sourcegenNotGenerated) =
            pushSourcegenOutputs(started, client, prefix, force, projectsToPush, digests)

          val pushed = AtomicInteger(0)
          val skipped = AtomicInteger(0)
          val notCompiled = AtomicInteger(0)
          val errors = new java.util.concurrent.ConcurrentLinkedQueue[String]()

          val executor = Executors.newFixedThreadPool(Parallelism)
          val futures = new java.util.ArrayList[JFuture[?]]()

          projectsToPush.toList.sorted.foreach { crossName =>
            if (!allProjectNames.contains(crossName)) {
              started.logger.warn(s"Project ${crossName.value} not in build, skipping")
            } else {
              futures.add(executor.submit((() => {
                val projectPaths =
                  started.buildPaths
                    .project(crossName, started.build.explodedProjects(crossName), started.build.crossPlatforms(crossName.name), started.replacements)

                // D1: shared for the whole read-then-maybe-pack sequence below — a push packs `classes/` and `.zinc/analysis.zip` together into one
                // archive, and taking no lock at all meant an in-flight compile writing those two out of step with each other could get caught mid-write,
                // shipping a torn pair to the cache (finding 8). Shared, not exclusive: push only reads, and must not block a concurrent push/read of the
                // same project, only block out a concurrent writer.
                ProjectLock
                  .acquire(
                    project = crossName,
                    outputDir = projectPaths.classes,
                    mode = ProjectLock.LockMode.Shared,
                    timeout = LockTimeout,
                    onContention = () => started.logger.info(s"${crossName.value}: remote-cache push waiting for lock"),
                    operation = "remote-cache push"
                  )
                  .use { _ =>
                    IO {
                      ProjectCompileState.read(started, crossName) match {
                        case ProjectCompileState.NoSources =>
                          notCompiled.incrementAndGet()
                          started.logger.debug(s"${crossName.value}: no sources, nothing to push")
                        case ProjectCompileState.NotCompiled =>
                          notCompiled.incrementAndGet()
                          started.logger.debug(s"${crossName.value}: not compiled, skipping")
                        case ProjectCompileState.Compiled(_, _, from) =>
                          // A vanished file mid-digest-walk fails the whole push rather than silently skipping this project — same reasoning as [[Pull]].
                          val digest = digests.project(crossName) match {
                            case Right(d)                             => d.hex
                            case Left(DigestError.FileVanished(path)) =>
                              throw new BleepException.Text(s"${crossName.value}: file vanished while computing its digest for remote-cache push: $path")
                          }
                          val key = cacheKey(prefix, crossName, digest)

                          if (!force && client.headObject(key)) {
                            skipped.incrementAndGet()
                            started.logger.debug(s"${crossName.value}: already in cache")
                          } else {
                            val absolutePaths = checkPortability(projectPaths.targetDir)

                            // D3: proof that `classes/`/`.zinc/` actually match the digest they're about to be published under — closes finding 7. A
                            // digest-mismatched `Verified` (compiled, then edited, never recompiled), an `Unrecorded` record (compiled before this record
                            // existed, or after `bleep clean`) and an `UnsafeSeed` (never verified against its own current inputs at all, only against
                            // Zinc's incremental invalidation on top of a real content gap) are all refused the same way: `--allow-unsafe-seeded` is the one
                            // override for all three, not just the seed case it was originally named for.
                            val verificationProblem: Option[String] =
                              if (allowUnsafeSeeded) None
                              else
                                from match {
                                  case CompiledFrom.Verified(d) if d.hex == digest => None
                                  case CompiledFrom.Verified(d)                    =>
                                    Some(s"compiled from digest ${d.hex}, but its current inputs hash to $digest — compiled, then edited, never recompiled")
                                  case CompiledFrom.Unrecorded =>
                                    Some(
                                      "no .zinc/compiled-from record (compiled before this record existed, or `bleep clean` ran since) — never verified against its current inputs"
                                    )
                                  case CompiledFrom.UnsafeSeed(commit, d) =>
                                    Some(s"compiled from an unsafe seed (commit $commit, digest ${d.hex}), never verified against its own current inputs")
                                }

                            (absolutePaths, verificationProblem) match {
                              case (head :: _, _) =>
                                errors.add(
                                  s"${crossName.value}: analysis contains ${absolutePaths.size} absolute path(s), e.g. '$head'. Kill BSP servers and recompile."
                                ): Unit
                              case (Nil, Some(problem)) =>
                                errors.add(s"${crossName.value}: $problem. Pass --allow-unsafe-seeded to push anyway."): Unit
                              case (Nil, None) =>
                                val archive = TarGz.pack(projectPaths.targetDir, packFilter(projectPaths.targetDir))
                                client.putObject(key, archive)
                                pushed.incrementAndGet()
                                started.logger.info(s"${crossName.value}: pushed to cache (${archive.length / 1024}KB)")
                            }
                          }
                      }
                    }
                  }
                  .unsafeRunSync()
              }): Runnable))
            }
          }

          futures.forEach { f => f.get(); () }
          executor.shutdown()

          started.logger.info(
            s"Remote cache push (sourcegen output): $sourcegenPushed pushed, $sourcegenSkipped already cached, $sourcegenNotGenerated not generated"
          )

          val errorList = scala.jdk.CollectionConverters.IterableHasAsScala(errors).asScala.toList
          if (errorList.nonEmpty) {
            started.logger.info(
              s"Remote cache push: ${pushed.get()} pushed, ${errorList.size} refused, ${skipped.get()} already cached, ${notCompiled.get()} not compiled (${projectsToPush.size} total)"
            )
            Left(
              new BleepException.Text(
                s"${errorList.size} project(s) refused (non-portable analysis, or not verified against their current inputs):\n${errorList.map(e => s"  - $e").mkString("\n")}"
              )
            )
          } else {
            started.logger.info(
              s"Remote cache push: ${pushed.get()} pushed, ${skipped.get()} already cached, ${notCompiled.get()} not compiled (${projectsToPush.size} total)"
            )
            Right(())
          }
      }
    }
  }

  /** Select the cache backend from the configured uri scheme.
    *
    * `file://` is a directory on the local filesystem — no credentials, the uri path is the cache root and the key prefix is empty. Anything else goes through
    * [[S3Client]] (s3:// or an S3-compatible HTTP endpoint) and requires credentials.
    */
  /** Why the remote cache does not handle `crossName` yet, if it does not.
    *
    * Projects compiled by a compiler built in the build, projects with a post-compile step, and projects compiled against one, all carry state the cache format
    * has not been designed for: a compiler snapshot, a second classes directory and the transform's record, per-class views of transformed classes. Until it is
    * decided how they should be cached, they are left out — named, never silently.
    */
  private[bleep] def unsupportedReason(build: model.Build, crossName: model.CrossProjectName): Option[String] = {
    val project = build.explodedProjects(crossName)
    if (project.scala.flatMap(_.compilerProject).isDefined) Some("it is compiled by a compiler built in this build (`scala.compilerProject`)")
    else if (project.postCompile.isDefined) Some("it has a `postCompile` step")
    else
      build.transitiveDependenciesFor(crossName).collectFirst {
        case (dep, depProject) if depProject.postCompile.isDefined => s"it compiles against ${dep.value}, which has a `postCompile` step"
      }
  }

  private def withoutUnsupported(started: Started, requested: Set[model.CrossProjectName]): Set[model.CrossProjectName] =
    requested.filter { crossName =>
      started.build.explodedProjects.get(crossName).flatMap(_ => unsupportedReason(started.build, crossName)) match {
        case Some(reason) =>
          started.logger.warn(s"${crossName.value}: not handled by the remote cache yet, because $reason")
          false
        case None => true
      }
    }

  private def storeFor(started: Started, config: model.RemoteCacheConfig, replacements: model.Replacements): (CacheStore, String) = {
    val uri = config.uri.resolve(replacements)
    uri.getScheme match {
      case "file" => (LocalDirStore.fromUri(started.logger, uri), "")
      case _      => (S3Client.fromConfig(started.logger, uri, config.region, resolveCredentials(started)), S3Client.keyPrefix(uri))
    }
  }

  /** Bumped when the stored/wire format of a cache entry changes incompatibly — see [[CacheStore]]'s class doc comment for the current bump (the checksum
    * prefix `getObject`/`putObject` added). A new version gets its own key namespace rather than a migration: entries under an old version are simply never
    * looked up again, orphaned instead of misread as "corrupted" by a reader that no longer understands their format.
    */
  private val CacheFormatVersion = "v2"

  private def cacheKey(prefix: String, crossName: model.CrossProjectName, digest: String): String = {
    val projectKey = crossName.fileSafeValue
    val key = s"$CacheFormatVersion/$projectKey/$digest.tar.gz"
    if (prefix.isEmpty) key else s"$prefix/$key"
  }

  /** Cache key for one sourcegen declaration's output, as consumed by `consumer` — a separate namespace from [[cacheKey]]'s per-project classes entries, since
    * one declaration's output may be worth caching independently of (and long before) any particular consumer's own classes digest resolves.
    */
  private def sourcegenCacheKey(prefix: String, consumer: model.CrossProjectName, main: String, digest: String): String = {
    val key = s"$CacheFormatVersion/sourcegen/${consumer.fileSafeValue}/$main/$digest.tar.gz"
    if (prefix.isEmpty) key else s"$prefix/$key"
  }

  private def hasAnyFile(dir: Path): Boolean =
    Files.isDirectory(dir) && scala.util.Using.resource(Files.list(dir))(_.findAny().isPresent)

  /** Every `(consumer, declaration)` pair among `consumers`, paired with its current generator digest — shared by [[pullSourcegenOutputs]] and
    * [[pushSourcegenOutputs]]. A vanished file mid-digest-walk fails loudly rather than silently dropping the declaration from the cache sweep: a generator
    * digest this can't resolve is a generator digest [[cacheKey]]/[[sourcegenCacheKey]] can't be computed from either.
    */
  private def sourcegenDigestEntries(
      started: Started,
      consumers: Set[model.CrossProjectName],
      digests: Digests
  ): List[((model.CrossProjectName, model.ScriptDef.Main), String)] =
    started.build.explodedProjects.toList.flatMap { case (consumer, project) =>
      if (!consumers.contains(consumer)) Nil
      else
        project.sourcegen.values.toList.collect { case s: model.ScriptDef.Main => s }.map { script =>
          digests.generator(SourcegenRef(consumer, script)) match {
            case Right(g)                             => (consumer, script) -> g.hex
            case Left(DigestError.FileVanished(path)) =>
              throw new BleepException.Text(s"${consumer.value}: file vanished while computing the sourcegen digest for ${script.main}: $path")
          }
        }
    }

  /** Populate every sourcegen declaration's `generated-sources`/`generated-resources` output from the cache, for every project in `consumers` that declares
    * one. Run before any project's own classes are pulled, so a subsequent compile never has to run a (possibly slow) generator locally just to produce output
    * the cache already has.
    *
    * One level down from [[Pull]]'s own per-project loop, and simpler: there is no seed variant, since there is no Zinc-style incremental reconciliation for
    * raw generated files to lean on — a digest either matches exactly or the cache missed.
    */
  private def pullSourcegenOutputs(
      started: Started,
      client: CacheStore,
      prefix: String,
      consumers: Set[model.CrossProjectName],
      digests: Digests
  ): (Int, Int, Int) = {
    val entries = sourcegenDigestEntries(started, consumers, digests)

    val hit = new AtomicInteger(0)
    val already = new AtomicInteger(0)
    val missed = new AtomicInteger(0)

    val executor = Executors.newFixedThreadPool(Parallelism)
    val futures = new java.util.ArrayList[JFuture[?]]()

    entries.foreach { case ((consumer, script), digest) =>
      futures.add(executor.submit((() => {
        val sourcesDir = started.buildPaths.generatedSourcesDir(consumer, script.main)
        val resourcesDir = started.buildPaths.generatedResourcesDir(consumer, script.main)

        if (hasAnyFile(sourcesDir) || hasAnyFile(resourcesDir)) {
          already.incrementAndGet(): Unit
        } else {
          val key = sourcegenCacheKey(prefix, consumer, script.main, digest)
          if (client.headObject(key)) {
            val archive = client.getObject(key)
            TarGz.unpack(archive, started.buildPaths.crossProjectDir(consumer))
            // Record the pulled output against the digest it was keyed on — without this, SourcegenState.read sees NoRecord next request (the record
            // lives outside the archive, see its own doc comment on why) and the first real compile after this pull reruns the generator once, safely
            // but needlessly, purely to re-establish a record this pull already has every fact needed to write itself.
            SourcegenState.record(
              started.buildPaths,
              SourcegenRef(consumer, script),
              GeneratorDigest(digest),
              hadOutput = hasAnyFile(sourcesDir) || hasAnyFile(resourcesDir)
            )
            hit.incrementAndGet(): Unit
            started.logger.info(s"${consumer.value}: pulled sourcegen output for ${script.main} from cache (${archive.length / 1024}KB)")
          } else {
            missed.incrementAndGet(): Unit
            started.logger.debug(s"${consumer.value}: sourcegen output for ${script.main} not in cache")
          }
        }
      }): Runnable))
    }

    futures.forEach { f => f.get(); () }
    executor.shutdown()

    (hit.get(), already.get(), missed.get())
  }

  /** Push every sourcegen declaration's output already generated locally, for every project in `consumers` that declares one — the write side of
    * [[pullSourcegenOutputs]]. A declaration whose output was never generated locally is skipped, not an error: `push` is normally run right after a real
    * compile, so this is simply the case where nothing in the build actually needed that generator this time.
    */
  private def pushSourcegenOutputs(
      started: Started,
      client: CacheStore,
      prefix: String,
      force: Boolean,
      consumers: Set[model.CrossProjectName],
      digests: Digests
  ): (Int, Int, Int) = {
    val entries = sourcegenDigestEntries(started, consumers, digests)

    val pushed = new AtomicInteger(0)
    val skipped = new AtomicInteger(0)
    val notGenerated = new AtomicInteger(0)

    val executor = Executors.newFixedThreadPool(Parallelism)
    val futures = new java.util.ArrayList[JFuture[?]]()

    entries.foreach { case ((consumer, script), digest) =>
      futures.add(executor.submit((() => {
        val sourcesDir = started.buildPaths.generatedSourcesDir(consumer, script.main)
        val resourcesDir = started.buildPaths.generatedResourcesDir(consumer, script.main)
        val key = sourcegenCacheKey(prefix, consumer, script.main, digest)

        if (!hasAnyFile(sourcesDir) && !hasAnyFile(resourcesDir)) {
          notGenerated.incrementAndGet(): Unit
          started.logger.debug(s"${consumer.value}: sourcegen output for ${script.main} not generated, skipping")
        } else if (!force && client.headObject(key)) {
          skipped.incrementAndGet(): Unit
          started.logger.debug(s"${consumer.value}: sourcegen output for ${script.main} already in cache")
        } else {
          val archive = TarGz.pack(started.buildPaths.crossProjectDir(consumer), p => p.startsWith(sourcesDir) || p.startsWith(resourcesDir))
          client.putObject(key, archive)
          pushed.incrementAndGet(): Unit
          started.logger.info(s"${consumer.value}: pushed sourcegen output for ${script.main} to cache (${archive.length / 1024}KB)")
        }
      }): Runnable))
    }

    futures.forEach { f => f.get(); () }
    executor.shutdown()

    (pushed.get(), skipped.get(), notGenerated.get())
  }

  private def resolveCredentials(started: Started): model.RemoteCacheCredentials =
    started.config.remoteCacheCredentials
      .orElse(model.RemoteCacheCredentials.fromEnv())
      .getOrElse(
        throw new BleepException.Text(
          "No remote cache credentials found. Set remoteCacheCredentials in ~/.config/bleep/config.yaml or BLEEP_REMOTE_CACHE_S3_ACCESS_KEY_ID/BLEEP_REMOTE_CACHE_S3_SECRET_ACCESS_KEY env vars."
        )
      )

}
