package bleep
package commands

import bleep.analysis.{NoopManifestStore, OutputDeterminants, ProjectCompileSuccess, ProjectLanguage}

import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.{Executors, Future as JFuture}
import scala.jdk.StreamConverters.*

/** Build cache: pull pre-compiled classes from a cache backend, push after building. Backends: S3-compatible services and local directories (see
  * [[CacheStore]]).
  *
  * Cache entries are per-project tar.gz archives keyed by content digest. The digest captures project config, source content, resource content, and transitive
  * dependency digests.
  *
  * Resources affect the digest but are NOT included in the archive (they're already on disk and don't need compilation).
  *
  * Zinc analysis IS included so incremental compilation works correctly after pulling. The noop manifest is per-machine state and is excluded from the archive
  * — Pull regenerates it locally so the next compile is a true noop hit.
  *
  * `Pull(..., unsafeSeedRef = Some(ref))` additionally tries, on an exact-digest miss, a digest computed as of `git merge-base ref HEAD` — see
  * [[PullOutcome.HitSeed]] and the `.zinc/unsafe-seed` marker it writes, which [[Push]] checks before publishing.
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

  /** `.zinc/unsafe-seed`: written by [[Pull]] whenever a project is populated via [[PullOutcome.HitSeed]], read by [[Push]] to refuse publishing it under the
    * exact current digest unless `allowUnsafeSeeded` is set. The compiled state behind it was never verified against its own current inputs — only against
    * Zinc's incremental invalidation running on top of a real content gap — so letting it reach the cache under the current digest would let every future
    * puller trust it as a fully verified hit. Lives under `.zinc/`, which `bleep clean` removes wholesale along with the rest of the project's compiled state,
    * so the marker never outlives what it describes. Deliberately absent from [[bleep.StateSharing.variantDirEntries]], so neither `push` nor `copy-state` ever
    * propagates it.
    */
  private def unsafeSeedMarkerPath(projectPaths: ProjectPaths): Path =
    projectPaths.targetDir.resolve(".zinc").resolve("unsafe-seed")

  private def writeUnsafeSeedMarker(projectPaths: ProjectPaths, seedCommit: String, digest: String): Unit = {
    val marker = unsafeSeedMarkerPath(projectPaths)
    Files.createDirectories(marker.getParent)
    Files.writeString(marker, s"seedCommit: $seedCommit\nseedDigest: $digest\n"): Unit
  }

  private def readUnsafeSeedMarker(projectPaths: ProjectPaths): Option[String] = {
    val marker = unsafeSeedMarkerPath(projectPaths)
    if (Files.exists(marker)) Some(Files.readString(marker)) else None
  }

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

                // `Files.list` holds an open directory stream until it is closed; one leaked descriptor per project adds up on a large build.
                def alreadyCompiled: Boolean =
                  Files.isDirectory(projectPaths.classes) &&
                    scala.util.Using.resource(Files.list(projectPaths.classes))(_.findAny().isPresent)

                def recordAndLog(outcome: PullOutcome, message: String, level: String): Unit = {
                  outcomes.add(crossName -> outcome): Unit
                  if (level == "info") started.logger.info(message) else started.logger.debug(message)
                }

                // A vanished file mid-digest-walk fails the whole pull rather than silently skipping this project: its cache key would otherwise be
                // unknowable, and guessing wrong here risks serving classes under the wrong digest.
                val currentDigest = digests.project(crossName) match {
                  case Right(d)                             => d.hex
                  case Left(DigestError.FileVanished(path)) =>
                    throw new BleepException.Text(s"${crossName.value}: file vanished while computing its digest for remote-cache pull: $path")
                }

                val currentKey = cacheKey(prefix, crossName, currentDigest)

                if (alreadyCompiled) {
                  recordAndLog(PullOutcome.AlreadyCompiled, s"${crossName.value}: already compiled, skipping", "debug")
                } else if (client.headObject(currentKey)) {
                  val archive = client.getObject(currentKey)
                  TarGz.unpack(archive, projectPaths.targetDir)
                  regenerateManifest(started, crossName, projectPaths)
                  recordAndLog(PullOutcome.HitCurrent(archive.length), s"${crossName.value}: pulled from cache (${archive.length / 1024}KB)", "info")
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
                        writeUnsafeSeedMarker(projectPaths, commit, seedDigest.hex)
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
              }): Runnable))
            }
          }

          futures.forEach { f => f.get(); () }
          executor.shutdown()

          val results = scala.jdk.CollectionConverters.IterableHasAsScala(outcomes).asScala.toList.map(_._2)
          val hitCurrent = results.count(_.isInstanceOf[PullOutcome.HitCurrent])
          val hitSeed = results.count(_.isInstanceOf[PullOutcome.HitSeed])
          val alreadyCompiled = results.count(_ == PullOutcome.AlreadyCompiled)
          val missed = results.size - hitCurrent - hitSeed - alreadyCompiled

          val summary = seedCommit match {
            case Some(commit) =>
              s"Remote cache pull: $hitCurrent pulled, $hitSeed seeded from $commit, $alreadyCompiled already compiled, $missed not cached (${projectsToPull.size} total)"
            case None =>
              s"Remote cache pull: $hitCurrent pulled, $alreadyCompiled already compiled, $missed not cached (${projectsToPull.size} total)"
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
                // A vanished file mid-digest-walk fails the whole push rather than silently skipping this project — same reasoning as [[Pull]].
                val digest = digests.project(crossName) match {
                  case Right(d)                             => d.hex
                  case Left(DigestError.FileVanished(path)) =>
                    throw new BleepException.Text(s"${crossName.value}: file vanished while computing its digest for remote-cache push: $path")
                }
                val key = cacheKey(prefix, crossName, digest)
                val projectPaths =
                  started.buildPaths
                    .project(crossName, started.build.explodedProjects(crossName), started.build.crossPlatforms(crossName.name), started.replacements)

                // Closed, for the same reason as in [[Pull]].
                def notCompiledYet: Boolean =
                  !Files.isDirectory(projectPaths.classes) ||
                    !scala.util.Using.resource(Files.list(projectPaths.classes))(_.findAny().isPresent)

                if (notCompiledYet) {
                  notCompiled.incrementAndGet()
                  started.logger.debug(s"${crossName.value}: not compiled, skipping")
                } else if (!force && client.headObject(key)) {
                  skipped.incrementAndGet()
                  started.logger.debug(s"${crossName.value}: already in cache")
                } else {
                  val absolutePaths = checkPortability(projectPaths.targetDir)
                  val unsafeSeed = if (allowUnsafeSeeded) None else readUnsafeSeedMarker(projectPaths)
                  (absolutePaths, unsafeSeed) match {
                    case (head :: _, _) =>
                      errors.add(
                        s"${crossName.value}: analysis contains ${absolutePaths.size} absolute path(s), e.g. '$head'. Kill BSP servers and recompile."
                      ): Unit
                    case (Nil, Some(marker)) =>
                      errors.add(
                        s"${crossName.value}: compiled from an unsafe seed, never verified against its own current inputs (${marker.linesIterator.mkString(", ")}). Pass --allow-unsafe-seeded to push anyway."
                      ): Unit
                    case (Nil, None) =>
                      val archive = TarGz.pack(projectPaths.targetDir, packFilter(projectPaths.targetDir))
                      client.putObject(key, archive)
                      pushed.incrementAndGet()
                      started.logger.info(s"${crossName.value}: pushed to cache (${archive.length / 1024}KB)")
                  }
                }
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
                s"${errorList.size} project(s) refused (non-portable analysis, or compiled from an unsafe seed):\n${errorList.map(e => s"  - $e").mkString("\n")}"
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

  private def cacheKey(prefix: String, crossName: model.CrossProjectName, digest: String): String = {
    val projectKey = crossName.fileSafeValue
    if (prefix.isEmpty) s"$projectKey/$digest.tar.gz"
    else s"$prefix/$projectKey/$digest.tar.gz"
  }

  /** Cache key for one sourcegen declaration's output, as consumed by `consumer` — a separate namespace from [[cacheKey]]'s per-project classes entries, since
    * one declaration's output may be worth caching independently of (and long before) any particular consumer's own classes digest resolves.
    */
  private def sourcegenCacheKey(prefix: String, consumer: model.CrossProjectName, main: String, digest: String): String = {
    val key = s"sourcegen/${consumer.fileSafeValue}/$main/$digest.tar.gz"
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

  /** After unpacking a project archive, write a fresh noop manifest stat'd against the local filesystem. The next compile then short-circuits via the pre-Zinc
    * fast-path instead of going through a Zinc no-op compile. No-op on Windows (ctime unavailable) and on non-Scala projects.
    */
  private def regenerateManifest(
      started: Started,
      crossName: model.CrossProjectName,
      projectPaths: ProjectPaths
  ): Unit = {
    if (!NoopManifestStore.ctimeAvailable) return

    val resolved = started.resolvedProject(crossName)
    val ecjVersion = started.build.explodedProjects(crossName).java.flatMap(_.ecjVersion).map(_.version)
    val maybeLanguage = ProjectLanguage.fromResolvedScalaJava(resolved, ecjVersion)
    if (maybeLanguage.isEmpty) return

    val analysisFile = projectPaths.targetDir.resolve(".zinc").resolve("analysis.zip")
    if (!Files.exists(analysisFile)) return

    val sourceDirs = projectPaths.sourcesDirs.all(Usage.Compile).toSet
    val sourceFiles = sourceDirs.toList.sorted.flatMap { dir =>
      if (Files.isDirectory(dir))
        scala.util
          .Using(Files.walk(dir)) { stream =>
            stream.toScala(List).filter(p => Files.isRegularFile(p) && (p.toString.endsWith(".scala") || p.toString.endsWith(".java")))
          }
          .getOrElse(Nil)
      else Nil
    }.toArray

    // The compiler's directory: what zinc and the noop manifest know about. `classes` differs only for a post-compile project, whose script output is not
    // the compiler's.
    val classFiles =
      if (Files.isDirectory(projectPaths.compilerOutput))
        scala.util
          .Using(Files.walk(projectPaths.compilerOutput)) { stream =>
            stream.toScala(List).filter(p => Files.isRegularFile(p) && p.toString.endsWith(".class")).toSet
          }
          .getOrElse(Set.empty[Path])
      else Set.empty[Path]

    val deps = started.build.resolvedDependsOn.getOrElse(crossName, Set.empty)
    val dependencyAnalyses = deps.iterator.flatMap { dep =>
      val depPaths = started.projectPaths(dep)
      val depAnalysis = depPaths.targetDir.resolve(".zinc").resolve("analysis.zip")
      Some(depPaths.classes -> depAnalysis)
    }.toMap

    val result = ProjectCompileSuccess(projectPaths.compilerOutput, classFiles, Some(analysisFile))

    NoopManifestStore.regenerateFromLocal(
      analysisFile = analysisFile,
      sourceDirs = sourceDirs,
      sourceFiles = sourceFiles,
      dependencyAnalyses = dependencyAnalyses,
      language = maybeLanguage.get,
      ecjVersion = ecjVersion,
      determinants = OutputDeterminants.none,
      result = result,
      buildDir = started.buildPaths.buildDir
    ): Unit
    started.logger.debug(s"${crossName.value}: regenerated noop manifest")
  }
}
