package bleep.analysis

import bleep.ProjectLock
import bleep.bsp.protocol.KillReason
import cats.effect.IO
import java.io.{File, IOException}
import java.nio.file.{Files, Path, StandardCopyOption, StandardOpenOption}
import java.util.Optional
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import sbt.internal.inc.*
import sbt.internal.inc.classpath.ClassLoaderCache
import xsbti.*
import xsbti.compile.{ScalaInstance as ZincScalaInstance, *}

/** Listener for compilation progress updates */
trait ProgressListener {

  /** Called when compilation makes progress.
    * @param current
    *   current number of units compiled
    * @param total
    *   total number of units to compile
    * @param phase
    *   current compiler phase
    * @return
    *   true to continue, false to cancel
    */
  def onProgress(current: Int, total: Int, phase: String): Boolean
}

object ProgressListener {
  val noop: ProgressListener = (_, _, _) => true
}

/** Bridge to Zinc incremental compiler.
  *
  * Zinc provides battle-tested incremental compilation for Scala/Java:
  *   - Name hashing for precise API change detection
  *   - Transitive dependency invalidation
  *   - Analysis persistence for cross-session incrementality
  *
  * This bridge handles:
  *   1. Creating Zinc-compatible ScalaInstance from our resolved JARs
  *   2. Resolving the compiler bridge for each Scala version
  *   3. Running the incremental compiler
  *   4. Converting results back to our types
  */
object ZincBridge {

  /** Re-exported from NoopManifestStore for callers in this module that already imported it from here. */
  private[analysis] def removeNestedDirs(dirs: Set[Path]): Set[Path] =
    NoopManifestStore.removeNestedDirs(dirs)

  // ─── Cached compiler infrastructure ───────────────────────────────────────
  // Safe to share: immutable values and stateless objects.
  // NOT cached: Compilers/AnalyzingCompiler — their ClassLoaderCache uses HashMap
  // (not thread-safe) so they must be created fresh per compilation.
  // The Scala compiler classes themselves are cached in ScalaInstance.loader()
  // (via CompilerResolver.instanceCache), so fresh ClassLoaderCache only re-loads
  // the small bridge classes, not the full compiler.

  /** Singleton incremental compiler — stateless, thread-safe. */
  private lazy val incrementalCompiler: IncrementalCompiler = ZincUtil.defaultIncrementalCompiler

  /** Counter for naming each ECJ compile thread uniquely. Used by jstack-readable thread names and by the abandoned-thread registry below.
    */
  private[analysis] val ecjThreadCounter: java.util.concurrent.atomic.AtomicLong = new java.util.concurrent.atomic.AtomicLong(0)

  /** Threads that didn't terminate within the 30s post-cancel join. Identity-set so a thread that eventually self-completes (via the finally in its run body)
    * removes itself; operators reading `abandonedEcjThreadsSnapshot` get an accurate live count. See `runEcj` for context — known leak when the
    * CompilationProgress bridge is unavailable and the user cancels mid-compile.
    */
  private[analysis] val abandonedEcjThreads: java.util.Set[Thread] =
    java.util.Collections.newSetFromMap(new java.util.concurrent.ConcurrentHashMap[Thread, java.lang.Boolean]())

  /** Snapshot of currently-leaked ECJ compile threads. Intended for diagnostics (oncall, support). */
  def abandonedEcjThreadsSnapshot: List[(String, Long)] = {
    val out = List.newBuilder[(String, Long)]
    abandonedEcjThreads.forEach(t => out += ((t.getName, bleep.internal.threadId(t))))
    out.result()
  }

  /** Cached ZincScalaInstance per Scala version. Immutable, safe to share. */
  private val scalaInstanceCache = new java.util.concurrent.ConcurrentHashMap[String, ZincScalaInstance]()

  /** Cached bridge jar per Scala version. Avoids coursier I/O on every compile. */
  private val bridgeCache = new java.util.concurrent.ConcurrentHashMap[String, Path]()

  /** Cached ECJ jars per ECJ version. Same reason as [[bridgeCache]]: without this, every compile of an ECJ project runs a fresh coursier resolution, because
    * the compilers (and with them the ECJ classloader) are built per compile.
    */
  private val ecjJarCache = new java.util.concurrent.ConcurrentHashMap[String, Seq[Path]]()

  /** Cached ECJ classloader per ECJ version, because ECJ's caches are `static` and therefore per-classloader.
    *
    * `org.eclipse.jdt.internal.compiler.util.JRTUtil` keeps the JDK module image in statics: `images`, `ctSymFiles`, `JRT_FILE_SYSTEMS`, and `classCache` (a
    * `SoftClassCache` of already-parsed JDK class files). A fresh classloader per compile discards all four, so every Java compile re-opens `ct.sym` as a zip
    * filesystem and re-reads every JDK class it touches from scratch. Allocation profiling of a loaded daemon put 26% of ALL heap allocation in
    * `ClasspathJep247Jdk12.findClass` -> `ZipFileSystem.getPath`, churning `ZipPath` and `byte[]` — that is this, and it scales with the number of Java
    * compiles.
    *
    * Sharing one loader across concurrent compiles is also the way ECJ is meant to be used (the Eclipse IDE reuses it for the life of the process); those
    * statics are concurrent structures. Only the loader is shared — `EcjCompiler` still gets a per-compile cancellation token and progress listener.
    *
    * Never closed, deliberately: it lives as long as the daemon, and closing it would throw away the caches that are the entire point. What that retains is
    * bounded by the number of distinct ECJ versions the daemon serves — normally one — not by compiles or workspaces: 807 classes of metaspace per version,
    * plus a `SoftClassCache` the GC can reclaim under pressure. The previous code paid that class-loading cost per compile instead.
    */
  private val ecjClassLoaderCache = new java.util.concurrent.ConcurrentHashMap[String, java.net.URLClassLoader]()

  /** Threads each analysis read/write may use.
    *
    * Zinc defaults this to `availableProcessors()`, which assumes one build at a time. This daemon runs up to `parallelism` operations at once, each loading
    * several dependency analyses, so the default would multiply out to hundreds of threads competing for the same disk — the oversubscription the machine
    * governor exists to prevent. Analysis I/O is not the bottleneck a compile waits on; four is enough to overlap decompression with parsing.
    */
  private val AnalysisIoParallelism: Int = 4

  /** The analysis store, in zinc 2's consistent format.
    *
    * `reproducible = true` (zinc's own default) writes byte-identical files for identical inputs, normalising the timestamps that would otherwise make two
    * worktrees' analyses differ despite describing the same code. That is what makes content-level dedup possible at all — see [[AnalysisCache]].
    *
    * `file` and `analysisFile` differ on the write path, which serialises to a temp file and renames; the mappers must still be built from the real
    * destination, since they relativise against its build directory.
    */
  private def analysisStore(file: Path, analysisFile: Path): xsbti.compile.AnalysisStore =
    sbt.internal.inc.consistent.ConsistentFileAnalysisStore.binary(
      file.toFile,
      analysisMappers(analysisFile),
      reproducible = true,
      parallelism = AnalysisIoParallelism
    )

  /** Create ReadWriteMappers for portable zinc analysis.
    *
    * The build dir is inferred by finding `.bleep/` in the analysis file path. Three machine-dependent path roots are relativized/rebased:
    *   - `${BASE}/` — build directory (sources, output dirs)
    *   - `${LIB}/` — coursier cache (library JARs)
    *   - `${JDK}/` — JDK installation (runtime classes)
    *
    * Paths not under any known root are stored absolute (assumed same-machine). This handles both cross-machine portability (remote cache) and backward
    * compatibility (old analysis files without markers load fine).
    */
  private[analysis] def analysisMappers(analysisFile: Path): xsbti.compile.analysis.ReadWriteMappers = {
    val buildDir = inferBuildDir(analysisFile)
    buildDir match {
      case Some(bd) =>
        debug(s"[ZincBridge] Using portable mappers for $analysisFile (buildDir=$bd)")
        new xsbti.compile.analysis.ReadWriteMappers(
          PortableAnalysisMappers.readMapper(bd),
          PortableAnalysisMappers.writeMapper(bd)
        )
      case None =>
        debug(s"[ZincBridge] Cannot infer build dir from $analysisFile — using empty mappers")
        xsbti.compile.analysis.ReadWriteMappers.getEmptyMappers()
    }
  }

  /** Infer the build directory by finding `.bleep/` in the path. */
  private[analysis] def inferBuildDir(analysisFile: Path): Option[Path] = {
    var p = analysisFile.toAbsolutePath.normalize().getParent
    while (p != null) {
      if (p.getFileName != null && p.getFileName.toString == ".bleep") {
        return Some(p.getParent)
      }
      p = p.getParent
    }
    None
  }

  // ─── Pre-Zinc noop detection via unix:ctime manifest ──────────────────────
  // On macOS/Linux, st_ctime (inode change time) is kernel-managed and updated
  // by ALL file operations (cp, mv, rsync -a, tar x, touch -t, echo >, git ops).
  // Non-root users cannot fake it. This gives a reliable "was this file touched?"
  // signal without reading file contents (~3-5μs/call vs ~3ms/file for FarmHash).
  //
  // Manifest data types + serialization live in bleep-core's NoopManifestStore so
  // RemoteCache.Pull can regenerate them locally after extraction.

  import NoopManifestStore.{FileStatEntry, NoopManifest}

  private val noopManifestCache = new java.util.concurrent.ConcurrentHashMap[Path, NoopManifest]()
  private def ctimeAvailable: Boolean = NoopManifestStore.ctimeAvailable

  private val debugLogFile = Path.of(System.getProperty("user.home"), ".bleep", "zinc-debug.log")
  private val debugEnabled = System.getProperty("bleep.zinc.debug", "false").toBoolean

  private[analysis] def debug(msg: => String): Unit = {
    // Only print to stderr if debug is explicitly enabled via -Dbleep.zinc.debug=true
    if (debugEnabled) {
      System.err.println(s"[ZincBridge-DEBUG] $msg")
    }
    // Write to file for diagnostics (silent failure)
    try {
      Files.createDirectories(debugLogFile.getParent)
      val _ = Files.writeString(
        debugLogFile,
        s"[${java.time.LocalDateTime.now}] $msg\n",
        StandardOpenOption.CREATE,
        StandardOpenOption.APPEND
      )
    } catch {
      case _: Exception => () // Silent failure for file logging
    }
  }

  /** Check if a project is a noop (nothing changed since last successful compile).
    *
    * Uses the ctime manifest to detect changes without any Zinc work. Intended to be called BEFORE acquiring compile semaphore / heap pressure gate so that
    * noop projects don't consume concurrency slots or wait for memory.
    *
    * @return
    *   Some(result) if noop, None if compilation is needed
    */
  def isNoop(
      config: ProjectConfig,
      language: ProjectLanguage.ScalaJava,
      dependencyAnalyses: Map[Path, Path],
      ecjVersion: Option[String]
  ): Option[ProjectCompileSuccess] = {
    val analysisDir = config.analysisDir.getOrElse(config.outputDir.resolve(".zinc"))
    val analysisFile = analysisDir.resolve("analysis.zip")
    checkNoopFromDirs(analysisFile, config.sources, dependencyAnalyses, config.classpath, language, ecjVersion, config.determinants, config.buildDir).toOption
  }

  /** Compile a Scala/Java project using Zinc.
    *
    * @param config
    *   project configuration
    * @param language
    *   Scala/Java language settings
    * @param diagnosticListener
    *   receives compilation diagnostics
    * @param cancellationToken
    *   for cancellation support
    * @param dependencyAnalyses
    *   analysis files from dependent projects (keyed by output dir)
    * @param progressListener
    *   receives compilation progress updates
    * @param ecjVersion
    *   optional ECJ version - if set, uses ECJ instead of javac
    * @return
    *   compilation result
    */
  def compile(
      config: ProjectConfig,
      language: ProjectLanguage.ScalaJava,
      diagnosticListener: DiagnosticListener,
      cancellationToken: CancellationToken,
      dependencyAnalyses: Map[Path, Path],
      progressListener: ProgressListener,
      ecjVersion: Option[String],
      analyses: AnalysisCache.Ref
  ): IO[ProjectCompileResult] = IO.interruptible {
    debug(s"[ZincBridge] compile() called for ${config.name}")
    Files.createDirectories(config.outputDir)

    val analysisDir = config.analysisDir.getOrElse(config.outputDir.resolve(".zinc"))
    Files.createDirectories(analysisDir)
    val analysisFile = analysisDir.resolve("analysis.zip")

    val sources = collectSources(config.sources, config.buildDir)
    if (sources.isEmpty) {
      ProjectCompileSuccess(config.outputDir, Set.empty, Some(analysisFile))
    } else {
      // Allocation is measured HERE, around the body of the `IO.interruptible`, because
      // `getThreadAllocatedBytes` is per thread and this block is the one place a compile is
      // pinned to one. Measured at the BSP layer instead — around the IO rather than inside it —
      // the fiber had usually moved between start and end, and attribution succeeded for 1% of
      // 34k compiles, all of them the trivial ones that never yielded.
      val begin = bleep.bsp.BspMetrics.threadAllocatedBytes()
      val startMs = System.currentTimeMillis()
      val result =
        compileOnce(
          config,
          sources,
          language,
          diagnosticListener,
          cancellationToken,
          dependencyAnalyses,
          progressListener,
          ecjVersion,
          analysisFile,
          analyses
        )
      val end = bleep.bsp.BspMetrics.threadAllocatedBytes()
      if (begin >= 0 && end >= begin)
        bleep.bsp.BspMetrics.recordCompileAllocation(config.name, end - begin, System.currentTimeMillis() - startMs)
      result
    }
  }

  // ─── Noop manifest: check ────────────────────────────────────────────────

  /** Load and validate the noop manifest: cache lookup → disk fallback → dep analysis check → output dir check.
    *
    * Returns the validated manifest, or None if any shared validation fails. Callers still need to check sources.
    */
  private def loadAndValidateManifest(
      analysisFile: Path,
      dependencyAnalyses: Map[Path, Path],
      classpath: Seq[Path],
      language: ProjectLanguage.ScalaJava,
      ecjVersion: Option[String],
      determinants: OutputDeterminants,
      buildDir: Path
  ): Either[String, NoopManifest] = {
    if (!ctimeAvailable) return Left("ctime unavailable on this platform")

    val manifest = {
      val mem = noopManifestCache.get(analysisFile)
      if (mem != null) mem
      else {
        NoopManifestStore.load(analysisFile) match {
          case Some(disk) =>
            noopManifestCache.put(analysisFile, disk)
            disk
          case None => return Left("no manifest on disk")
        }
      }
    }

    // Options hash (cheap)
    val currentHash = computeOptionsHash(language, ecjVersion, determinants, buildDir)
    if (currentHash != manifest.optionsHash) return Left("compiler options changed")

    // Dependency analysis mtimes
    if (dependencyAnalyses.size != manifest.depAnalysisStats.size)
      return Left(s"dependency count changed (${manifest.depAnalysisStats.size} -> ${dependencyAnalyses.size})")
    val depIter = dependencyAnalyses.iterator
    while (depIter.hasNext) {
      val (outputDir, depAnalysisFile) = depIter.next()
      manifest.depAnalysisStats.get(outputDir) match {
        case None           => return Left(s"new dependency not in manifest: $outputDir")
        case Some(expected) =>
          if (!Files.exists(depAnalysisFile)) return Left(s"dependency analysis missing: $depAnalysisFile")
          val actualMtime = Files.getLastModifiedTime(depAnalysisFile).toMillis
          if (actualMtime != expected.mtimeMillis)
            // The dependency recompiled. That moves the mtime whether or not the analysis actually
            // changed, and a reproducible analysis format means "recompiled to the same thing" is
            // common. Compare the bytes before making zinc work it out.
            // `hashContent` returning `None` (the dependency's analysis vanishing mid-read, concurrently replaced by its own recompile's atomic rename) is
            // treated the same as a real mismatch: decline the fast path, don't risk trusting a value that couldn't actually be determined.
            if (expected.contentHash == 0L || !NoopManifestStore.hashContent(depAnalysisFile).contains(expected.contentHash))
              return Left(s"dependency analysis content changed: $depAnalysisFile")
      }
    }

    // External classpath entries (resolved dependency jars — not another project's own output dir, see NoopManifestStore.regenerateFromLocal's doc
    // comment). This is the ONE check in this whole shared validation that notices a project's own `dependencies:` changing — adding, removing or
    // swapping a coordinate touches no source file and no dependent project's analysis, so without this every other check here would still agree
    // "nothing changed" and the fast path would keep serving classfiles compiled against a classpath this project no longer declares.
    val externalClasspath = classpath.filter(Files.isRegularFile(_))
    if (externalClasspath.size != manifest.classpathStats.size)
      return Left(s"classpath entry count changed (${manifest.classpathStats.size} -> ${externalClasspath.size})")
    val cpIter = externalClasspath.iterator
    while (cpIter.hasNext) {
      val entry = cpIter.next()
      manifest.classpathStats.get(entry) match {
        case None           => return Left(s"new classpath entry not in manifest: $entry")
        case Some(expected) =>
          val stat = statFile(entry)
          if (stat.ctimeMillis != expected.ctimeMillis || stat.mtimeMillis != expected.mtimeMillis || stat.size != expected.size)
            return Left(s"classpath entry changed: $entry")
      }
    }

    // Output validation: verify that output directories haven't changed.
    // Directory mtime changes when files are added/deleted/renamed (POSIX guarantee).
    // This catches: bleep clean, manual rm, individual class file deletion, external tools.
    // Much cheaper than checking individual class files (5-20 dirs vs hundreds/thousands of files).
    if (manifest.outputDirStats.isEmpty) {
      // No output dirs recorded (empty compile or old manifest) — skip check
    } else {
      val outIter = manifest.outputDirStats.iterator
      while (outIter.hasNext) {
        val (dir, expected) = outIter.next()
        if (!Files.isDirectory(dir)) {
          noopManifestCache.remove(analysisFile)
          return Left(s"output dir gone: $dir")
        }
        val stat = statFile(dir)
        if (stat.ctimeMillis != expected.ctimeMillis || stat.mtimeMillis != expected.mtimeMillis) {
          noopManifestCache.remove(analysisFile)
          return Left(
            s"output dir stat changed: $dir (ctime ${expected.ctimeMillis}->${stat.ctimeMillis}, mtime ${expected.mtimeMillis}->${stat.mtimeMillis})"
          )
        }
      }
    }
    // Also verify analysis file still exists
    if (!Files.exists(analysisFile)) {
      noopManifestCache.remove(analysisFile)
      return Left("analysis file missing")
    }

    Right(manifest)
  }

  /** Check noop using source DIRECTORIES (no file walk).
    *
    * Instead of walking directories to collect sources, this checks:
    *   1. Source directory stats (mtime changes when files are added/deleted/renamed — POSIX guarantee)
    *   2. Per-source file stats from the manifest's recorded paths
    *
    * This avoids the O(files) directory walk entirely, making the noop check O(dirs + recorded_files) with pure stat calls.
    */
  private def checkNoopFromDirs(
      analysisFile: Path,
      sourceDirs: Set[Path],
      dependencyAnalyses: Map[Path, Path],
      classpath: Seq[Path],
      language: ProjectLanguage.ScalaJava,
      ecjVersion: Option[String],
      determinants: OutputDeterminants,
      buildDir: Path
  ): Either[String, ProjectCompileSuccess] = {
    val manifest = loadAndValidateManifest(analysisFile, dependencyAnalyses, classpath, language, ecjVersion, determinants, buildDir) match {
      case Right(m)     => m
      case Left(reason) => return Left(reason)
    }

    // The configured source roots must all be recorded — otherwise the build's `sources`
    // changed since the manifest was written and none of the recorded stats describe it.
    val normalizedDirs = removeNestedDirs(sourceDirs)
    normalizedDirs.find(d => !manifest.sourceDirStats.contains(d)) match {
      case Some(d) => return Left(s"source root not in manifest: $d")
      case None    => ()
    }

    // And the reverse: no root the manifest recorded may have dropped out of the current config.
    // `sourceDirStats` is flat — root dirs and every nested subdir in one map, see
    // `regenerateFromLocal` — with no separate record of which entries were roots. Recover them
    // structurally instead: a root is exactly an entry whose PARENT is itself absent from the map,
    // since `collectDirsRecursively` walks every directory from a root downward and `removeNestedDirs`
    // keeps roots from nesting under each other at write time.
    //
    // Catches: a source root removed from `sources:` whose directory is still physically present
    // with unchanged content — e.g. a project's own manifest surviving a config edit that dropped a
    // root without deleting the directory. Without this, the dropped root's files stay invisible to
    // this O(dirs) check (the one-directional check above only asks "is every current root recorded",
    // never "is every recorded root still current"), and a noop trusts classes compiled from a
    // directory the current build no longer wants.
    val recordedRoots = manifest.sourceDirStats.keySet.filter(d => !manifest.sourceDirStats.contains(d.getParent))
    recordedRoots.find(d => !normalizedDirs.contains(d)) match {
      case Some(d) => return Left(s"manifest source root no longer configured: $d")
      case None    => ()
    }

    // Check every recorded source directory (roots + nested subdirs) — a dir's mtime moves
    // when a file is added/deleted/renamed directly inside it. Iterating the *recorded* set
    // rather than walking the tree keeps this O(dirs) pure stats, and still catches
    // additions: the new file's parent dir is itself recorded. A recorded dir that no
    // longer exists is likewise a miss.
    val dirIter = manifest.sourceDirStats.iterator
    while (dirIter.hasNext) {
      val (dir, expected) = dirIter.next()
      if (!Files.isDirectory(dir)) return Left(s"source dir gone: $dir")
      val stat = statFile(dir)
      if (stat.ctimeMillis != expected.ctimeMillis || stat.mtimeMillis != expected.mtimeMillis)
        return Left(s"source dir stat changed: $dir (ctime ${expected.ctimeMillis}->${stat.ctimeMillis}, mtime ${expected.mtimeMillis}->${stat.mtimeMillis})")
    }

    // Check per-source file stats (from manifest's recorded paths — no directory walk)
    val srcIter = manifest.sourceStats.iterator
    while (srcIter.hasNext) {
      val (path, expected) = srcIter.next()
      if (!Files.exists(path)) return Left(s"source gone: $path")
      val stat = statFile(path)
      if (stat.size != expected.size) return Left(s"source size changed: $path (${expected.size} -> ${stat.size})")
      if (stat.ctimeMillis != expected.ctimeMillis || stat.mtimeMillis != expected.mtimeMillis)
        if (!contentUnchanged(path, expected)) return Left(s"source content changed: $path")
    }

    Right(manifest.cachedResult)
  }

  /** Check noop using an already-collected source file array.
    *
    * Check order (cheapest first):
    *   1. Shared validation (ctime, manifest load, options hash, deps, output dir)
    *   2. Source count match
    *   3. Per-source (ctime, mtime, size) check
    *
    * Any mismatch → None (fall through to Zinc).
    */
  private def checkNoopManifest(
      analysisFile: Path,
      sources: Array[VirtualFile],
      dependencyAnalyses: Map[Path, Path],
      classpath: Seq[Path],
      language: ProjectLanguage.ScalaJava,
      ecjVersion: Option[String],
      determinants: OutputDeterminants,
      buildDir: Path
  ): Either[String, ProjectCompileSuccess] = {
    val manifest = loadAndValidateManifest(analysisFile, dependencyAnalyses, classpath, language, ecjVersion, determinants, buildDir) match {
      case Right(m)     => m
      case Left(reason) => return Left(reason)
    }

    // Source count
    if (sources.length != manifest.sourceStats.size)
      return Left(s"source count changed (${manifest.sourceStats.size} -> ${sources.length})")

    // Per-source stat check
    val srcIter = sources.iterator
    while (srcIter.hasNext) {
      val vf = srcIter.next()
      val path = vf match {
        case pvf: PlainVirtualFile => pvf.path
        case other                 => Path.of(other.id())
      }
      manifest.sourceStats.get(path) match {
        case None           => return Left(s"source not in manifest: $path")
        case Some(expected) =>
          val stat = statFile(path)
          if (stat.size != expected.size) return Left(s"source size changed: $path (${expected.size} -> ${stat.size})")
          if (stat.ctimeMillis != expected.ctimeMillis || stat.mtimeMillis != expected.mtimeMillis)
            // Timestamps moved but the size did not. A checkout, a formatter or a generator
            // re-emitting identical bytes lands here, and zinc would go on to hash the content and
            // find nothing to do. Hash it now instead: one file read against a full invalidation.
            if (!contentUnchanged(path, expected)) return Left(s"source content changed: $path")
      }
    }

    Right(manifest.cachedResult)
  }

  private def statFile(path: Path): FileStatEntry = NoopManifestStore.statFile(path)

  /** Whether a source whose timestamps moved still has the bytes the manifest recorded.
    *
    * A manifest written before content hashes existed stores 0, which cannot prove anything — those decline as they always did, and the next successful compile
    * rewrites the manifest with a hash.
    */
  private def contentUnchanged(path: Path, expected: FileStatEntry): Boolean =
    expected.contentHash != 0L && NoopManifestStore.hashContent(path).contains(expected.contentHash)

  private def computeOptionsHash(language: ProjectLanguage.ScalaJava, ecjVersion: Option[String], determinants: OutputDeterminants, buildDir: Path): Long =
    NoopManifestStore.computeOptionsHash(language, ecjVersion, determinants, buildDir)

  // ─── Noop manifest: save ────────────────────────────────────────────────

  /** Save a noop manifest after successful compilation. Walks the source VirtualFiles to extract paths, then delegates to NoopManifestStore. */
  private def saveNoopManifest(
      analysisFile: Path,
      sourceDirs: Set[Path],
      sources: Array[VirtualFile],
      dependencyAnalyses: Map[Path, Path],
      classpath: Seq[Path],
      language: ProjectLanguage.ScalaJava,
      ecjVersion: Option[String],
      determinants: OutputDeterminants,
      result: ProjectCompileSuccess,
      buildDir: Path
  ): Unit = {
    val sourcePaths = new Array[Path](sources.length)
    var i = 0
    while (i < sources.length) {
      sourcePaths(i) = sources(i) match {
        case pvf: PlainVirtualFile => pvf.path
        case other                 => Path.of(other.id())
      }
      i += 1
    }

    NoopManifestStore.regenerateFromLocal(
      analysisFile,
      sourceDirs,
      sourcePaths,
      dependencyAnalyses,
      classpath,
      language,
      ecjVersion,
      determinants,
      result,
      buildDir
    ) match {
      case Some(manifest) => noopManifestCache.put(analysisFile, manifest): Unit
      case None           => () // ctime unavailable (Windows) — manifest disabled
    }
  }

  // Noop manifest disk I/O lives in NoopManifestStore (bleep-core).

  /** Run a single compilation attempt. Unexpected Zinc exceptions propagate. On cancellation, the analysis file is preserved so the next compile can be
    * incremental. Corrupt analysis is detected and cleaned automatically.
    */
  private def compileOnce(
      config: ProjectConfig,
      sources: Array[VirtualFile],
      language: ProjectLanguage.ScalaJava,
      diagnosticListener: DiagnosticListener,
      cancellationToken: CancellationToken,
      dependencyAnalyses: Map[Path, Path],
      progressListener: ProgressListener,
      ecjVersion: Option[String],
      analysisFile: Path,
      analyses: AnalysisCache.Ref
  ): ProjectCompileResult = {
    // Fast path: check noop manifest BEFORE any Zinc work (loading analysis,
    // creating compilers, hashing files). This skips ~5s of FarmHash I/O per
    // project on noop builds by using unix:ctime as a reliable change detector.
    // Why the fast path declined, kept so it can be compared against zinc's own verdict below.
    val noopDeclinedBecause: String =
      checkNoopManifest(analysisFile, sources, dependencyAnalyses, config.classpath, language, ecjVersion, config.determinants, config.buildDir) match {
        case Right(cachedResult) =>
          diagnosticListener.onCompilationReason(config.name, CompilationReason.UpToDate)
          return cachedResult
        case Left(reason) => reason
      }

    val (scalaInstance, bridgeJar) = language.compilerProject match {
      case None     => (getScalaInstance(language.scalaVersion), getBridge(language.scalaVersion))
      case Some(pc) =>
        val identity = config.determinants.compiler.getOrElse(
          throw new bleep.BleepException.Text(s"${config.name}: compiled by project ${pc.name}, but no identity was determined for that compiler")
        )
        val built = getProjectCompiler(language.scalaVersion, identity, pc, config.buildDir)
        (built.scalaInstance, built.bridgeJar)
    }
    val compilers = createCompilers(scalaInstance, bridgeJar, ecjVersion, cancellationToken, progressListener)
    val logger = new BleepLogger(diagnosticListener)
    val reporter = new BleepReporter(diagnosticListener, config.buildDir)

    val previousResult = loadPreviousResult(analysisFile)
    val hasPrevAnalysis = previousResult.analysis().isPresent
    debug(s"[ZincBridge] ${config.name}: ${sources.length} sources, hasPreviousAnalysis=$hasPrevAnalysis, outputDir=${config.outputDir}")

    // Signal reading-analysis phase with tracked API count
    val trackedApis = if (hasPrevAnalysis) {
      previousResult.analysis().get().asInstanceOf[sbt.internal.inc.Analysis].apis.internal.size
    } else 0
    diagnosticListener.onCompilePhase(config.name, CompilePhase.ReadingAnalysis(trackedApis))

    // When there's no analysis but old class files exist (e.g. manual clean or
    // corrupt analysis deletion), we must clear the output directory.
    // Without this, zinc does a clean compile (all sources) but the output dir is
    // on the classpath (for incremental Java compilation), so javac sees both the
    // stale .class files AND the source files → "duplicate class" errors.
    if (!hasPrevAnalysis && Files.exists(config.outputDir)) {
      debug(s"[ZincBridge] No analysis for ${config.name} — clearing stale class files from ${config.outputDir}")
      bleep.internal.FileUtils.deleteDirectory(config.outputDir)
      Files.createDirectories(config.outputDir): Unit
    }

    // Emit CompilationReason so the client display shows "Compiling: project-name ..."
    if (!hasPrevAnalysis) {
      diagnosticListener.onCompilationReason(config.name, CompilationReason.CleanBuild)
    } else {
      diagnosticListener.onCompilationReason(config.name, CompilationReason.Incremental(sources.length, Nil, Nil))
    }

    // For first compile (no previous analysis), report all source files upfront
    if (!hasPrevAnalysis) {
      sources.foreach { vf =>
        val path = vf match {
          case pvf: PlainVirtualFile => pvf.path
          case other                 => Path.of(other.id())
        }
        diagnosticListener.onCompileFile(path, Some("zinc-initial"))
      }
    }

    val inputs = createInputs(
      config,
      sources,
      language,
      compilers,
      previousResult,
      reporter,
      dependencyAnalyses,
      progressListener,
      cancellationToken,
      diagnosticListener,
      analyses
    )

    val compiler = incrementalCompiler

    // Ensure analysis directory exists (may have been deleted by stale-class-files guard above)
    Files.createDirectories(analysisFile.getParent)

    // Signal analyzing phase — zinc will compute invalidation before the first advance() callback
    diagnosticListener.onCompilePhase(config.name, CompilePhase.Analyzing)

    try {
      // Detailed diagnostics: compare previous vs current setup to understand why zinc recompiles
      if (hasPrevAnalysis) {
        val prevSetup = inputs.previousResult().setup()
        if (prevSetup.isPresent) {
          val prev = prevSetup.get()
          val curr = inputs.options()
          val prevOut = prev.output.getSingleOutputAsPath.map(_.toString).orElse("?")
          val currOut = curr.classesDirectory().toString
          val outputMatch = prevOut == currOut
          val prevCpLen = prev.options.classpathHash.length
          val currCpLen = curr.classpath().length
          // Check classpath hash match by comparing file paths
          val prevCpPaths = prev.options.classpathHash.map(_.file().toString).sorted
          val currCpPaths = curr.classpath().map(_.id()).sorted
          val cpPathsMatch = java.util.Arrays.equals(prevCpPaths.asInstanceOf[Array[AnyRef]], currCpPaths.asInstanceOf[Array[AnyRef]])
          debug(
            s"[ZincBridge] SETUP CHECK for ${config.name}: outputMatch=$outputMatch (prev=$prevOut, curr=$currOut), cpLenMatch=${prevCpLen == currCpLen} ($prevCpLen vs $currCpLen), cpPathsMatch=$cpPathsMatch"
          )
          if (!cpPathsMatch && prevCpLen == currCpLen) {
            // Find first mismatch
            val zipped = prevCpPaths.zip(currCpPaths)
            zipped.find { case (a, b) => a != b }.foreach { case (prev, curr) =>
              debug(s"[ZincBridge] CLASSPATH MISMATCH for ${config.name}: prev=$prev, curr=$curr")
            }
          }
        }
      }
      debug(s"[ZincBridge] Starting compilation for ${config.name}")
      val result = compiler.compile(inputs, logger)
      debug(s"[ZincBridge] Compilation done for ${config.name}, hasModified=${result.hasModified}")

      // Retroactively mark up-to-date if incremental analysis found nothing to recompile
      if (hasPrevAnalysis && !result.hasModified) {
        diagnosticListener.onCompilationReason(config.name, CompilationReason.UpToDate)
        // The fast path said "something changed" and zinc, having done the full invalidation,
        // disagreed. Every one of these is a compile that could have cost nothing and instead
        // paid for loading the analysis and computing invalidation — measured at ~70% of all
        // compile phase time, across 83% of the compiles that get this far. The reason is the
        // lead: it names which stat the manifest tripped on.
        debug(s"[ZincBridge] noop_disagreement ${config.name}: fast path declined ($noopDeclinedBecause), zinc recompiled nothing")
        bleep.bsp.BspMetrics.recordNoopDisagreement(config.name, noopDeclinedBecause)
      }

      // Zinc swallows cancellation: `Incremental.compile` catches `xsbti.CompileCancelled`
      // and returns `(hasModified = false, previous)` — i.e. a cancelled compile is
      // indistinguishable from an up-to-date one by return value alone. Ask the token
      // instead. Persisting anything here would record the *edited* sources as up-to-date
      // against the *old* analysis, so the edit stays invisible until its content changes
      // again. Fail loudly rather than cache a lie.
      if (cancellationToken.isCancelled) {
        debug(s"[ZincBridge] Compilation cancelled for ${config.name} — discarding analysis and noop manifest")
        return ProjectCompileCancelled(KillReason.UserRequest)
      }

      // Save analysis when compilation produced changes OR when there was no previous
      // analysis (clean build). Without saving, downstream projects get a missing/null
      // analysis → NPE.
      if (result.hasModified || !hasPrevAnalysis) {
        diagnosticListener.onCompilePhase(config.name, CompilePhase.SavingAnalysis)
        debug(s"[ZincBridge] Saving analysis for ${config.name}")
        saveAnalysis(analysisFile, result.analysis, result.setup, analyses)
        checkCaseInsensitiveCollisions(result.analysis, config.name, diagnosticListener)
        checkAnalysisPortability(result.analysis, analysisFile)
      }

      val classFiles = collectClassFiles(config.outputDir)
      val success = ProjectCompileSuccess(config.outputDir, classFiles, Some(analysisFile))
      saveNoopManifest(
        analysisFile,
        config.sources,
        sources,
        dependencyAnalyses,
        config.classpath,
        language,
        ecjVersion,
        config.determinants,
        success,
        config.buildDir
      )
      success
    } catch {
      case e: xsbti.CompileFailed =>
        ProjectCompileFailure(e.problems.toList.map(p => problemToError(p, config.buildDir)))
      case e: IllegalArgumentException if e.getMessage == "requirement failed" =>
        // Corrupt analysis — wipe and signal clean rebuild needed
        System.err.println(s"[ZincBridge] ${config.name}: corrupt analysis detected (${e.getMessage}), deleting for clean rebuild")
        Files.deleteIfExists(analysisFile)
        analyses.invalidate(analysisFile)
        noopManifestCache.remove(analysisFile)
        if (Files.exists(config.outputDir)) {
          bleep.internal.FileUtils.deleteDirectory(config.outputDir)
          Files.createDirectories(config.outputDir): Unit
        }
        ProjectCompileFailure(
          List(
            CompilerError(
              path = None,
              line = 0,
              column = 0,
              message = "Corrupt incremental state detected, cleaned. Please recompile.",
              rendered = None,
              severity = CompilerError.Severity.Error
            )
          )
        )
      // Don't trap fatal errors or cancellation — let them propagate. ThreadDeath matched
      // by class name to avoid the (deprecated) static type reference under -Werror.
      case e: Throwable if e.isInstanceOf[VirtualMachineError] || e.isInstanceOf[InterruptedException] || e.getClass.getName == "java.lang.ThreadDeath" =>
        throw e
      case e: Throwable =>
        // Anything else (NoClassDefFoundError, IOException, generic RuntimeException, ...) leaves the
        // analysis store and outputDir in a half-written state. Clear the in-memory caches keyed on
        // analysisFile so the next compile doesn't observe stale state, and surface a structured
        // failure with the underlying exception named so the user sees something actionable instead
        // of a raw Zinc stack trace via BSP.
        analyses.invalidate(analysisFile)
        noopManifestCache.remove(analysisFile)
        val rendered = {
          val sw = new java.io.StringWriter
          e.printStackTrace(new java.io.PrintWriter(sw))
          sw.toString
        }
        System.err.println(s"[ZincBridge] ${config.name}: unexpected ${e.getClass.getName} during compile, cleared caches: ${e.getMessage}")
        ProjectCompileFailure(
          List(
            CompilerError(
              path = None,
              line = 0,
              column = 0,
              message = s"Unexpected ${e.getClass.getSimpleName} during compile of ${config.name}: ${e.getMessage}. " +
                "Caches cleared; please retry. If this persists, run `bleep clean` for the project.",
              rendered = Some(rendered),
              severity = CompilerError.Severity.Error
            )
          )
        )
    }
  }

  /** The walk itself lives in [[CompileInputs.sourceFiles]], shared with the BSP dispatch noop pre-check — this just wraps each `Path` into the `VirtualFile`
    * Zinc wants, which is a `ZincBridge`-local concern `bleep-core` has no reason to depend on Zinc's types for.
    */
  private def collectSources(sourceDirs: Set[Path], buildDir: Path): Array[VirtualFile] =
    CompileInputs.sourceFiles(sourceDirs).map(p => PlainVirtualFile(p, buildDir))

  private def collectClassFiles(outputDir: Path): Set[Path] =
    if (Files.exists(outputDir)) {
      // Use Using to ensure Files.walk stream is properly closed
      scala.util
        .Using(Files.walk(outputDir)) { stream =>
          stream
            .iterator()
            .asScala
            .filter(p => p.toString.endsWith(".class"))
            .filter(Files.isRegularFile(_))
            .toSet
        }
        .getOrElse(Set.empty)
    } else {
      Set.empty
    }

  /** Check for class names that differ only in case, which cause silent file collisions on case-insensitive filesystems (macOS HFS+/APFS, Windows NTFS).
    *
    * Uses Zinc's in-memory analysis (apis.internal) which records class names from the compiler, not from the filesystem. This means it correctly detects both
    * names even when the filesystem has already silently clobbered one file with the other.
    *
    * Cost: O(n) string operations on class names already in memory. Zero I/O.
    */
  private def checkCaseInsensitiveCollisions(
      analysis: CompileAnalysis,
      projectName: String,
      diagnosticListener: DiagnosticListener
  ): Unit = {
    val internalAnalysis = analysis.asInstanceOf[sbt.internal.inc.Analysis]
    val classNames = internalAnalysis.apis.internal.keySet.toList
    val collisions = classNames.groupBy(_.toLowerCase).filter(_._2.size > 1)
    collisions.foreach { case (_, names) =>
      diagnosticListener.onDiagnostic(
        CompilerError(
          path = None,
          line = 0,
          column = 0,
          message = s"Case-insensitive class name collision in $projectName: ${names.sorted.mkString(" vs ")}. " +
            "These produce class files that overwrite each other on case-insensitive filesystems (macOS, Windows), causing NoClassDefFoundError.",
          rendered = None,
          severity = CompilerError.Severity.Error
        )
      )
    }
  }

  /** Check analysis portability and write warnings file next to analysis.zip. Read at push time. */
  private def checkAnalysisPortability(analysis: CompileAnalysis, analysisFile: Path): Unit = {
    val stamps = analysis.asInstanceOf[sbt.internal.inc.Analysis].stamps
    val allVfrs = stamps.sources.keySet ++ stamps.products.keySet ++ stamps.libraries.keySet
    val absoluteIds = allVfrs.iterator
      .map(_.id())
      .filter(id => !PortableAnalysisMappers.isMarkerPrefixed(id) && (id.startsWith("/") || (id.length > 2 && id.charAt(1) == ':')))
      .take(10)
      .toList

    val warningsFile = analysisFile.resolveSibling("portability-warnings")
    if (absoluteIds.nonEmpty) {
      Files.writeString(warningsFile, absoluteIds.mkString("\n")): Unit
    } else {
      Files.deleteIfExists(warningsFile): Unit
    }
  }

  // ─── Compilers built by a project in the build (`scala.compilerProject`) ───

  /** A compiler built in this build, loaded from a snapshot of its outputs. */
  private case class ProjectCompilerInstance(scalaInstance: ZincScalaInstance, bridgeJar: Path)

  /** Keyed by the compiler's identity (its project's content digest — see [[OutputDeterminants]]), so each distinct build of a compiler gets its own instance.
    */
  private val projectCompilerCache = new java.util.concurrent.ConcurrentHashMap[String, ProjectCompilerInstance]()

  /** Load a compiler built by a project, from jars snapshotted under `.bleep/compiler-snapshots/<identity>`.
    *
    * Never from the live output directories: the classloader reads classes lazily, long after it is created, and by then the compiler project may have been
    * rebuilt under it — a compiler assembled from two builds. Jars already in the classpath (coursier's) are immutable and used where they are.
    */
  private def getProjectCompiler(
      declaredVersion: String,
      identity: String,
      pc: bleep.ResolvedProject.Language.ProjectCompiler,
      buildDir: Path
  ): ProjectCompilerInstance =
    projectCompilerCache.computeIfAbsent(
      identity,
      _ => {
        val fingerprint = identity.replaceAll("[^A-Za-z0-9._-]", "_")
        val snapshotDir = buildDir.resolve(".bleep").resolve("compiler-snapshots").resolve(fingerprint)
        if (!Files.isDirectory(snapshotDir)) {
          val tmp = Files.createDirectories(snapshotDir.getParent).resolve(s"$fingerprint.tmp-${ProcessHandle.current().pid()}")
          Files.createDirectories(tmp)
          pc.classpath.zipWithIndex.foreach { case (entry, i) =>
            if (Files.isDirectory(entry)) jarDirectories(List(entry), tmp.resolve(f"$i%03d-${entry.getFileName}.jar"))
          }
          jarDirectories(pc.bridge.filter(Files.isDirectory(_)), tmp.resolve("bridge.jar"))
          try Files.move(tmp, snapshotDir, StandardCopyOption.ATOMIC_MOVE): Unit
          catch { case _: java.nio.file.FileAlreadyExistsException if Files.isDirectory(snapshotDir) => () } // another daemon snapshotted the same build
        }
        val jars: Array[File] = pc.classpath.zipWithIndex.collect {
          case (entry, i) if Files.isDirectory(entry)   => snapshotDir.resolve(f"$i%03d-${entry.getFileName}.jar").toFile
          case (entry, _) if Files.isRegularFile(entry) => entry.toFile
        }.toArray
        val compilerLoader = CompilerResolver.createCompilerClassLoader(jars.toSeq.map(_.toPath))
        val instance = new ZincScalaInstance {
          override def version(): String = declaredVersion
          override def libraryJars(): Array[File] = Array.empty
          override def compilerJars(): Array[File] = jars
          override def allJars(): Array[File] = jars
          override def otherJars(): Array[File] = Array.empty
          override def loaderLibraryOnly(): ClassLoader = compilerLoader
          override def loaderCompilerOnly(): ClassLoader = compilerLoader
          override def loader(): ClassLoader = compilerLoader
          override def actualVersion(): String = declaredVersion
        }
        ProjectCompilerInstance(instance, snapshotDir.resolve("bridge.jar"))
      }
    )

  /** Pack the contents of `dirs` into one jar. Later directories do not overwrite earlier ones' entries. */
  private def jarDirectories(dirs: List[Path], jar: Path): Unit = {
    val out = new java.util.zip.ZipOutputStream(Files.newOutputStream(jar))
    try {
      val seen = scala.collection.mutable.Set.empty[String]
      dirs.foreach { dir =>
        val stream = Files.walk(dir)
        try
          stream.iterator().asScala.filter(Files.isRegularFile(_)).toList.sortBy(_.toString).foreach { f =>
            val name = dir.relativize(f).toString.replace(File.separatorChar, '/')
            if (seen.add(name)) {
              val entry = new java.util.zip.ZipEntry(name)
              entry.setTime(0L)
              out.putNextEntry(entry)
              Files.copy(f, out)
              out.closeEntry()
            }
          }
        finally stream.close()
      }
    } finally out.close()
  }

  private def getScalaInstance(scalaVersion: String): ZincScalaInstance =
    scalaInstanceCache.computeIfAbsent(
      scalaVersion,
      sv => {
        val instance = CompilerResolver.getScalaCompiler(sv)
        val resolvedAllJars = instance.allJars.map(_.toFile).toArray

        val resolvedLibraryJars = resolvedAllJars.filter { f =>
          f.getName.contains("scala-library") || f.getName.contains("scala3-library")
        }
        val resolvedCompilerJars = resolvedAllJars.filter { f =>
          val name = f.getName
          name.contains("scala-compiler") || name.contains("scala3-compiler") ||
          name.contains("tasty-core") || name.contains("scala3-interfaces") ||
          name.contains("scala-asm") || name.contains("scala-reflect")
        }
        val resolvedOtherJars = resolvedAllJars.filterNot(j => resolvedLibraryJars.contains(j) || resolvedCompilerJars.contains(j))
        val resolvedLoader = instance.loader

        new ZincScalaInstance {
          override def version(): String = sv
          override def libraryJars(): Array[File] = resolvedLibraryJars
          override def compilerJars(): Array[File] = resolvedCompilerJars
          override def allJars(): Array[File] = resolvedAllJars
          override def otherJars(): Array[File] = resolvedOtherJars
          override def loaderLibraryOnly(): ClassLoader = resolvedLoader
          override def loaderCompilerOnly(): ClassLoader = resolvedLoader
          override def loader(): ClassLoader = resolvedLoader
          override def actualVersion(): String = sv
        }
      }
    )

  private def createCompilers(
      scalaInstance: ZincScalaInstance,
      bridgeJar: Path,
      ecjVersion: Option[String],
      cancellationToken: CancellationToken,
      progressListener: ProgressListener
  ): Compilers = {
    val classpathOptions = ClasspathOptionsUtil.noboot(scalaInstance.version)
    val cache = new ClassLoaderCache(new java.net.URLClassLoader(Array()))

    val scalaCompiler = new AnalyzingCompiler(
      scalaInstance,
      ZincCompilerUtil.constantBridgeProvider(scalaInstance, bridgeJar.toFile),
      classpathOptions,
      _ => (),
      Some(cache)
    )

    val javaTools = ecjVersion match {
      case Some(version) =>
        debug(s"[ZincBridge] Using ECJ version $version for Java compilation")
        createEcjTools(scalaInstance, classpathOptions, version, cancellationToken, progressListener)
      case None =>
        // the system javac, with processors and plugins loaded apart from the server's classes
        val javac = javax.tools.ToolProvider.getSystemJavaCompiler match {
          case null     => throw new IllegalStateException("The compile server runs on a JRE without javac")
          case compiler => new sbt.internal.inc.javac.LocalJavaCompiler(new IsolatedProcessorsJavaCompiler(compiler))
        }
        val javadoc = sbt.internal.inc.javac.JavaTools.directOrFork(scalaInstance, classpathOptions, None).javadoc()
        sbt.internal.inc.javac.JavaTools(javac, javadoc)
    }

    ZincUtil.compilers(javaTools, scalaCompiler)
  }

  /** Create JavaTools that use ECJ (Eclipse Compiler for Java) instead of javac */
  private def createEcjTools(
      scalaInstance: ZincScalaInstance,
      classpathOptions: ClasspathOptions,
      ecjVersion: String,
      cancellationToken: CancellationToken,
      progressListener: ProgressListener
  ): xsbti.compile.JavaTools = {
    val ecjClassLoader = getEcjClassLoader(ecjVersion)

    // Create a forked Java compiler that uses ECJ
    val ecjCompiler = new EcjCompiler(ecjClassLoader, cancellationToken, progressListener)

    // Use standard javadoc (ECJ doesn't include javadoc)
    val standardJavaTools = sbt.internal.inc.javac.JavaTools.directOrFork(
      scalaInstance,
      classpathOptions,
      None
    )

    new xsbti.compile.JavaTools {
      def javac(): xsbti.compile.JavaCompiler = ecjCompiler
      def javadoc(): xsbti.compile.Javadoc = standardJavaTools.javadoc()
    }
  }

  private def getEcjJars(version: String): Seq[Path] =
    ecjJarCache.computeIfAbsent(version, resolveEcj)

  private def getEcjClassLoader(version: String): java.net.URLClassLoader =
    ecjClassLoaderCache.computeIfAbsent(
      version,
      v => new java.net.URLClassLoader(getEcjJars(v).map(_.toUri.toURL).toArray, getClass.getClassLoader)
    )

  /** Resolve ECJ jars from Maven */
  private def resolveEcj(version: String): Seq[Path] = {
    val dep = bleep.model.Dep.Java("org.eclipse.jdt", "ecj", version)
    val combo = bleep.model.VersionCombo.Java
    dep.asJava(combo) match {
      case Right(javaDep) =>
        coursier
          .Fetch()
          .addDependencies(javaDep.dependency)
          .run()
          .map(_.toPath)
      case Left(e) =>
        throw new RuntimeException(s"Failed to resolve ECJ $version: $e")
    }
  }

  private def getBridge(scalaVersion: String): Path =
    bridgeCache.computeIfAbsent(scalaVersion, resolveBridge)

  private def resolveBridge(scalaVersion: String): Path = {
    val bridgeDep = if (scalaVersion.startsWith("3.")) {
      // scala3-sbt-bridge is a Java artifact, not a Scala artifact (no _3 suffix)
      s"org.scala-lang:scala3-sbt-bridge:$scalaVersion"
    } else if (scalaVersion.startsWith("2.13")) {
      s"org.scala-sbt::compiler-bridge:${bleep.model.Versions.CompilerBridge}"
    } else if (scalaVersion.startsWith("2.12")) {
      s"org.scala-sbt::compiler-bridge:${bleep.model.Versions.CompilerBridge}"
    } else {
      throw new IllegalArgumentException(s"Unsupported Scala version: $scalaVersion")
    }

    val dep = bleep.model.Dep.parse(bridgeDep) match {
      case Right(d) => d
      case Left(e)  => throw new RuntimeException(s"Failed to parse bridge dependency: $e")
    }

    val combo = bleep.model.VersionCombo.Jvm(bleep.model.VersionScala(scalaVersion))
    val jars = dep.asJava(combo) match {
      case Right(javaDep) =>
        coursier
          .Fetch()
          .addDependencies(javaDep.dependency)
          .run()
          .map(_.toPath)
      case Left(e) =>
        throw new RuntimeException(s"Failed to convert bridge dependency: $e")
    }

    jars
      .find(_.getFileName.toString.contains("bridge"))
      .getOrElse(
        jars.headOption.getOrElse(
          throw new RuntimeException(s"Could not resolve bridge for Scala $scalaVersion")
        )
      )
  }

  /** Bleep's configured compile order, as zinc's enum.
    *
    * `Mixed` is the only one that lets Java and Scala in one project refer to each other: scalac reads the `.java` sources for their signatures before javac
    * compiles them. The other two require one language to compile against nothing from the other, which is why `java->scala` stays the default — it skips
    * scalac's java parsing and is what nearly every project wants.
    */
  private def zincCompileOrder(order: bleep.model.CompileOrder): CompileOrder =
    order match {
      case bleep.model.CompileOrder.JavaThenScala => CompileOrder.JavaThenScala
      case bleep.model.CompileOrder.ScalaThenJava => CompileOrder.ScalaThenJava
      case bleep.model.CompileOrder.Mixed         => CompileOrder.Mixed
    }

  private def createInputs(
      config: ProjectConfig,
      sources: Array[VirtualFile],
      language: ProjectLanguage.ScalaJava,
      compilers: Compilers,
      previousResult: PreviousResult,
      reporter: Reporter,
      dependencyAnalyses: Map[Path, Path],
      progressListener: ProgressListener,
      cancellationToken: CancellationToken,
      diagnosticListener: DiagnosticListener,
      analyses: AnalysisCache.Ref
  ): Inputs = {
    val outputDir = config.outputDir
    // Include output directory in classpath for incremental Java compilation.
    // When javac recompiles a subset of files, it needs to find already-compiled
    // classes from the same project (e.g., TestProtocol.class when compiling ForkedTestRunner.java)
    val classpathVf = (outputDir +: config.classpath).map(p => PlainVirtualFile(p, config.buildDir): VirtualFile).toArray

    val scalacOptions = language.scalaOptions.toArray
    val javacOptions = language.javaOptions.toArray

    // Load analyses from dependency projects for proper incremental compilation. The cache spares
    // us re-reading the same file when several projects in one build depend on it; a miss just
    // reads from disk, so eviction is never a correctness question.
    val loadedAnalyses: Map[Path, CompileAnalysis] = dependencyAnalyses.flatMap { case (classDir, analysisFile) =>
      if (Files.exists(analysisFile)) {
        val currentMtime = Files.getLastModifiedTime(analysisFile).toMillis
        analyses.get(analysisFile, currentMtime) match {
          case Some(cached) => Some(classDir -> cached)
          case None         =>
            try {
              val store = analysisStore(analysisFile, analysisFile)
              store.get().toScala.map { contents =>
                // The interned instance, not the freshly deserialized one: `put` shares structure
                // with what other workspaces already loaded, and the original becomes garbage here.
                val analysis = analyses.put(analysisFile, currentMtime, contents.getAnalysis)
                classDir -> analysis
              }
            } catch {
              case _: Exception => None
            }
        }
      } else None
    }

    val lookup = new PerClasspathEntryLookup {
      def analysis(classpathEntry: VirtualFile): Optional[CompileAnalysis] = {
        // Match classpath entry to loaded analysis
        val entryPath = classpathEntry match {
          case pvf: PlainVirtualFile => pvf.path
          case other                 => Path.of(other.id())
        }
        loadedAnalyses.get(entryPath).toJava
      }
      def definesClass(classpathEntry: VirtualFile): DefinesClass = {
        // Use analysis to check if class is defined
        val entryPath = classpathEntry match {
          case pvf: PlainVirtualFile => pvf.path
          case other                 => Path.of(other.id())
        }
        loadedAnalyses.get(entryPath) match {
          case Some(analysis) =>
            (className: String) => {
              val relations = analysis.asInstanceOf[sbt.internal.inc.Analysis].relations
              relations.productClassName._2s.contains(className) ||
              relations.libraryClassName._2s.contains(className)
            }
          case None =>
            (_: String) => false
        }
      }
    }

    // Create a temp cache path (Zinc requires non-null)
    val cachePath = config.analysisDir.getOrElse(config.outputDir.resolve(".zinc")).resolve("cache")

    // Create progress callback that wraps our listener
    // Detect the transition from zinc's invalidation analysis to actual compilation
    // via the first advance() callback from the Scala compiler
    val firstAdvance = new java.util.concurrent.atomic.AtomicBoolean(true)
    val progress: CompileProgress = new CompileProgress {
      override def startUnit(phase: String, unitPath: String): Unit =
        debug(s"[ZincBridge] startUnit called: phase=$phase, unitPath=$unitPath")

      override def advance(current: Int, total: Int, prevPhase: String, nextPhase: String): Boolean = {
        if (firstAdvance.compareAndSet(true, false)) {
          diagnosticListener.onCompilePhase(config.name, CompilePhase.Compiling)
        }
        val shouldContinue = progressListener.onProgress(current, total, nextPhase)
        shouldContinue && !cancellationToken.isCancelled
      }
    }

    // Detect Zinc incremental cycle bugs: if Zinc re-invalidates the exact same classes
    // after recompiling them, it will never converge — stop the cycle and warn.
    //
    // Zinc calls shouldDoIncrementalCompilation from two sites with different meanings
    // (zinc 1.12.0), and only the second is a cycle:
    //
    //   1. IncrementalCommon.scala:430, inside detectInitialChanges — exactly once per
    //      compile (Incremental.scala:340), before any compilation, carrying changed
    //      *external* (upstream) class names. Returning false makes zinc replace them
    //      with `new APIChanges(Nil)`, silently discarding every upstream API change.
    //   2. IncrementalCommon.scala:192, inside cycle — once per invalidation cycle,
    //      carrying the *internal* classes zinc wants to recompile next. Guarded upstream
    //      by `nextInvalidations.nonEmpty`, so this set is never empty.
    //
    // The two carry different namespaces, so comparing one against the other is
    // meaningless. Site 1 is always the first call, so discriminate on that and never
    // suppress upstream API changes.
    var seenInitialProbe = false
    var previousInvalidations: Option[Set[String]] = None
    // Extend ExternalLookup directly (not NoopExternalLookup) because NoopExternalLookup
    // narrows lookupAnalyzedClass return type to None.type which we can't widen back.
    val cycleGuard: ExternalLookup = new ExternalLookup {
      // A class a dependency's post-compile transform changed, added or removed is described as the consumer actually sees it — see TransformedClassView.
      // Everything else: Some(emptyAnalyzedClass), so LookupImpl falls through to super.lookupAnalyzedClass (the normal dependency analysis path). Returning
      // None would short-circuit the lookup, making Zinc think ALL external dependencies are missing → massive over-invalidation.
      override def lookupAnalyzedClass(binaryClassName: String, file: Option[VirtualFileRef]): Option[xsbti.api.AnalyzedClass] =
        config.determinants.transformedClasses.get(binaryClassName) match {
          case Some(transformed) => TransformedClassView(transformed, TransformedClassView.compilerView(loadedAnalyses.values, binaryClassName))
          case None              => Some(APIs.emptyAnalyzedClass)
        }

      override def changedSources(previousAnalysis: CompileAnalysis): Option[Changes[VirtualFileRef]] = None
      override def changedBinaries(previousAnalysis: CompileAnalysis): Option[Set[VirtualFileRef]] = None
      override def removedProducts(previousAnalysis: CompileAnalysis): Option[Set[VirtualFileRef]] = None
      override def hashClasspath(classpath: Array[VirtualFile]): Optional[Array[FileHash]] = Optional.empty()

      override def shouldDoIncrementalCompilation(
          changedClasses: Set[String],
          analysis: CompileAnalysis
      ): Boolean =
        if (!seenInitialProbe) {
          // Site 1: the upstream-API gate, not a cycle. Never suppress it — returning
          // false here is how upstream API changes go missing. Deliberately does not
          // record previousInvalidations: external class names are a different namespace
          // from the internal invalidations site 2 compares against.
          seenInitialProbe = true
          true
        } else cycleCheck(changedClasses)

      private def cycleCheck(changedClasses: Set[String]): Boolean = {
        val isBug = previousInvalidations match {
          case Some(prev) if prev == changedClasses => true
          case _                                    => false
        }

        if (isBug) {
          val classes = changedClasses.toList.sorted.take(20).mkString(", ")
          val more = if (changedClasses.size > 20) s" (and ${changedClasses.size - 20} more)" else ""
          val reason = "after recompiling, re-invalidated the exact same class(es)"
          System.err.println(
            s"[ZincBridge] WARNING: Zinc incremental compilation bug in ${config.name}: " +
              s"$reason. ${changedClasses.size} class(es): $classes$more"
          )
          diagnosticListener.onDiagnostic(
            CompilerError(
              path = None,
              line = 0,
              column = 0,
              message = s"Zinc incremental compilation bug in ${config.name}: " +
                s"$reason. ${changedClasses.size} class(es): $classes$more",
              rendered = None,
              severity = CompilerError.Severity.Warning
            )
          )
          false
        } else {
          previousInvalidations = Some(changedClasses)
          true
        }
      }
    }
    val fileConverter = PortableAnalysisMappers.fileConverter(config.buildDir)
    val externalHooks = new DefaultExternalHooks(
      Optional.of[ExternalHooks.Lookup](cycleGuard),
      Optional.of[ClassFileManager](new TastyReaper(fileConverter))
    )
    val incOptions = IncOptions.of().withExternalHooks(externalHooks)

    val setup = Setup.of(
      lookup,
      false, // skip
      cachePath,
      CompilerCache.fresh,
      incOptions,
      reporter,
      Optional.of(progress),
      // What decides the output beyond sources, options and classpath: a difference is a full recompile — see OutputDeterminants
      config.determinants.asZincExtra.map(sbt.util.InterfaceUtil.t2).toArray
    )

    // sourcePositionMapper: identity function
    val sourcePositionMapper: java.util.function.Function[Position, Position] = (p: Position) => p

    val options = CompileOptions.of(
      classpathVf,
      sources,
      outputDir,
      scalacOptions,
      javacOptions,
      100, // maxErrors
      sourcePositionMapper,
      zincCompileOrder(language.compileOrder),
      Optional.empty[Path](), // temporaryClassesDir
      Optional.of[xsbti.FileConverter](fileConverter),
      Optional.empty[xsbti.compile.analysis.ReadStamps](),
      Optional.empty[xsbti.compile.Output]()
    )

    debug(s"[ZincBridge] Current setup: outputDir=$outputDir, order=JavaThenScala")
    debug(s"[ZincBridge] Current scalacOptions: ${scalacOptions.mkString(", ")}")
    debug(s"[ZincBridge] Source count: ${sources.length}, classpath count: ${classpathVf.length}")
    // Log sample source info for debugging
    if (sources.nonEmpty) {
      val firstSrc = sources.head
      debug(s"[ZincBridge] Current source sample: type=${firstSrc.getClass.getName}, id=${firstSrc.id}, hashCode=${firstSrc.hashCode()}")
    }

    // Check previous MiniSetup if available
    if (previousResult.setup().isPresent) {
      val prevSetup = previousResult.setup().get()
      val prevOutput = prevSetup.output.getSingleOutputAsPath.map(_.toString).orElse("unknown")
      val prevOrder = prevSetup.order.toString
      val prevScalacOpts = prevSetup.options.scalacOptions.mkString(", ")

      debug(s"[ZincBridge] COMPARING SETUPS:")
      debug(s"[ZincBridge]   Previous output: $prevOutput, Current output: $outputDir")
      debug(s"[ZincBridge]   Previous order: $prevOrder, Current order: Mixed")
      debug(s"[ZincBridge]   Scalac options match: ${prevScalacOpts == scalacOptions.mkString(", ")}")
      debug(s"[ZincBridge]   Classpath count: prev=${prevSetup.options.classpathHash.length}, curr=${classpathVf.length}")

      // Check if output dirs match
      val outputMatch = prevOutput == outputDir.toString
      debug(s"[ZincBridge]   Output dirs match: $outputMatch")
    }

    Inputs.of(compilers, options, setup, previousResult)
  }

  /** Whether `file` opens as a GZIP stream at all — the header check `java.util.zip.GZIPInputStream`'s constructor itself performs, done through a stream we
    * hold a reference to ourselves so we can always close it.
    *
    * Why this exists: zinc's `ConsistentFileAnalysisStore.unsafeGet()` opens its `FileInputStream` inline — `new GZIPInputStream(new FileInputStream(file))` —
    * so if the GZIP constructor throws (a non-GZIP file: wrong magic bytes, truncated to nothing, or otherwise not even a valid GZIP header), the
    * `FileInputStream` it was given is never closed: nothing in that expression still has a reference to it once the outer constructor fails, so it is left for
    * the GC's finalizer/Cleaner to eventually reclaim, on no guaranteed schedule. On Unix, deleting an open file descriptor is always allowed, so this leak is
    * invisible; on Windows it holds an OS-level lock, so anything touching that same file before the GC gets around to it — `bleep clean`,
    * copy-state/remote-cache overwriting it, or (concretely) this test's own cleanup — fails with "The process cannot access the file because it is being used
    * by another process". A corrupt (non-GZIP-header) `analysis.zip` is exactly the condition [[loadPreviousResult]]'s recovery path exists for, so this check
    * runs first, with a stream *we* opened and can always close, and short-circuits straight to that recovery without ever calling into the leaky path for this
    * specific case. A gzip-header-valid-but-corrupt-payload file (truncated mid-stream, flipped bits past the header) is not covered here — zinc's own
    * `Using.gzipInputStream` already closes correctly once construction succeeds, so that case was never actually leaking.
    */
  private def isReadableGzip(file: Path): Boolean = {
    val raw = new java.io.FileInputStream(file.toFile)
    try {
      val gzip = new java.util.zip.GZIPInputStream(raw)
      gzip.close()
      true
    } catch {
      case _: IOException =>
        raw.close()
        false
    }
  }

  private def loadPreviousResult(analysisFile: Path): PreviousResult = {
    debug(s"[ZincBridge] Looking for analysis at: $analysisFile, exists=${Files.exists(analysisFile)}")
    if (Files.exists(analysisFile) && !isReadableGzip(analysisFile)) {
      debug(s"[ZincBridge] Analysis file is not a readable GZIP stream at all — treating as corrupt without calling into the store")
      PreviousResult.of(Optional.empty(), Optional.empty())
    } else if (Files.exists(analysisFile)) {
      try {
        val store = analysisStore(analysisFile, analysisFile)
        val contents = store.get()
        if (contents.isPresent) {
          val analysis = contents.get().getAnalysis.asInstanceOf[sbt.internal.inc.Analysis]
          val miniSetup = contents.get().getMiniSetup
          debug(s"[ZincBridge] Loaded analysis with ${analysis.apis.internal.size} internal APIs")
          debug(s"[ZincBridge] Previous MiniSetup: output=${miniSetup.output}, order=${miniSetup.order}, storeApis=${miniSetup.storeApis}")
          debug(s"[ZincBridge] Previous scalacOptions: ${miniSetup.options.scalacOptions.mkString(", ")}")
          // Log source stamps to understand invalidation
          val stamps = analysis.stamps
          val sourceStamps = stamps.sources
          debug(s"[ZincBridge] Source stamps count: ${sourceStamps.size}")
          if (sourceStamps.nonEmpty) {
            val firstFew = sourceStamps
              .take(3)
              .map { case (vf, stamp) =>
                s"${vf.id}:$stamp"
              }
              .mkString(", ")
            debug(s"[ZincBridge] Sample source stamps: $firstFew")
            // Log VirtualFileRef types and verify hashCode compatibility
            val firstVf = sourceStamps.head._1
            debug(s"[ZincBridge] Stored VirtualFileRef type: ${firstVf.getClass.getName}, id=${firstVf.id}, hashCode=${firstVf.hashCode()}")
            // Verify that PlainVirtualFile would compute the same hashCode
            val plainVfHashCode = java.util.Objects.hash("xsbti.BasicVirtualFileRef", firstVf.id)
            debug(s"[ZincBridge] PlainVirtualFile hashCode would be: $plainVfHashCode (matches stored: ${plainVfHashCode == firstVf.hashCode()})")
          }
          // Return the analysis directly - PlainVirtualFile.hashCode() now matches BasicVirtualFileRef.hashCode()
          // so HashMap lookups work correctly across the serialization boundary
          PreviousResult.of(
            Optional.of(analysis),
            Optional.of(miniSetup)
          )
        } else {
          debug(s"[ZincBridge] Analysis file exists but store.get() returned empty")
          PreviousResult.of(Optional.empty(), Optional.empty())
        }
      } catch {
        case e: Exception =>
          debug(s"[ZincBridge] Failed to load analysis: ${e.getMessage}")
          PreviousResult.of(Optional.empty(), Optional.empty())
      }
    } else {
      debug(s"[ZincBridge] No analysis file found")
      PreviousResult.of(Optional.empty(), Optional.empty())
    }
  }

  private def saveAnalysis(analysisFile: Path, analysis: CompileAnalysis, setup: MiniSetup, analyses: AnalysisCache.Ref): Unit = {
    // Write to a temp file first, then atomic rename.
    // This prevents corrupted analysis.zip when compilation is cancelled mid-write.
    val tempFile = analysisFile.resolveSibling(analysisFile.getFileName.toString + ".tmp")
    try {
      val cpHashes = setup.options.classpathHash
      if (cpHashes.nonEmpty) {
        val sample = cpHashes.take(3).map(fh => s"${fh.file}:${fh.hash}").mkString(", ")
        debug(s"[ZincBridge] Saving with classpath hashes: $sample")
      }
      val store = analysisStore(tempFile, analysisFile)
      store.set(AnalysisContents.create(analysis, setup))
      Files.move(tempFile, analysisFile, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
      // Update the cache so dependents see the fresh analysis. The interned instance is discarded
      // here — this analysis is already written to disk and the caller holds its own reference; the
      // point is to seed the cache so the next reader shares structure instead of re-deserializing.
      val mtime = Files.getLastModifiedTime(analysisFile).toMillis
      analyses.put(analysisFile, mtime, analysis): Unit
    } catch {
      case e: Exception =>
        try Files.deleteIfExists(tempFile)
        catch { case _: Exception => () }
        throw new IOException(s"Failed to save analysis to $analysisFile: ${e.getMessage}", e)
    }
  }

  private def problemToError(problem: Problem, buildDir: Path): CompilerError = {
    val pos = problem.position()
    val severity = problem.severity() match {
      case xsbti.Severity.Error => CompilerError.Severity.Error
      case xsbti.Severity.Warn  => CompilerError.Severity.Warning
      case xsbti.Severity.Info  => CompilerError.Severity.Info
    }
    CompilerError(
      path = pos.sourcePath().toScala.map { sp =>
        val p = Path.of(sp)
        if (PortableAnalysisMappers.isMarkerPrefixed(sp)) PortableAnalysisMappers.absolutizePath(p, buildDir)
        else p
      },
      line = pos.line().toScala.map(_.intValue).getOrElse(0),
      // xsbti's pointer is 0-based; CompilerError's column is 1-based, with 0 meaning "no position"
      column = pos.pointer().toScala.map(_.intValue + 1).getOrElse(0),
      message = problem.message(),
      rendered = problem.rendered().toScala,
      severity = severity
    )
  }

  /** Logger that forwards to DiagnosticListener */
  private class BleepLogger(listener: DiagnosticListener) extends Logger {
    def debug(msg: java.util.function.Supplier[String]): Unit = ()
    def error(msg: java.util.function.Supplier[String]): Unit =
      listener.onDiagnostic(CompilerError(None, 0, 0, msg.get(), None, CompilerError.Severity.Error))
    def info(msg: java.util.function.Supplier[String]): Unit = ()
    def trace(err: java.util.function.Supplier[Throwable]): Unit = ()
    def warn(msg: java.util.function.Supplier[String]): Unit =
      listener.onDiagnostic(CompilerError(None, 0, 0, msg.get(), None, CompilerError.Severity.Warning))
  }

  /** Reporter that forwards problems to DiagnosticListener.
    *
    * Problems are kept in a buffer, not appended to a `List`: a generated project can report tens of thousands of warnings, and `List :+` copies the whole list
    * for each one. On one such project (~18k warnings) that was ~4 GB of allocation per compile, more than any part of zinc's own analysis.
    */
  private[analysis] class BleepReporter(listener: DiagnosticListener, buildDir: Path) extends Reporter {
    private val problemList = scala.collection.mutable.ArrayBuffer.empty[Problem]
    private var errors = 0
    private var warnings = 0

    def reset(): Unit = {
      problemList.clear()
      errors = 0
      warnings = 0
    }
    def hasErrors: Boolean = errors > 0
    def hasWarnings: Boolean = warnings > 0
    def printSummary(): Unit = ()
    def problems(): Array[Problem] = problemList.toArray

    def log(problem: Problem): Unit = {
      problemList += problem
      problem.severity match {
        case xsbti.Severity.Error => errors += 1
        case xsbti.Severity.Warn  => warnings += 1
        case xsbti.Severity.Info  => ()
      }
      val error = problemToError(problem, buildDir)
      listener.onDiagnostic(error)
    }

    def comment(pos: Position, msg: String): Unit = ()
  }
}

/** ECJ (Eclipse Compiler for Java) wrapper for Zinc.
  *
  * Uses ECJ's batch Main with a CompilationProgress bridge (generated via ASM at runtime) to get per-file progress and native cancellation support.
  */
/** Deletes the `.tasty` that Scala 3 emits beside a `.class`, whenever Zinc deletes that `.class`.
  *
  * Zinc tracks `.class` files as the products of a source and deletes them when the source is removed or invalidated, but it does not track the sibling
  * `.tasty`. For Scala 2 that was harmless. For Scala 3 it is not: `.tasty` is what the compiler reads off the classpath to recover symbol definitions, so an
  * orphaned one keeps answering for a class whose source is gone.
  *
  * The damage shows up when a source moves between projects — a routine refactor, and exactly what a `git checkout` across such a commit does to a warm build.
  * The old project keeps serving the old API from its orphaned `.tasty` while the new project compiles the real one, and since the owning project's own output
  * comes first on its classpath, dependents compile against the stale definition. The error names members that "do not exist" on a class you are looking at,
  * which sends you hunting through your own diff. Nothing but `bleep clean` clears it, and nothing warns you.
  *
  * Registered as the supplementary `ClassFileManager` in `DefaultExternalHooks`, so it sees the same deletions Zinc performs without replacing Zinc's own
  * bookkeeping.
  */
private class TastyReaper(converter: xsbti.FileConverter) extends ClassFileManager {

  override def delete(classes: Array[VirtualFile]): Unit =
    classes.foreach { vf =>
      // Products carry marker-prefixed ids (`${BASE}/...`) so analysis stays portable for the
      // remote cache, so ask the converter rather than reading `id()` as a path.
      val classFile = converter.toPath(vf)
      val name = classFile.getFileName.toString
      if (name.endsWith(".class")) {
        // Nested and synthetic classes (`Foo$Bar.class`, `Foo$.class`) have no `.tasty` of their
        // own — only the top-level `Foo.class` does — so most of these resolve to a file that
        // isn't there. deleteIfExists makes that a no-op rather than a special case.
        val tasty = classFile.resolveSibling(name.stripSuffix(".class") + ".tasty")
        try Files.deleteIfExists(tasty): Unit
        catch {
          case e: java.io.IOException =>
            // Leaving a stale .tasty is the bug this class exists to prevent, so say so rather
            // than swallowing it. Not fatal: the compile itself is still valid.
            System.err.println(s"[ZincBridge] WARNING: could not delete orphaned $tasty: ${e.getMessage}")
        }
      }
    }

  override def generated(classes: Array[VirtualFile]): Unit = ()
  override def complete(success: Boolean): Unit = ()

  // Deprecated java.io.File overloads, still abstract on the interface. Zinc calls the VirtualFile
  // ones; these exist only to satisfy the interface.
  @deprecated("Use the VirtualFile overload", "")
  override def delete(classes: Array[java.io.File]): Unit =
    classes.foreach { f =>
      val name = f.getName
      if (name.endsWith(".class")) {
        try Files.deleteIfExists(f.toPath.resolveSibling(name.stripSuffix(".class") + ".tasty")): Unit
        catch { case e: java.io.IOException => System.err.println(s"[ZincBridge] WARNING: could not delete orphaned .tasty for $f: ${e.getMessage}") }
      }
    }

  @deprecated("Use the VirtualFile overload", "")
  override def generated(classes: Array[java.io.File]): Unit = ()
}

private class EcjCompiler(
    ecjClassLoader: ClassLoader,
    cancellationToken: CancellationToken,
    progressListener: ProgressListener
) extends xsbti.compile.JavaCompiler {
  import scala.jdk.OptionConverters.*
  import scala.collection.mutable

  def run(
      sources: Array[VirtualFile],
      options: Array[String],
      output: xsbti.compile.Output,
      incToolOptions: xsbti.compile.IncToolOptions,
      reporter: Reporter,
      log: Logger
  ): Boolean = {
    if (sources.isEmpty) return true

    val outputDir = output.getSingleOutputAsPath.toScala.getOrElse(
      throw new RuntimeException("ECJ requires a single output directory")
    )
    Files.createDirectories(outputDir)

    // Build arguments for ECJ batch compiler
    val args = mutable.ArrayBuffer[String]()
    args += "-d"
    args += outputDir.toString

    // Filter and add options (skip -J flags which are for JVM)
    options.foreach { opt =>
      if (!opt.startsWith("-J")) {
        args += opt
      }
    }

    // Add source files
    sources.foreach { vf =>
      val path = vf match {
        case pvf: PlainVirtualFile => pvf.path.toString
        case other                 => other.id()
      }
      args += path
    }

    ZincBridge.debug(s"[ECJ] Compiling ${sources.length} sources with args: ${args.mkString(" ")}")

    // Use ECJ's batch Main class with custom streams to capture output
    val mainClass = ecjClassLoader.loadClass("org.eclipse.jdt.internal.compiler.batch.Main")

    val errStream = new java.io.ByteArrayOutputStream()
    val outStream = new java.io.ByteArrayOutputStream()
    val errPrint = new java.io.PrintWriter(errStream, true)
    val outPrint = new java.io.PrintWriter(outStream, true)

    val compileMethod = mainClass.getMethod("compile", classOf[Array[String]])

    // Create CompilationProgress bridge via ASM for per-file progress and native cancellation.
    // The bridge class is generated in ECJ's classloader and communicates back via AtomicInteger/AtomicBoolean.
    val workedSoFar = new java.util.concurrent.atomic.AtomicInteger(0)
    val totalWorkUnits = new java.util.concurrent.atomic.AtomicInteger(0)
    val cancelFlag = new java.util.concurrent.atomic.AtomicBoolean(false)
    cancellationToken.onCancel(() => cancelFlag.set(true))

    def runEcj(ecjMain: AnyRef, hasProgress: Boolean): java.lang.Boolean = {
      // AtomicReference for the cross-thread handoff from the compile thread to the polling thread. Was @volatile var; AtomicReference makes the intent (one
      // writer, one reader, no other field-level fence interleaving) explicit.
      val successRef = new java.util.concurrent.atomic.AtomicReference[java.lang.Boolean](java.lang.Boolean.FALSE)
      val exceptionRef = new java.util.concurrent.atomic.AtomicReference[Throwable](null)

      val threadName = s"ecj-compiler-${ZincBridge.ecjThreadCounter.incrementAndGet()}"
      val compileThread = new Thread(threadName) {
        // Daemon so the JVM can exit even if we end up abandoning this thread on a cancel-and-
        // ECJ-won't-stop scenario (see comments below). Note: ECJ shouldn't normally leak a
        // thread; this only kicks in when the CompilationProgress bridge is unavailable AND the
        // user cancelled mid-compile.
        setDaemon(true)
        override def run(): Unit =
          try successRef.set(compileMethod.invoke(ecjMain, args.toArray).asInstanceOf[java.lang.Boolean])
          catch {
            case _: InterruptedException                                                                         => ()
            case e: java.lang.reflect.InvocationTargetException if e.getCause.isInstanceOf[InterruptedException] => ()
            case e: Throwable                                                                                    => exceptionRef.set(e)
          } finally {
            // Always deregister, whether the thread completed normally or was abandoned and
            // later self-terminated. ProjectLock.deregisterAbandonedWriter is a no-op for the (overwhelmingly common) case this thread was never
            // registered there at all — see that method's own doc comment on why it's unconditional here rather than gated on "was this abandoned".
            ZincBridge.abandonedEcjThreads.remove(this): Unit
            ProjectLock.deregisterAbandonedWriter(outputDir, this)
          }
      }

      // IMPORTANT: Do NOT call compileThread.interrupt(). Java NIO spec says
      // interrupting a thread blocked on a channel closes that channel. ECJ reads
      // jrt-fs.jar via ZipFileSystem which the JDK caches globally. Interrupting
      // closes the channel and poisons the cache for all subsequent ECJ compiles.
      // Instead, rely on CompilationProgress.isCancelled() via the cancelFlag.
      compileThread.start()

      // Poll with timeout so we can report progress and detect cancellation.
      while (compileThread.isAlive && !cancellationToken.isCancelled) {
        compileThread.join(500)
        if (hasProgress && !cancellationToken.isCancelled) {
          val worked = workedSoFar.get()
          val total = totalWorkUnits.get()
          if (total > 0) {
            progressListener.onProgress(worked, total, "ecj"): Unit
          }
        }
      }

      // Wait for ECJ to notice cancellation via CompilationProgress.isCancelled().
      // If the bridge failed (hasProgress=false), ECJ won't check cancellation
      // and we have to wait for it to finish naturally — but with a timeout to
      // prevent hanging the BSP server if ECJ is stuck (e.g., deadlocked or
      // blocked on I/O from a network-mounted JAR).
      if (cancellationToken.isCancelled && compileThread.isAlive) {
        compileThread.join(30000) // 30 second timeout
        if (compileThread.isAlive) {
          // Thread is being abandoned: register it so we have visibility (jstack name shows
          // the counter; the registry lets ChildProcessDiagnostics surface a count). The
          // thread itself stays alive — ECJ will continue writing class files to disk and
          // pinning its in-memory symbol tables until it self-completes. That memory is
          // reclaimable once it does: the ECJ classloader is built per compile (see
          // createEcjTools, called from createCompilers per compileOnce) and is reachable only
          // from this thread's stack, so nothing outlives the thread. What we cannot do is
          // hurry it along — see the no-interrupt rule above.
          ZincBridge.abandonedEcjThreads.add(compileThread): Unit
          // This cancelled request's own ProjectLock releases as soon as this call unwinds (see below), but compileThread keeps writing into outputDir
          // on its own. Registering it here makes the NEXT acquirer of this project's lock wait for it instead of racing it — see
          // ProjectLock.registerAbandonedWriter's doc comment.
          ProjectLock.registerAbandonedWriter(outputDir, compileThread)
          System.err.println(
            s"[ZincBridge] WARNING: ECJ thread '$threadName' did not exit within 30s after cancellation (now ${ZincBridge.abandonedEcjThreads.size} abandoned threads)"
          )
        }
      }

      if (cancellationToken.isCancelled) {
        throw new RuntimeException("ECJ compilation cancelled")
      }

      val compileException = exceptionRef.get()
      if (compileException != null) {
        throw compileException
      }

      successRef.get()
    }

    val problems = new EcjProblemReporter(ecjClassLoader, reporter)
    val (ecjMain, hasProgress) = EcjCompiler.createMainWithProgress(
      ecjClassLoader,
      outPrint,
      errPrint,
      workedSoFar,
      totalWorkUnits,
      cancelFlag,
      problems
    )

    /** Check if an exception is caused by the ASM-generated bridge class */
    def isBridgeError(e: Throwable): Boolean = {
      val msg = Option(e.getMessage).getOrElse("") + Option(e.getCause).flatMap(c => Option(c.getMessage)).getOrElse("")
      msg.contains("EcjCompilationProgressBridge") || msg.contains("CompilationProgress")
    }

    val success: java.lang.Boolean =
      if (!hasProgress) runEcj(ecjMain, false)
      else {
        try runEcj(ecjMain, true)
        catch {
          case e: Throwable if !cancellationToken.isCancelled && isBridgeError(e) =>
            // CompilationProgress bridge failed at runtime — retry without it
            ZincBridge.debug(s"[ECJ] CompilationProgress bridge failed (${e.getClass.getSimpleName}), retrying without progress")
            // Reset output streams and problems for retry
            errStream.reset()
            outStream.reset()
            reporter.reset()
            runEcj(EcjCompiler.createMainWithoutProgress(ecjClassLoader, outPrint, errPrint, problems), false)
        }
      }

    errPrint.flush()
    outPrint.flush()

    // ECJ also prints its problems, but they reached the reporter as objects (see EcjProblemReporter). The text is only read when debugging, or when ECJ
    // failed without reporting an error: then it holds the reason, such as an invalid option.
    lazy val allOutput = outStream.toString + "\n" + errStream.toString

    ZincBridge.debug(s"[ECJ] Compile finished: success=$success")
    ZincBridge.debug(s"[ECJ] output:\n$allOutput")

    if (!success && !reporter.hasErrors) {
      val msg = if (allOutput.trim.nonEmpty) allOutput.trim else "ECJ compilation failed with no error message"
      reporter.log(EcjCompiler.problem(None, None, None, None, None, msg, xsbti.Severity.Error))
    }

    success.booleanValue()
  }
}

/** Reports ECJ's problems to zinc as ECJ hands them over, as objects, so that nothing parses ECJ's text output.
  *
  * Parsing the text lost what ECJ knows: a problem's column and offsets, and every problem whose block did not match the parser (infos, problems that belong to
  * no source). ECJ lives in its own classloader, so its types are reached through reflection, looked up once per compile.
  *
  * The two functions are what [[EcjCompiler.generateReportingMainClass]] calls from inside ECJ's `Main`.
  */
private[analysis] final class EcjProblemReporter(ecjClassLoader: ClassLoader, reporter: Reporter) {
  private val problemClass = ecjClassLoader.loadClass("org.eclipse.jdt.core.compiler.IProblem")
  private val defaultProblemClass = ecjClassLoader.loadClass("org.eclipse.jdt.internal.compiler.problem.DefaultProblem")
  private val requestorClass = ecjClassLoader.loadClass("org.eclipse.jdt.internal.compiler.ICompilerRequestor")
  private val mainClass = ecjClassLoader.loadClass("org.eclipse.jdt.internal.compiler.batch.Main")

  private val getProblems = ecjClassLoader.loadClass("org.eclipse.jdt.internal.compiler.CompilationResult").getMethod("getProblems")
  private val isError = problemClass.getMethod("isError")
  private val isInfo = problemClass.getMethod("isInfo")
  private val getMessage = problemClass.getMethod("getMessage")
  private val getOriginatingFileName = problemClass.getMethod("getOriginatingFileName")
  private val getSourceLineNumber = problemClass.getMethod("getSourceLineNumber")
  private val getSourceStart = problemClass.getMethod("getSourceStart")
  private val getSourceEnd = problemClass.getMethod("getSourceEnd")
  private val getSourceColumnNumber = defaultProblemClass.getMethod("getSourceColumnNumber")

  /** Whether ECJ's options silence an extra problem. ECJ before 3.37 has no such method, and prints every extra problem, so then all are reported. */
  private val isIgnored: Option[java.lang.reflect.Method] =
    mainClass.getDeclaredMethods.find(m => m.getName == "isIgnored" && m.getParameterTypes.sameElements(Array(problemClass))).map { m =>
      m.setAccessible(true)
      m
    }

  /** Wraps ECJ's requestor, which prints each source's problems and writes its class files, so that the problems also reach the reporter. */
  val wrapRequestor: java.util.function.Function[AnyRef, AnyRef] = requestor =>
    java.lang.reflect.Proxy.newProxyInstance(
      ecjClassLoader,
      Array(requestorClass),
      (_, method, args) => {
        val result =
          try method.invoke(requestor, (if (args == null) Array.empty[AnyRef] else args)*)
          catch { case e: java.lang.reflect.InvocationTargetException => throw e.getCause }
        if (method.getName == "acceptResult") {
          // `getProblems` leaves out tasks (TODO comments), which ECJ does not count as problems either
          val problems = getProblems.invoke(args(0)).asInstanceOf[Array[AnyRef]]
          if (problems != null) problems.foreach(p => if (p != null) report(p))
        }
        result
      }
    )

  /** Reports the problems that belong to no source, unless ECJ's options silence them. */
  val onExtraProblems: java.util.function.BiConsumer[AnyRef, AnyRef] = (main, problems) =>
    problems
      .asInstanceOf[java.util.List[AnyRef]]
      .forEach(p => if (!isIgnored.exists(_.invoke(main, p).asInstanceOf[Boolean])) report(p))

  private def report(problem: AnyRef): Unit = {
    val severity =
      if (isError.invoke(problem).asInstanceOf[Boolean]) xsbti.Severity.Error
      else if (isInfo.invoke(problem).asInstanceOf[Boolean]) xsbti.Severity.Info
      else xsbti.Severity.Warn
    val line = getSourceLineNumber.invoke(problem).asInstanceOf[Int]
    // ECJ's offsets are -1 when unknown, and its end is inclusive; its column is 1-based, a pointer 0-based
    val start = getSourceStart.invoke(problem).asInstanceOf[Int]
    val end = getSourceEnd.invoke(problem).asInstanceOf[Int]
    val column = if (defaultProblemClass.isInstance(problem)) getSourceColumnNumber.invoke(problem).asInstanceOf[Int] else 0
    reporter.log(
      EcjCompiler.problem(
        filePath = Option(getOriginatingFileName.invoke(problem).asInstanceOf[Array[Char]]).map(new String(_)),
        line = Some(line).filter(_ > 0),
        pointer = Some(column - 1).filter(_ >= 0),
        startOffset = Some(start).filter(_ >= 0),
        endOffset = Some(end + 1).filter(_ => start >= 0 && end >= start),
        msg = getMessage.invoke(problem).asInstanceOf[String],
        severity = severity
      )
    )
  }
}

private[analysis] object EcjCompiler {
  private val BridgeClassName = "bleep/analysis/EcjCompilationProgressBridge"
  private val ReportingMainClassName = "bleep/analysis/EcjReportingMain"
  private val EcjMainClassName = "org/eclipse/jdt/internal/compiler/batch/Main"

  private[analysis] def problem(
      filePath: Option[String],
      line: Option[Int],
      pointer: Option[Int],
      startOffset: Option[Int],
      endOffset: Option[Int],
      msg: String,
      severity: xsbti.Severity
  ): xsbti.Problem = {
    // The Problem and Position methods share these parameters' names, so they read them through other names
    def boxed(i: Option[Int]): Optional[Integer] = i.map(Integer.valueOf).toJava
    val sev = severity
    val lineNumber = boxed(line)
    val pointerAt = boxed(pointer)
    val start = boxed(startOffset)
    val end = boxed(endOffset)
    new xsbti.Problem {
      def category(): String = "ECJ"
      def severity(): xsbti.Severity = sev
      def message(): String = msg
      def position(): xsbti.Position = new xsbti.Position {
        def line(): Optional[Integer] = lineNumber
        def lineContent(): String = ""
        def offset(): Optional[Integer] = start
        def pointer(): Optional[Integer] = pointerAt
        def pointerSpace(): Optional[String] = Optional.empty()
        def sourcePath(): Optional[String] = filePath.toJava
        def sourceFile(): Optional[java.io.File] = filePath.map(new java.io.File(_)).toJava
        override def startOffset(): Optional[Integer] = start
        override def endOffset(): Optional[Integer] = end
        override def startLine(): Optional[Integer] = lineNumber
        override def startColumn(): Optional[Integer] = pointerAt
        override def endLine(): Optional[Integer] = Optional.empty()
        override def endColumn(): Optional[Integer] = Optional.empty()
      }
      override def rendered(): Optional[String] = {
        val loc = filePath.map(f => s"$f:${line.getOrElse(0)}: ").getOrElse("")
        Optional.of(s"$loc$msg")
      }
      override def diagnosticCode(): Optional[xsbti.DiagnosticCode] = Optional.empty()
      override def diagnosticRelatedInformation(): java.util.List[xsbti.DiagnosticRelatedInformation] =
        java.util.Collections.emptyList()
      override def actions(): java.util.List[xsbti.Action] = java.util.Collections.emptyList()
    }
  }
  private val ProgressSuperClass = "org/eclipse/jdt/core/compiler/CompilationProgress"
  private val AtomicIntDesc = "Ljava/util/concurrent/atomic/AtomicInteger;"
  private val AtomicBoolDesc = "Ljava/util/concurrent/atomic/AtomicBoolean;"

  /** Try to create a Main with CompilationProgress for per-file progress. Falls back to a Main without progress if CompilationProgress is not available. Either
    * way the Main reports its problems to `problems`. Returns (mainInstance, hasProgress).
    */
  def createMainWithProgress(
      ecjClassLoader: ClassLoader,
      outPrint: java.io.PrintWriter,
      errPrint: java.io.PrintWriter,
      workedSoFar: java.util.concurrent.atomic.AtomicInteger,
      totalWorkUnits: java.util.concurrent.atomic.AtomicInteger,
      cancelFlag: java.util.concurrent.atomic.AtomicBoolean,
      problems: EcjProblemReporter
  ): (AnyRef, Boolean) =
    try {
      val progressClass = ecjClassLoader.loadClass("org.eclipse.jdt.core.compiler.CompilationProgress")

      // Generate bridge class via ASM in a child classloader of ECJ's classloader
      val bridgeClass = defineInChildOf(ecjClassLoader, BridgeClassName, generateBridgeClass())

      val bridgeInstance = bridgeClass
        .getConstructor(
          classOf[java.util.concurrent.atomic.AtomicInteger],
          classOf[java.util.concurrent.atomic.AtomicInteger],
          classOf[java.util.concurrent.atomic.AtomicBoolean]
        )
        .newInstance(workedSoFar, totalWorkUnits, cancelFlag)

      val reportingMain = defineInChildOf(ecjClassLoader, ReportingMainClassName, generateReportingMainClass(withProgress = true))
      val ecjMain = reportingMain
        .getConstructor(
          classOf[java.io.PrintWriter],
          classOf[java.io.PrintWriter],
          classOf[Boolean],
          classOf[java.util.Map[?, ?]],
          progressClass,
          classOf[java.util.function.Function[?, ?]],
          classOf[java.util.function.BiConsumer[?, ?]]
        )
        .newInstance(
          outPrint,
          errPrint,
          java.lang.Boolean.FALSE,
          null, // customDefaultOptions — null uses defaults
          bridgeInstance,
          problems.wrapRequestor,
          problems.onExtraProblems
        )
      ZincBridge.debug("[ECJ] Using CompilationProgress for per-file progress")
      (ecjMain.asInstanceOf[AnyRef], true)
    } catch {
      case e: Exception =>
        ZincBridge.debug(s"[ECJ] CompilationProgress not available (${e.getClass.getSimpleName}: ${e.getMessage}), using basic Main constructor")
        (createMainWithoutProgress(ecjClassLoader, outPrint, errPrint, problems), false)
    }

  /** A Main without per-file progress, reporting its problems to `problems`. */
  def createMainWithoutProgress(
      ecjClassLoader: ClassLoader,
      outPrint: java.io.PrintWriter,
      errPrint: java.io.PrintWriter,
      problems: EcjProblemReporter
  ): AnyRef =
    defineInChildOf(ecjClassLoader, ReportingMainClassName, generateReportingMainClass(withProgress = false))
      .getConstructor(
        classOf[java.io.PrintWriter],
        classOf[java.io.PrintWriter],
        classOf[Boolean],
        classOf[java.util.function.Function[?, ?]],
        classOf[java.util.function.BiConsumer[?, ?]]
      )
      .newInstance(outPrint, errPrint, java.lang.Boolean.FALSE, problems.wrapRequestor, problems.onExtraProblems)
      .asInstanceOf[AnyRef]

  /** Defines one generated class in its own child of ECJ's classloader, so that it links against ECJ's types. */
  private def defineInChildOf(ecjClassLoader: ClassLoader, internalName: String, bytes: Array[Byte]): Class[?] = {
    val binaryName = internalName.replace('/', '.')
    val loader = new ClassLoader(ecjClassLoader) {
      override def findClass(name: String): Class[?] =
        if (name == binaryName) defineClass(name, bytes, 0, bytes.length)
        else throw new ClassNotFoundException(name)
    }
    loader.loadClass(binaryName)
  }

  /** Generate bytecode for a subclass of ECJ's batch `Main` that hands its problems to bleep as objects.
    *
    * ECJ's batch compiler only prints its problems, as text meant for a terminal. Its javax.tools front end (`EclipseCompilerImpl`) gets them as objects by
    * overriding the same two methods this class does:
    *   - `getBatchRequestor()` — returns `wrapRequestor.apply(super.getBatchRequestor())`. The requestor receives each source's `CompilationResult`, which
    *     holds that source's problems.
    *   - `loggingExtraProblems()` — calls `onExtraProblems.accept(this, this.extraProblems)`, then super. Extra problems belong to no source (an unknown
    *     option, an annotation processor's message).
    *
    * Both functions are bleep's, from [[EcjProblemReporter]]. With `withProgress` the constructor takes a `CompilationProgress` and calls Main's 5-parameter
    * constructor; without, it calls the 3-parameter one, so the class never names `CompilationProgress`.
    */
  private[analysis] def generateReportingMainClass(withProgress: Boolean): Array[Byte] = {
    import org.objectweb.asm.{ClassWriter, Opcodes}

    val FunctionDesc = "Ljava/util/function/Function;"
    val BiConsumerDesc = "Ljava/util/function/BiConsumer;"
    val PrintWriterDesc = "Ljava/io/PrintWriter;"
    val RequestorType = "org/eclipse/jdt/internal/compiler/ICompilerRequestor"

    val cw = new ClassWriter(ClassWriter.COMPUTE_FRAMES | ClassWriter.COMPUTE_MAXS)
    cw.visit(Opcodes.V17, Opcodes.ACC_PUBLIC, ReportingMainClassName, null, EcjMainClassName, null)
    cw.visitField(Opcodes.ACC_PRIVATE | Opcodes.ACC_FINAL, "wrapRequestor", FunctionDesc, null, null).visitEnd()
    cw.visitField(Opcodes.ACC_PRIVATE | Opcodes.ACC_FINAL, "onExtraProblems", BiConsumerDesc, null, null).visitEnd()

    locally {
      val (ctorDesc, superDesc, functionSlot) =
        if (withProgress)
          (
            s"(${PrintWriterDesc}${PrintWriterDesc}ZLjava/util/Map;L$ProgressSuperClass;$FunctionDesc$BiConsumerDesc)V",
            s"(${PrintWriterDesc}${PrintWriterDesc}ZLjava/util/Map;L$ProgressSuperClass;)V",
            6
          )
        else
          (s"(${PrintWriterDesc}${PrintWriterDesc}Z$FunctionDesc$BiConsumerDesc)V", s"(${PrintWriterDesc}${PrintWriterDesc}Z)V", 4)
      val mv = cw.visitMethod(Opcodes.ACC_PUBLIC, "<init>", ctorDesc, null, null)
      mv.visitCode()
      mv.visitVarInsn(Opcodes.ALOAD, 0)
      mv.visitVarInsn(Opcodes.ALOAD, 1)
      mv.visitVarInsn(Opcodes.ALOAD, 2)
      mv.visitVarInsn(Opcodes.ILOAD, 3)
      if (withProgress) {
        mv.visitVarInsn(Opcodes.ALOAD, 4)
        mv.visitVarInsn(Opcodes.ALOAD, 5)
      }
      mv.visitMethodInsn(Opcodes.INVOKESPECIAL, EcjMainClassName, "<init>", superDesc, false)
      mv.visitVarInsn(Opcodes.ALOAD, 0)
      mv.visitVarInsn(Opcodes.ALOAD, functionSlot)
      mv.visitFieldInsn(Opcodes.PUTFIELD, ReportingMainClassName, "wrapRequestor", FunctionDesc)
      mv.visitVarInsn(Opcodes.ALOAD, 0)
      mv.visitVarInsn(Opcodes.ALOAD, functionSlot + 1)
      mv.visitFieldInsn(Opcodes.PUTFIELD, ReportingMainClassName, "onExtraProblems", BiConsumerDesc)
      mv.visitInsn(Opcodes.RETURN)
      mv.visitMaxs(0, 0)
      mv.visitEnd()
    }

    // public ICompilerRequestor getBatchRequestor() { return (ICompilerRequestor) wrapRequestor.apply(super.getBatchRequestor()); }
    locally {
      val desc = s"()L$RequestorType;"
      val mv = cw.visitMethod(Opcodes.ACC_PUBLIC, "getBatchRequestor", desc, null, null)
      mv.visitCode()
      mv.visitVarInsn(Opcodes.ALOAD, 0)
      mv.visitFieldInsn(Opcodes.GETFIELD, ReportingMainClassName, "wrapRequestor", FunctionDesc)
      mv.visitVarInsn(Opcodes.ALOAD, 0)
      mv.visitMethodInsn(Opcodes.INVOKESPECIAL, EcjMainClassName, "getBatchRequestor", desc, false)
      mv.visitMethodInsn(Opcodes.INVOKEINTERFACE, "java/util/function/Function", "apply", "(Ljava/lang/Object;)Ljava/lang/Object;", true)
      mv.visitTypeInsn(Opcodes.CHECKCAST, RequestorType)
      mv.visitInsn(Opcodes.ARETURN)
      mv.visitMaxs(0, 0)
      mv.visitEnd()
    }

    // protected void loggingExtraProblems() { onExtraProblems.accept(this, this.extraProblems); super.loggingExtraProblems(); }
    locally {
      val mv = cw.visitMethod(Opcodes.ACC_PROTECTED, "loggingExtraProblems", "()V", null, null)
      mv.visitCode()
      mv.visitVarInsn(Opcodes.ALOAD, 0)
      mv.visitFieldInsn(Opcodes.GETFIELD, ReportingMainClassName, "onExtraProblems", BiConsumerDesc)
      mv.visitVarInsn(Opcodes.ALOAD, 0)
      mv.visitVarInsn(Opcodes.ALOAD, 0)
      mv.visitFieldInsn(Opcodes.GETFIELD, EcjMainClassName, "extraProblems", "Ljava/util/ArrayList;")
      mv.visitMethodInsn(Opcodes.INVOKEINTERFACE, "java/util/function/BiConsumer", "accept", "(Ljava/lang/Object;Ljava/lang/Object;)V", true)
      mv.visitVarInsn(Opcodes.ALOAD, 0)
      mv.visitMethodInsn(Opcodes.INVOKESPECIAL, EcjMainClassName, "loggingExtraProblems", "()V", false)
      mv.visitInsn(Opcodes.RETURN)
      mv.visitMaxs(0, 0)
      mv.visitEnd()
    }

    cw.visitEnd()
    cw.toByteArray
  }

  /** Generate bytecode for a CompilationProgress subclass that bridges to AtomicInteger/AtomicBoolean.
    *
    * The generated class has three fields (workedSoFar, totalWork, cancelFlag) passed via constructor, and implements the five abstract methods of
    * CompilationProgress:
    *   - begin(int) — sets totalWork
    *   - done() — no-op
    *   - isCancelled() — reads cancelFlag
    *   - setTaskName(String) — no-op
    *   - worked(int, int) — updates workedSoFar and totalWork
    */
  private[analysis] def generateBridgeClass(): Array[Byte] = {
    import org.objectweb.asm.{ClassWriter, Opcodes}

    val cw = new ClassWriter(ClassWriter.COMPUTE_FRAMES | ClassWriter.COMPUTE_MAXS)
    cw.visit(Opcodes.V17, Opcodes.ACC_PUBLIC, BridgeClassName, null, ProgressSuperClass, null)

    // Fields
    cw.visitField(Opcodes.ACC_PRIVATE | Opcodes.ACC_FINAL, "workedSoFar", AtomicIntDesc, null, null).visitEnd()
    cw.visitField(Opcodes.ACC_PRIVATE | Opcodes.ACC_FINAL, "totalWork", AtomicIntDesc, null, null).visitEnd()
    cw.visitField(Opcodes.ACC_PRIVATE | Opcodes.ACC_FINAL, "cancelFlag", AtomicBoolDesc, null, null).visitEnd()

    // Constructor(AtomicInteger, AtomicInteger, AtomicBoolean)
    locally {
      val ctorDesc = s"($AtomicIntDesc$AtomicIntDesc$AtomicBoolDesc)V"
      val mv = cw.visitMethod(Opcodes.ACC_PUBLIC, "<init>", ctorDesc, null, null)
      mv.visitCode()
      mv.visitVarInsn(Opcodes.ALOAD, 0)
      mv.visitMethodInsn(Opcodes.INVOKESPECIAL, ProgressSuperClass, "<init>", "()V", false)
      putField(mv, "workedSoFar", AtomicIntDesc, 1)
      putField(mv, "totalWork", AtomicIntDesc, 2)
      putField(mv, "cancelFlag", AtomicBoolDesc, 3)
      mv.visitInsn(Opcodes.RETURN)
      mv.visitMaxs(0, 0)
      mv.visitEnd()
    }

    // begin(int remainingWork) — totalWork.set(remainingWork)
    locally {
      val mv = cw.visitMethod(Opcodes.ACC_PUBLIC, "begin", "(I)V", null, null)
      mv.visitCode()
      getField(mv, "totalWork", AtomicIntDesc)
      mv.visitVarInsn(Opcodes.ILOAD, 1)
      mv.visitMethodInsn(Opcodes.INVOKEVIRTUAL, "java/util/concurrent/atomic/AtomicInteger", "set", "(I)V", false)
      mv.visitInsn(Opcodes.RETURN)
      mv.visitMaxs(0, 0)
      mv.visitEnd()
    }

    // done() — no-op
    locally {
      val mv = cw.visitMethod(Opcodes.ACC_PUBLIC, "done", "()V", null, null)
      mv.visitCode()
      mv.visitInsn(Opcodes.RETURN)
      mv.visitMaxs(0, 0)
      mv.visitEnd()
    }

    // isCancelled() — return cancelFlag.get()
    locally {
      val mv = cw.visitMethod(Opcodes.ACC_PUBLIC, "isCancelled", "()Z", null, null)
      mv.visitCode()
      getField(mv, "cancelFlag", AtomicBoolDesc)
      mv.visitMethodInsn(Opcodes.INVOKEVIRTUAL, "java/util/concurrent/atomic/AtomicBoolean", "get", "()Z", false)
      mv.visitInsn(Opcodes.IRETURN)
      mv.visitMaxs(0, 0)
      mv.visitEnd()
    }

    // setTaskName(String) — no-op
    locally {
      val mv = cw.visitMethod(Opcodes.ACC_PUBLIC, "setTaskName", "(Ljava/lang/String;)V", null, null)
      mv.visitCode()
      mv.visitInsn(Opcodes.RETURN)
      mv.visitMaxs(0, 0)
      mv.visitEnd()
    }

    // worked(int workIncrement, int remainingWork) — update atomics
    locally {
      val mv = cw.visitMethod(Opcodes.ACC_PUBLIC, "worked", "(II)V", null, null)
      mv.visitCode()
      // workedSoFar.addAndGet(workIncrement)
      getField(mv, "workedSoFar", AtomicIntDesc)
      mv.visitVarInsn(Opcodes.ILOAD, 1)
      mv.visitMethodInsn(Opcodes.INVOKEVIRTUAL, "java/util/concurrent/atomic/AtomicInteger", "addAndGet", "(I)I", false)
      mv.visitInsn(Opcodes.POP)
      // totalWork.set(workedSoFar.get() + remainingWork)
      getField(mv, "totalWork", AtomicIntDesc)
      getField(mv, "workedSoFar", AtomicIntDesc)
      mv.visitMethodInsn(Opcodes.INVOKEVIRTUAL, "java/util/concurrent/atomic/AtomicInteger", "get", "()I", false)
      mv.visitVarInsn(Opcodes.ILOAD, 2)
      mv.visitInsn(Opcodes.IADD)
      mv.visitMethodInsn(Opcodes.INVOKEVIRTUAL, "java/util/concurrent/atomic/AtomicInteger", "set", "(I)V", false)
      mv.visitInsn(Opcodes.RETURN)
      mv.visitMaxs(0, 0)
      mv.visitEnd()
    }

    cw.visitEnd()
    cw.toByteArray
  }

  /** Helper: emit ALOAD 0; GETFIELD */
  private def getField(mv: org.objectweb.asm.MethodVisitor, name: String, desc: String): Unit = {
    mv.visitVarInsn(org.objectweb.asm.Opcodes.ALOAD, 0)
    mv.visitFieldInsn(org.objectweb.asm.Opcodes.GETFIELD, BridgeClassName, name, desc)
  }

  /** Helper: emit ALOAD 0; ALOAD slot; PUTFIELD */
  private def putField(mv: org.objectweb.asm.MethodVisitor, name: String, desc: String, slot: Int): Unit = {
    mv.visitVarInsn(org.objectweb.asm.Opcodes.ALOAD, 0)
    mv.visitVarInsn(org.objectweb.asm.Opcodes.ALOAD, slot)
    mv.visitFieldInsn(org.objectweb.asm.Opcodes.PUTFIELD, BridgeClassName, name, desc)
  }
}

/** Portable zinc analysis for cross-machine cache, following sbt 2's approach.
  *
  * Two mechanisms work together:
  *   1. '''FileConverter''' (`MappedFileConverter`): passed to zinc via `CompileOptions.converter`. Zinc uses it to create ALL VirtualFileRefs (sources,
  *      products, binaries) with marker-prefixed IDs like `${BASE}/src/Foo.scala`. This is the sbt 2 approach.
  *   2. '''ReadWriteMappers''': handle Path-typed fields in analysis (output dir, source dir, classpath entries) which zinc stores as `java.nio.file.Path`, not
  *      `VirtualFileRef`. The mappers relativize on write and rebase on read.
  *
  * Three marker roots:
  *   - `${BASE}` — build directory (sources, output dirs, generated sources)
  *   - `${LIB}` — coursier cache (library JARs, Scala compiler)
  *   - `${JDK}` — JDK home (runtime classes, ct.sym)
  *
  * Backward compatible: old analysis files without markers load fine (absolute paths pass through unchanged).
  */
private[analysis] object PortableAnalysisMappers {
  val BaseMarker = "${BASE}"
  val LibMarker = "${LIB}"
  val JdkMarker = "${JDK}"
  val IvyMarker = "${IVY}"

  lazy val coursierCacheDir: Path =
    coursier.cache.CacheDefaults.location.toPath.toAbsolutePath.normalize()

  lazy val jdkDir: Path =
    Path.of(System.getProperty("java.home")).toAbsolutePath.normalize()

  lazy val ivyLocalDir: Path =
    Path.of(System.getProperty("user.home"), ".ivy2", "local").toAbsolutePath.normalize()

  val allMarkers: List[String] = List(BaseMarker, LibMarker, JdkMarker, IvyMarker)

  def isMarkerPrefixed(id: String): Boolean =
    allMarkers.exists(m => id.startsWith(m))

  /** Create a MappedFileConverter with our root paths. Zinc uses this to create ALL VirtualFileRefs with marker-prefixed IDs. */
  def fileConverter(buildDir: Path): sbt.internal.inc.MappedFileConverter =
    sbt.internal.inc.MappedFileConverter(
      Map(
        "BASE" -> buildDir.toAbsolutePath.normalize(),
        "LIB" -> coursierCacheDir,
        "JDK" -> jdkDir,
        "IVY" -> ivyLocalDir
      ),
      true // allowMachinePath — paths not under any root stay absolute
    )

  /** Relativize an absolute path using marker prefixes. Unknown roots stay absolute. */
  private def relativizePath(p: Path, buildDir: Path): Path = {
    val abs = p.toAbsolutePath.normalize()
    if (abs.startsWith(buildDir)) {
      val rel = buildDir.relativize(abs).toString.replace('\\', '/')
      if (rel.isEmpty) Path.of(BaseMarker) else Path.of(s"$BaseMarker/$rel")
    } else if (abs.startsWith(coursierCacheDir)) {
      val rel = coursierCacheDir.relativize(abs).toString.replace('\\', '/')
      if (rel.isEmpty) Path.of(LibMarker) else Path.of(s"$LibMarker/$rel")
    } else if (abs.startsWith(jdkDir)) {
      val rel = jdkDir.relativize(abs).toString.replace('\\', '/')
      if (rel.isEmpty) Path.of(JdkMarker) else Path.of(s"$JdkMarker/$rel")
    } else if (abs.startsWith(ivyLocalDir)) {
      val rel = ivyLocalDir.relativize(abs).toString.replace('\\', '/')
      if (rel.isEmpty) Path.of(IvyMarker) else Path.of(s"$IvyMarker/$rel")
    } else {
      abs
    }
  }

  /** Absolutize a marker-prefixed path to a local absolute path. Non-marker paths returned as-is. */
  private[analysis] def absolutizePath(p: Path, buildDir: Path): Path = {
    val str = p.toString.replace('\\', '/')
    if (str.startsWith(s"$BaseMarker/")) buildDir.resolve(str.stripPrefix(s"$BaseMarker/"))
    else if (str == BaseMarker) buildDir
    else if (str.startsWith(s"$LibMarker/")) coursierCacheDir.resolve(str.stripPrefix(s"$LibMarker/"))
    else if (str == LibMarker) coursierCacheDir
    else if (str.startsWith(s"$JdkMarker/")) jdkDir.resolve(str.stripPrefix(s"$JdkMarker/"))
    else if (str == JdkMarker) jdkDir
    else if (str.startsWith(s"$IvyMarker/")) ivyLocalDir.resolve(str.stripPrefix(s"$IvyMarker/"))
    else if (str == IvyMarker) ivyLocalDir
    else p // Absolute path from same machine or unknown root — pass through
  }

  /** `-sourceroot <path>` (two array tokens: flag, then its argument) and `-sourceroot:<path>` / `-targetroot:<path>` (one token, colon-joined, the semanticdb
    * plugin's own syntax) both embed an absolute path directly into a scalac/javac option — unlike every path-typed field above, which goes through
    * [[relativizePath]]/[[absolutizePath]], these were passed through as plain strings (`mapScalacOption`/`mapJavacOption` were identity). Zinc's `MiniSetup`
    * equivalence check compares scalac options verbatim, so a workspace-A-baked absolute `-sourceroot` argument never matches workspace B's,
    * `equivCompileSetup` fails, and Zinc discards the *entire* previous analysis for that project — not a targeted invalidation, a wholesale one — forcing a
    * real full recompile regardless of whether anything the project actually depends on changed. This is why a remote-cache pull into a different absolute path
    * than where it was pushed from defeats Zinc's own incremental compiler the moment any upstream project needs a genuine recompile.
    *
    * `mapOptionString`/`unmapOptionString` apply the same marker substitution to the colon-value or the whole token, whichever shape matches; a token that is
    * not an absolute path (almost every other scalac/javac flag) is left untouched, since blindly resolving a non-path string to `cwd`-relative would corrupt
    * it.
    */
  private val colonValueOption = raw"^(-[A-Za-z][\w-]*:)(.+)$$".r

  private def isAbsolutePath(s: String): Boolean =
    try Path.of(s).isAbsolute
    catch { case _: java.nio.file.InvalidPathException => false }

  private def mapOptionString(s: String, buildDir: Path): String =
    s match {
      case colonValueOption(prefix, value) if isAbsolutePath(value) =>
        prefix + relativizePath(Path.of(value), buildDir).toString.replace('\\', '/')
      case _ if isAbsolutePath(s) =>
        relativizePath(Path.of(s), buildDir).toString.replace('\\', '/')
      case _ => s
    }

  private def isMarkerValue(s: String): Boolean =
    allMarkers.exists(m => s == m || s.startsWith(m + "/"))

  private def unmapOptionString(s: String, buildDir: Path): String =
    s match {
      case colonValueOption(prefix, value) if isMarkerValue(value) =>
        prefix + absolutizePath(Path.of(value), buildDir).toString
      case _ if isMarkerValue(s) =>
        absolutizePath(Path.of(s), buildDir).toString
      case _ => s
    }

  def writeMapper(buildDir: Path): xsbti.compile.analysis.WriteMapper = {
    val bd = buildDir.toAbsolutePath.normalize()
    new xsbti.compile.analysis.WriteMapper {
      // VirtualFileRef: identity — all VFRs already have marker-prefixed IDs via MappedFileConverter (sbt 2 approach)
      override def mapSourceFile(sourceFile: xsbti.VirtualFileRef): xsbti.VirtualFileRef = sourceFile
      override def mapBinaryFile(binaryFile: xsbti.VirtualFileRef): xsbti.VirtualFileRef = binaryFile
      override def mapProductFile(productFile: xsbti.VirtualFileRef): xsbti.VirtualFileRef = productFile
      // Path: relativize to marker form
      override def mapOutputDir(outputDir: Path): Path = relativizePath(outputDir, bd)
      override def mapSourceDir(sourceDir: Path): Path = relativizePath(sourceDir, bd)
      override def mapClasspathEntry(classpathEntry: Path): Path = relativizePath(classpathEntry, bd)
      // javac/scalac options: most are not paths at all (left untouched); the few that embed one (-sourceroot, semanticdb's -sourceroot:/-targetroot:)
      // get the same marker treatment as every other path field above — see mapOptionString.
      override def mapJavacOption(javacOption: String): String = mapOptionString(javacOption, bd)
      override def mapScalacOption(scalacOption: String): String = mapOptionString(scalacOption, bd)
      override def mapProductStamp(file: xsbti.VirtualFileRef, productStamp: xsbti.compile.analysis.Stamp): xsbti.compile.analysis.Stamp = productStamp
      override def mapSourceStamp(file: xsbti.VirtualFileRef, sourceStamp: xsbti.compile.analysis.Stamp): xsbti.compile.analysis.Stamp = sourceStamp
      override def mapBinaryStamp(file: xsbti.VirtualFileRef, binaryStamp: xsbti.compile.analysis.Stamp): xsbti.compile.analysis.Stamp = binaryStamp
      override def mapMiniSetup(miniSetup: xsbti.compile.MiniSetup): xsbti.compile.MiniSetup = miniSetup
    }
  }

  def readMapper(buildDir: Path): xsbti.compile.analysis.ReadMapper = {
    val bd = buildDir.toAbsolutePath.normalize()
    new xsbti.compile.analysis.ReadMapper {
      // VirtualFileRef: identity — IDs stay as markers. MappedFileConverter.toPath() resolves them.
      override def mapSourceFile(sourceFile: xsbti.VirtualFileRef): xsbti.VirtualFileRef = sourceFile
      override def mapBinaryFile(binaryFile: xsbti.VirtualFileRef): xsbti.VirtualFileRef = binaryFile
      override def mapProductFile(productFile: xsbti.VirtualFileRef): xsbti.VirtualFileRef = productFile
      // Path: rebase markers to local absolute paths
      override def mapOutputDir(outputDir: Path): Path = absolutizePath(outputDir, bd)
      override def mapSourceDir(sourceDir: Path): Path = absolutizePath(sourceDir, bd)
      override def mapClasspathEntry(classpathEntry: Path): Path = absolutizePath(classpathEntry, bd)
      // See writeMapper's mapScalacOption/mapJavacOption: the reverse of mapOptionString, rebasing a marker-prefixed option value to this workspace.
      override def mapJavacOption(javacOption: String): String = unmapOptionString(javacOption, bd)
      override def mapScalacOption(scalacOption: String): String = unmapOptionString(scalacOption, bd)
      override def mapProductStamp(file: xsbti.VirtualFileRef, productStamp: xsbti.compile.analysis.Stamp): xsbti.compile.analysis.Stamp = productStamp
      override def mapSourceStamp(file: xsbti.VirtualFileRef, sourceStamp: xsbti.compile.analysis.Stamp): xsbti.compile.analysis.Stamp = sourceStamp
      override def mapBinaryStamp(file: xsbti.VirtualFileRef, binaryStamp: xsbti.compile.analysis.Stamp): xsbti.compile.analysis.Stamp = binaryStamp
      override def mapMiniSetup(miniSetup: xsbti.compile.MiniSetup): xsbti.compile.MiniSetup = miniSetup
    }
  }
}

/** VirtualFile with machine-independent IDs, matching sbt 2's MappedVirtualFile approach.
  *
  * The `id()` uses marker-prefixed paths: `${BASE}/relative`, `${LIB}/relative`, `${JDK}/relative`. This makes the zinc Analysis portable across machines at
  * compile time — analysis entries store virtual IDs, not absolute paths. When zinc needs actual file content, `toPath()` resolves the virtual ID back to a
  * real path using the configured roots.
  *
  * Extends BasicVirtualFileRef so equals()/hashCode() work symmetrically with deserialized analysis entries (which use BasicVirtualFileRef). PathBasedFile is
  * needed for Scala 3 compiler bridge.
  */
private[bleep] class PlainVirtualFile private (val path: Path, virtualId: String)
    extends xsbti.BasicVirtualFileRef(virtualId)
    with VirtualFile
    with xsbti.PathBasedFile {
  def contentHash(): Long =
    if (Files.exists(path)) {
      sbt.internal.inc.HashUtil.farmHash(Files.readAllBytes(path))
    } else {
      0L
    }

  /** Added to `xsbti.VirtualFile` in zinc 2 (via `HashedVirtualFileRef`), together with [[contentHashStr]].
    *
    * Zinc 2's own `MappedVirtualFile` is `Files.size(path)` with no existence guard; this keeps the guard the surrounding code already applies to
    * [[contentHash]], because bleep hands zinc virtual files for outputs that may not exist yet.
    */
  def sizeBytes(): Long =
    if (Files.exists(path)) Files.size(path) else 0L

  /** SHA-256 of the content, matching zinc 2's `MappedVirtualFile.contentHashStr` (`HashUtil.sha256HashStr(input)`) rather than inventing a rendering of
    * [[contentHash]] — the two are different hashes and zinc compares these strings against ones it produced itself.
    */
  def contentHashStr(): String =
    if (Files.exists(path)) sbt.internal.inc.HashUtil.sha256HashStr(input())
    else sbt.internal.inc.HashUtil.sha256HashStr(new java.io.ByteArrayInputStream(Array.emptyByteArray))

  def input(): java.io.InputStream = Files.newInputStream(path)
  def toPath(): Path = path
}

private[bleep] object PlainVirtualFile {
  import PortableAnalysisMappers.{coursierCacheDir, ivyLocalDir, jdkDir, BaseMarker, IvyMarker, JdkMarker, LibMarker}

  /** @deprecated No-op. BuildDir is now passed structurally via ProjectConfig. */
  def setBuildDir(dir: Path): Unit = ()

  def apply(path: Path, buildDir: Path): PlainVirtualFile = {
    val abs = path.toAbsolutePath.normalize()
    val bd = buildDir.toAbsolutePath.normalize()

    val virtualId =
      if (abs.startsWith(bd))
        s"$BaseMarker/${bd.relativize(abs).toString.replace('\\', '/')}"
      else if (abs.startsWith(coursierCacheDir))
        s"$LibMarker/${coursierCacheDir.relativize(abs).toString.replace('\\', '/')}"
      else if (abs.startsWith(jdkDir))
        s"$JdkMarker/${jdkDir.relativize(abs).toString.replace('\\', '/')}"
      else if (abs.startsWith(ivyLocalDir))
        s"$IvyMarker/${ivyLocalDir.relativize(abs).toString.replace('\\', '/')}"
      else {
        // Unknown root — use absolute path (same-machine only)
        java.io.File.separatorChar match {
          case '\\' => abs.toString.replace('\\', '/')
          case _    => abs.toString
        }
      }

    new PlainVirtualFile(abs, virtualId)
  }
}
