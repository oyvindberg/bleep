package bleep.analysis

import java.io.{DataInputStream, DataOutputStream}
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{Files, Path, StandardCopyOption}

/** Persistent fast-path cache that lets bleep skip Zinc entirely when nothing about a project has changed since its last successful compile.
  *
  * The manifest captures per-source/per-dir/per-output-dir `(ctime, mtime, size)` tuples plus a hash of compiler options and the recorded result. On the next
  * compile attempt, [[ZincBridge.isNoop]] short-circuits when every recorded stat still matches.
  *
  * The format is binary; see `NoopManifestVersion` for evolution. Old versions are treated as cache misses (forces a Zinc round-trip which then writes a fresh
  * manifest).
  *
  * Lives in `bleep-core` (not `bleep-bsp`) because [[regenerateFromLocal]] is also the one place `ZincBridge`'s own post-compile manifest write goes through —
  * `bleep-bsp` depends on `bleep-core`, not the other way around. `bleep.commands.RemoteCache` does NOT call this (D8, the
  * digest/sourcegen/remote-cache/copy-state plan): a pull's or a copy-state clone's first following compile always runs a real Zinc/ECJ incremental check
  * instead of a regenerated fast-path shortcut, which is also what lets `regenerateFromLocal` decline cleanly (returning `None`, see its doc comment) rather
  * than ever writing a manifest from a value it couldn't actually determine.
  */
object NoopManifestStore {

  /** Per-file (or per-directory) stat tuple captured at compile time. */
  /** `contentHash` is 0 for anything not hashed — directories, and entries from before the hash existed.
    *
    * It exists for one case: a source whose timestamps moved but whose bytes did not. That is the single most common reason the noop fast path declines and
    * zinc then finds nothing to recompile (`noop_disagreement` in the metrics), because a checkout, a formatter or a code generator rewriting identical content
    * moves ctime without changing the file. Comparing the hash turns a full zinc invalidation into one read of a file we already stat.
    */
  /** A dependency's analysis file as this project last saw it.
    *
    * mtime alone was the check, and it is the wrong one: any recompile of the dependency rewrites its `analysis.zip` and moves the mtime, even when the
    * resulting analysis is byte-identical — which `ConsistentAnalysisFormat(reproducible = true)` makes the common case. Every downstream project then declined
    * the fast path and made zinc prove, the expensive way, that nothing had changed. Measured: 100% of organic `noop_disagreement` events were exactly this.
    *
    * mtime is kept as the cheap first test; the hash is only read when it disagrees.
    */
  case class DepAnalysisStat(mtimeMillis: Long, contentHash: Long)

  /** `ctimeNanos`/`mtimeNanos`: nanosecond-resolution timestamps, not the millisecond-truncated values `FileTime.toMillis` would give — see [[statFile]]'s doc
    * comment for why the precision matters here specifically.
    */
  case class FileStatEntry(ctimeNanos: Long, mtimeNanos: Long, size: Long, contentHash: Long)

  case class NoopManifest(
      sourceStats: Map[Path, FileStatEntry],
      sourceDirStats: Map[Path, FileStatEntry], // source dir + subdirs → stat (detects file add/delete)
      outputDirStats: Map[Path, FileStatEntry], // output dir + subdirs → stat (detects class file add/delete)
      depAnalysisStats: Map[Path, DepAnalysisStat], // outputDir → dep analysis mtime + content hash
      classpathStats: Map[Path, FileStatEntry], // external classpath entry (a jar, not another project's output dir — see regenerateFromLocal) → stat
      optionsHash: Long,
      cachedResult: ProjectCompileSuccess
  )

  /** True on macOS/Linux. False on Windows where Java's `unix:ctime` attribute is unsupported. When false, [[isNoop]] short-circuits to None and the manifest
    * mechanism is fully disabled.
    */
  val ctimeAvailable: Boolean =
    !System.getProperty("os.name", "").toLowerCase.contains("win")

  private val NoopManifestMagic: Int = 0x4e4f4f50
  // v4: sourceDirStats records source roots *and every nested subdirectory*. v3 recorded
  // only the top-level roots, so a file added in a nested package dir bumped no recorded
  // mtime and the project was wrongly declared a noop. v3 manifests are a cache miss.
  // v7: classpathStats records each external classpath entry (a resolved dependency jar) — the noop check had no signal at all for a project's own
  // `dependencies:` changing (adding, removing or swapping a coordinate): not a source change, not a dependent project's analysis change, not a
  // compiler-option change. Zinc's own MiniSetup.classpathHash would have caught this, but the whole point of the fast path is skipping Zinc entirely.
  // v8: FileStatEntry's ctime/mtime moved from millisecond to nanosecond resolution (see statFile's doc comment) — a real production report of a
  // generated source silently not being recompiled traced to a content change landing in the same millisecond as the recorded stat, with the same
  // size, which skipped the content-hash fallback entirely. An old v7-or-earlier manifest's millisecond-scale values never match a freshly computed
  // nanosecond-scale stat, so this bump is for clarity, not correctness — the mismatch would already force a safe recompile either way.
  private val NoopManifestVersion: Byte = 8

  /** Path of the manifest file, sibling to the analysis file. */
  def manifestPath(analysisFile: Path): Path =
    analysisFile.resolveSibling("noop-manifest.bin")

  /** Stat a file: read ctime, mtime, size, at whatever precision the filesystem actually gives — nanoseconds, not `FileTime.toMillis`'s truncated value.
    *
    * Why this matters: a content change that lands in the same MILLISECOND as the previously recorded stat, with the same size, used to be invisible — the
    * content hash is only consulted when the timestamp comparison itself detects a difference (see `ZincBridge`'s per-source checks), so a millisecond-tie
    * meant the hash was never read at all, and a real change silently passed as a noop. Confirmed empirically: two back-to-back writes to the same path land in
    * the same millisecond easily (within single-digit attempts out of thousands), which matched a real production report of a generated source not being
    * recompiled. APFS and modern Linux filesystems report nanosecond-resolution timestamps; reading at that resolution instead of truncating to milliseconds
    * shrinks the collision window by roughly six orders of magnitude. It does not make the race impossible — two writes sharing the exact same
    * nanosecond-timestamp AND the exact same size is not provably excluded — so this is a mitigation, not a proof, same as every other stat-based shortcut in
    * this file.
    */
  def statFile(path: Path): FileStatEntry = {
    val attrs = Files.readAttributes(path, classOf[BasicFileAttributes])
    val ctimeAttr = Files.getAttribute(path, "unix:ctime").asInstanceOf[java.nio.file.attribute.FileTime]
    FileStatEntry(
      ctimeNanos = ctimeAttr.to(java.util.concurrent.TimeUnit.NANOSECONDS),
      mtimeNanos = attrs.lastModifiedTime().to(java.util.concurrent.TimeUnit.NANOSECONDS),
      size = attrs.size(),
      contentHash = 0L
    )
  }

  /** As [[statFile]], plus a content hash. Only for source FILES — directories have no content and never take this path. `None` when [[hashContent]] can't hash
    * `path` — see that method's doc comment for why that's the one case this doesn't throw.
    */
  def statSourceFile(path: Path): Option[FileStatEntry] = hashContent(path).map(h => statFile(path).copy(contentHash = h))

  /** As [[statFile]], but `None` instead of throwing when `path` has vanished since the caller decided to stat it — the same narrow race [[hashContent]] and
    * [[bleep.Digests]]'s own `D4` boundary exist for, here for a classpath entry rather than a source file.
    */
  def statFileIfExists(path: Path): Option[FileStatEntry] =
    try Some(statFile(path))
    catch { case _: java.nio.file.NoSuchFileException => None }

  /** FNV-1a over the file's bytes. Not cryptographic: it only has to change when the content does, and a source file we mis-hash costs a recompile, not a wrong
    * answer — zinc still does the real comparison.
    *
    * Used only in the noop fast-path's hot comparisons, never to decide whether to trust a result outright — so the one race this is expected to run into (a
    * dependency recompiling concurrently replaces its own analysis file via atomic rename right as this reads it, or — on the write side,
    * [[regenerateFromLocal]] — a source vanishing between the caller's walk and this read) is narrowly caught and reported as `None`, exactly the same
    * one-exception-boundary shape [[bleep.Digests]] uses for its own vanished-file race (`D4`). Every other exception (permission errors, disk errors, a
    * genuinely corrupt filesystem) propagates as a real throw: silently folding those into the same "couldn't hash it" outcome used to make a real failure
    * indistinguishable from this one ordinary, expected race — finding 11's `hashContent` returning `0` on *any* exception.
    */
  def hashContent(path: Path): Option[Long] =
    try {
      var h = 0xcbf29ce484222325L
      val prime = 0x100000001b3L
      val in = Files.newInputStream(path)
      try {
        val buf = new Array[Byte](64 * 1024)
        var n = in.read(buf)
        while (n > 0) {
          var i = 0
          while (i < n) { h ^= (buf(i) & 0xffL); h *= prime; i += 1 }
          n = in.read(buf)
        }
      } finally in.close()
      // Never collide with "not hashed".
      Some(if (h == 0L) 1L else h)
    } catch { case _: java.nio.file.NoSuchFileException => None }

  /** Drop source directories that are nested under another source directory. E.g. given {src, src/java}, drop src/java since walking src already covers it. */
  def removeNestedDirs(dirs: Set[Path]): Set[Path] = {
    val abs = dirs.map(_.toAbsolutePath.normalize())
    abs.filter(d => !abs.exists(other => other != d && d.startsWith(other)))
  }

  /** Every directory at or below `root`, inclusive. Empty when `root` is not a directory.
    *
    * Recording nested dirs (not just the root) is what makes file *additions* detectable by stat alone: adding `src/java/com/foo/New.java` bumps the mtime of
    * `src/java/com/foo` only — no ancestor's mtime changes — so a manifest holding just `src/java` cannot see it.
    */
  def collectDirsRecursively(root: Path): Array[Path] =
    if (!Files.isDirectory(root)) Array.empty
    else {
      import scala.jdk.CollectionConverters.*
      scala.util.Using.resource(Files.walk(root)) { stream =>
        stream.iterator().asScala.filter(Files.isDirectory(_)).toArray
      }
    }

  private val colonValueOption = raw"^(-[A-Za-z][\w-]*:)(.+)$$".r

  /** `-sourceroot <path>` (two tokens) or `-sourceroot:<path>` (one, colon-joined) embeds an absolute path directly into a scalac/javac option — bleep injects
    * it, pinned to the project's own build dir, because Scala 3 otherwise records every source path in TASTy relative to the compiler's working directory,
    * which for a long-lived daemon is wherever it happened to be started rather than anything project-specific (see `ResolveProjects.sourceRoot`). The same
    * shape shows up in Scala Native's position-relativization paths. Either way, the value is real and absolute by the time it reaches here — the token form
    * (`${BUILD_DIR}`) is only how it's declared in `bleep.yaml`; `ResolveProjects` fills it to the project's actual build dir before this ever sees it, the
    * same way [[bleep.analysis]]'s `PortableAnalysisMappers` rebases it before Zinc's own `MiniSetup` check runs — but that only makes ZINC'S decision
    * path-portable, not this one, and copy-state's whole premise is a second workspace at a different absolute path. Without this, every Scala 3 project's
    * options hash differs from a sibling workspace's by construction, declining a noop no matter how identical the sources are.
    */
  private def relativizeToBuildDir(s: String, buildDir: Path): String = {
    val buildDirStr = buildDir.toString
    val token = bleep.model.Replacements.known.BuildDir
    def rel(v: String): String =
      if (v == buildDirStr) token
      else if (v.startsWith(buildDirStr) && (v.charAt(buildDirStr.length) == '/' || v.charAt(buildDirStr.length) == '\\'))
        token + "/" + v.substring(buildDirStr.length + 1).replace('\\', '/')
      else v
    s match {
      case colonValueOption(prefix, value) => prefix + rel(value)
      case _                               => rel(s)
    }
  }

  /** FNV-1a hash of compiler options — and of the [[OutputDeterminants]], which decide the output just as much — for cheap equality check.
    *
    * `buildDir` is used only to relativize path-bearing options (`-sourceroot` and the like, see [[relativizeToBuildDir]]) before hashing them — never to
    * change what's actually passed to the compiler. Two workspaces with identical sources at different absolute paths must hash equal here; that's the entire
    * reason this parameter exists.
    */
  def computeOptionsHash(language: ProjectLanguage.ScalaJava, ecjVersion: Option[String], determinants: OutputDeterminants, buildDir: Path): Long = {
    var hash = 0xcbf29ce484222325L
    val prime = 0x100000001b3L

    def mix(s: String): Unit = {
      var i = 0
      while (i < s.length) {
        hash ^= s.charAt(i).toLong
        hash *= prime
        i += 1
      }
      hash ^= 0L // separator
      hash *= prime
    }

    mix(language.scalaVersion)
    language.scalaOptions.foreach(opt => mix(relativizeToBuildDir(opt, buildDir)))
    language.javaOptions.foreach(opt => mix(relativizeToBuildDir(opt, buildDir)))
    ecjVersion.foreach(mix)
    determinants.asZincExtra.foreach { case (k, v) => mix(k); mix(v) }
    determinants.transformedClasses.toList.sortBy(_._1).foreach { case (name, c) => mix(name); mix(c.kind.value); mix(c.hash) }
    hash
  }

  /** Build + write a manifest by stat'ing the local filesystem. Called only from `ZincBridge`'s own post-compile write (D8 deleted the one other caller,
    * `RemoteCache.Pull`'s post-extraction regeneration — see `commands.RemoteCache`'s own doc comment).
    *
    * Returns the constructed manifest so the caller can populate any in-memory cache. `None` on Windows (no-op, `ctimeAvailable` is false), and also when a
    * source file, a dependency's analysis file, or a classpath entry this needs to stat vanishes mid-walk (finding 11: this used to paper over that with a
    * `DepAnalysisStat(0,0)` sentinel for a missing dependency analysis — now it abandons the whole regeneration instead of writing a manifest built from a
    * known-wrong entry; the caller already succeeded its compile before calling this, so declining to write a fresh manifest just means the next compile takes
    * the real Zinc path instead of the fast one, never a wrong answer).
    */
  def regenerateFromLocal(
      analysisFile: Path,
      sourceDirs: Set[Path],
      sourceFiles: Array[Path],
      dependencyAnalyses: Map[Path, Path],
      classpath: Seq[Path],
      language: ProjectLanguage.ScalaJava,
      ecjVersion: Option[String],
      determinants: OutputDeterminants,
      result: ProjectCompileSuccess,
      buildDir: Path
  ): Option[NoopManifest] = {
    if (!ctimeAvailable) return None

    val sourceStatsBuilder = Map.newBuilder[Path, FileStatEntry]
    var i = 0
    while (i < sourceFiles.length) {
      val path = sourceFiles(i)
      statSourceFile(path) match {
        case Some(stat) => sourceStatsBuilder += path -> stat
        case None       => return None // vanished between the caller's source walk and this stat — decline this round, see the method doc comment
      }
      i += 1
    }
    val sourceStats = sourceStatsBuilder.result()

    // Stat source directories and every nested subdirectory — a dir's mtime changes when a
    // file is added/deleted/renamed directly inside it (POSIX), but NOT when something
    // changes in a descendant. Recording only the roots therefore misses additions in
    // package subdirectories, which is exactly what code generators produce.
    val sourceDirStatsMap = removeNestedDirs(sourceDirs).iterator
      .flatMap(collectDirsRecursively)
      .map(dir => dir -> statFile(dir))
      .toMap

    // `dependencyAnalyses` is already filtered to dependencies whose analysis file existed when the caller built it (see `CompileInputs.dependencyAnalyses`'s
    // doc comment) — a miss here is that file vanishing in the narrow window since (another recompile's atomic rename, or `bleep clean` racing this one),
    // not the ordinary "dependency never compiled" case. Either way, there's no sound stat to record, so this abandons the whole regeneration rather than
    // writing the `DepAnalysisStat(0, 0)` sentinel finding 11 named: that sentinel reads back later as "definitely not hashed", which happened to decline the
    // fast path safely here, but only by accident — the next bit of code that assumes a recorded stat is a real one would not be so lucky.
    val depStatsBuilder = Map.newBuilder[Path, DepAnalysisStat]
    val depIter = dependencyAnalyses.iterator
    while (depIter.hasNext) {
      val (outputDir, depAnalysisFile) = depIter.next()
      if (!Files.exists(depAnalysisFile)) return None
      hashContent(depAnalysisFile) match {
        case Some(hash) => depStatsBuilder += outputDir -> DepAnalysisStat(Files.getLastModifiedTime(depAnalysisFile).toMillis, hash)
        case None       => return None
      }
    }
    val depStats = depStatsBuilder.result()

    // Stat every EXTERNAL classpath entry — a resolved dependency jar, not another project's own output dir (those are directories, already covered more
    // precisely above via depAnalysisStats, which can tell "recompiled but byte-identical" apart from a real change; a jar never recompiles in place like
    // that, so a cheap stat is enough here). This is the one signal that catches a project's own `dependencies:` changing — adding, removing or swapping a
    // coordinate — with no source file and no dependent project's analysis touched at all.
    val classpathStatsBuilder = Map.newBuilder[Path, FileStatEntry]
    val cpIter = classpath.filter(Files.isRegularFile(_)).iterator
    while (cpIter.hasNext) {
      val entry = cpIter.next()
      statFileIfExists(entry) match {
        case Some(stat) => classpathStatsBuilder += entry -> stat
        case None       => return None // vanished mid-walk — decline this round, same as a vanished source or dependency analysis above
      }
    }
    val classpathStats = classpathStatsBuilder.result()

    // Stat output directories (outputDir + all subdirs).
    // Directory mtime changes on file add/delete — catches class file deletion cheaply.
    val outputDirStatsMap: Map[Path, FileStatEntry] =
      collectDirsRecursively(result.outputDir).map(d => d -> statFile(d)).toMap

    val manifest = NoopManifest(
      sourceStats = sourceStats,
      sourceDirStats = sourceDirStatsMap,
      outputDirStats = outputDirStatsMap,
      depAnalysisStats = depStats,
      classpathStats = classpathStats,
      optionsHash = computeOptionsHash(language, ecjVersion, determinants, buildDir),
      cachedResult = result
    )

    write(analysisFile, manifest)
    Some(manifest)
  }

  /** Serialize a manifest to disk via tmp + atomic rename. */
  def write(analysisFile: Path, manifest: NoopManifest): Unit = {
    val target = manifestPath(analysisFile)
    val tmpFile = target.resolveSibling(target.getFileName.toString + ".tmp")
    val out = new DataOutputStream(new java.io.BufferedOutputStream(Files.newOutputStream(tmpFile)))
    try {
      out.writeInt(NoopManifestMagic)
      out.writeByte(NoopManifestVersion)
      out.writeLong(manifest.optionsHash)

      out.writeInt(manifest.sourceStats.size)
      manifest.sourceStats.foreach { case (path, stat) =>
        out.writeUTF(path.toString)
        out.writeLong(stat.ctimeNanos)
        out.writeLong(stat.mtimeNanos)
        out.writeLong(stat.size)
        out.writeLong(stat.contentHash)
      }

      out.writeInt(manifest.sourceDirStats.size)
      manifest.sourceDirStats.foreach { case (dir, stat) =>
        out.writeUTF(dir.toString)
        out.writeLong(stat.ctimeNanos)
        out.writeLong(stat.mtimeNanos)
        out.writeLong(stat.size)
      }

      out.writeInt(manifest.outputDirStats.size)
      manifest.outputDirStats.foreach { case (dir, stat) =>
        out.writeUTF(dir.toString)
        out.writeLong(stat.ctimeNanos)
        out.writeLong(stat.mtimeNanos)
        out.writeLong(stat.size)
      }

      out.writeInt(manifest.depAnalysisStats.size)
      manifest.depAnalysisStats.foreach { case (outputDir, stat) =>
        out.writeUTF(outputDir.toString)
        out.writeLong(stat.mtimeMillis)
        out.writeLong(stat.contentHash)
      }

      out.writeInt(manifest.classpathStats.size)
      manifest.classpathStats.foreach { case (entry, stat) =>
        out.writeUTF(entry.toString)
        out.writeLong(stat.ctimeNanos)
        out.writeLong(stat.mtimeNanos)
        out.writeLong(stat.size)
      }

      out.writeUTF(manifest.cachedResult.outputDir.toString)
      val analysisPath = manifest.cachedResult.analysisFile match {
        case Some(p) => p.toString
        case None    => ""
      }
      out.writeUTF(analysisPath)
      out.writeInt(manifest.cachedResult.classFiles.size)
      manifest.cachedResult.classFiles.foreach(cf => out.writeUTF(cf.toString))

      out.flush()
    } finally out.close()

    val _ = Files.move(tmpFile, target, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
  }

  /** Load a manifest from disk. Returns None if the file doesn't exist or has a stale format version. */
  def load(analysisFile: Path): Option[NoopManifest] = {
    val target = manifestPath(analysisFile)
    if (!Files.exists(target)) return None

    val in = new DataInputStream(new java.io.BufferedInputStream(Files.newInputStream(target)))
    try {
      val magic = in.readInt()
      if (magic != NoopManifestMagic)
        throw new IllegalStateException(s"Bad noop-manifest magic: 0x${magic.toHexString}, expected 0x${NoopManifestMagic.toHexString}")
      val version = in.readByte()
      if (version != NoopManifestVersion) return None
      val optionsHash = in.readLong()

      val sourceCount = in.readInt()
      val sourceStatsBuilder = Map.newBuilder[Path, FileStatEntry]
      sourceStatsBuilder.sizeHint(sourceCount)
      var i = 0
      while (i < sourceCount) {
        val path = Path.of(in.readUTF())
        val ctime = in.readLong()
        val mtime = in.readLong()
        val size = in.readLong()
        val hash = in.readLong()
        sourceStatsBuilder += path -> FileStatEntry(ctime, mtime, size, hash)
        i += 1
      }

      val dirCount = in.readInt()
      val sourceDirStatsBuilder = Map.newBuilder[Path, FileStatEntry]
      sourceDirStatsBuilder.sizeHint(dirCount)
      i = 0
      while (i < dirCount) {
        val dir = Path.of(in.readUTF())
        val dirCtime = in.readLong()
        val dirMtime = in.readLong()
        val dirSize = in.readLong()
        sourceDirStatsBuilder += dir -> FileStatEntry(dirCtime, dirMtime, dirSize, 0L)
        i += 1
      }

      val outDirCount = in.readInt()
      val outputDirStatsBuilder = Map.newBuilder[Path, FileStatEntry]
      outputDirStatsBuilder.sizeHint(outDirCount)
      i = 0
      while (i < outDirCount) {
        val dir = Path.of(in.readUTF())
        val outCtime = in.readLong()
        val outMtime = in.readLong()
        val outSize = in.readLong()
        outputDirStatsBuilder += dir -> FileStatEntry(outCtime, outMtime, outSize, 0L)
        i += 1
      }

      val depCount = in.readInt()
      val depStatsBuilder = Map.newBuilder[Path, DepAnalysisStat]
      depStatsBuilder.sizeHint(depCount)
      i = 0
      while (i < depCount) {
        val outputDir = Path.of(in.readUTF())
        val mtime = in.readLong()
        val depHash = in.readLong()
        depStatsBuilder += outputDir -> DepAnalysisStat(mtime, depHash)
        i += 1
      }

      val classpathCount = in.readInt()
      val classpathStatsBuilder = Map.newBuilder[Path, FileStatEntry]
      classpathStatsBuilder.sizeHint(classpathCount)
      i = 0
      while (i < classpathCount) {
        val entry = Path.of(in.readUTF())
        val cpCtime = in.readLong()
        val cpMtime = in.readLong()
        val cpSize = in.readLong()
        classpathStatsBuilder += entry -> FileStatEntry(cpCtime, cpMtime, cpSize, 0L)
        i += 1
      }

      val outputDir = Path.of(in.readUTF())
      val analysisPathStr = in.readUTF()
      val cachedAnalysisFile = if (analysisPathStr.isEmpty) None else Some(Path.of(analysisPathStr))
      val classFileCount = in.readInt()
      val classFilesBuilder = Set.newBuilder[Path]
      classFilesBuilder.sizeHint(classFileCount)
      i = 0
      while (i < classFileCount) {
        classFilesBuilder += Path.of(in.readUTF())
        i += 1
      }

      Some(
        NoopManifest(
          sourceStats = sourceStatsBuilder.result(),
          sourceDirStats = sourceDirStatsBuilder.result(),
          outputDirStats = outputDirStatsBuilder.result(),
          depAnalysisStats = depStatsBuilder.result(),
          classpathStats = classpathStatsBuilder.result(),
          optionsHash = optionsHash,
          cachedResult = ProjectCompileSuccess(outputDir, classFilesBuilder.result(), cachedAnalysisFile)
        )
      )
    } finally in.close()
  }
}
