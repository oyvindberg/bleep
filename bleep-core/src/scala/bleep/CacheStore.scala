package bleep

import ryddig.Logger

import java.nio.file.{Files, Path, StandardCopyOption}
import java.util

/** Storage backend for the build cache: content-addressed blobs under string keys.
  *
  * Implementations: [[S3Client]] (S3-compatible HTTP services) and [[LocalDirStore]] (a directory on the local filesystem, for sharing compiled state between
  * checkouts/worktrees on one machine).
  *
  * The cache key is a digest of a project's INPUTS (source content, config, transitive dependency digests — see `commands.RemoteCache`'s class doc), never of
  * the bytes actually sitting at that key. Nothing about that key proves the stored bytes are what was written: bit rot on disk, a flaky network mount, or
  * (once a backend other than `file://`/S3 is added) a partial multi-part upload can all land corrupted bytes under an otherwise-valid key, and the attack
  * surface is real — a single flipped bit in a pushed archive, replayed through `TarGz.unpack`, either throws (if it breaks gzip/tar structure), lands
  * harmlessly (a padding byte), or silently writes WRONG class bytes or a file at the WRONG path, with `pull` reporting a normal, successful hit the whole
  * time. [[getObject]]/[[putObject]] close that gap with a layer every backend gets whether its own implementation remembers to ask for it or not: `putObject`
  * prepends a SHA-256 of the content before handing it to [[rawPutObject]]; `getObject` strips and verifies that prefix before returning anything to the
  * caller, throwing instead of returning silently-corrupted bytes. `headObject` is unaffected — it only tests presence, never reads content.
  *
  * This changed the on-disk/wire format of every cache entry, so `commands.RemoteCache.cacheKey`/`sourcegenCacheKey` moved to a new `v2/` key segment: entries
  * written before this existed are simply orphaned under their old (unprefixed) key, never read back and misdiagnosed as "corrupted" — not silently migrated,
  * not force-deleted, just never looked at again.
  */
trait CacheStore {

  /** Check if an object exists. Never reads content, so the checksum layer below does not apply here. */
  def headObject(key: String): Boolean

  /** Download an object, verified against the checksum [[putObject]] stored alongside it. Throws if missing OR if the checksum doesn't match what's actually on
    * disk/over the wire — see the class doc comment for why that distinction matters.
    */
  final def getObject(key: String): Array[Byte] = CacheStore.unwrapChecksum(key, rawGetObject(key))

  /** Upload an object, prefixed with a checksum [[getObject]] will verify on the way back out. Throws on failure. */
  final def putObject(key: String, content: Array[Byte]): Unit = rawPutObject(key, CacheStore.wrapWithChecksum(content))

  /** Backend-specific raw read — the exact bytes stored at `key`, checksum prefix included. Never call directly; go through [[getObject]]. */
  protected def rawGetObject(key: String): Array[Byte]

  /** Backend-specific raw write — stores `content` (already checksum-prefixed) exactly as given. Never call directly; go through [[putObject]]. */
  protected def rawPutObject(key: String, content: Array[Byte]): Unit
}

object CacheStore {

  /** SHA-256 digest size in bytes. */
  private val ChecksumLength = 32

  private[bleep] def wrapWithChecksum(content: Array[Byte]): Array[Byte] = {
    val checksum = Checksums.compute(content, Checksums.Algorithm.Sha256).bytes
    checksum ++ content
  }

  private[bleep] def unwrapChecksum(key: String, stored: Array[Byte]): Array[Byte] = {
    if (stored.length < ChecksumLength)
      throw new BleepException.Text(s"cache entry corrupted: $key (${stored.length} bytes, too short to even contain a checksum)")
    val (storedChecksum, content) = stored.splitAt(ChecksumLength)
    val actualChecksum = Checksums.compute(content, Checksums.Algorithm.Sha256).bytes
    if (!util.Arrays.equals(storedChecksum, actualChecksum))
      throw new BleepException.Text(s"cache entry corrupted (checksum mismatch): $key")
    content
  }
}

/** Cache backend backed by a local directory. Keys map directly to file paths under `root`.
  *
  * Writes are atomic: content goes to a temp file in the target directory, then an atomic move to the final name. Concurrent pushes of the same key (e.g. two
  * worktrees compiling the same digest) both succeed; content is identical because keys are content digests.
  */
class LocalDirStore(logger: Logger, root: Path) extends CacheStore {

  private def pathFor(key: String): Path = {
    val resolved = root.resolve(key).normalize()
    if (!resolved.startsWith(root)) throw new BleepException.Text(s"Cache key '$key' escapes cache root $root")
    resolved
  }

  override def headObject(key: String): Boolean =
    Files.isRegularFile(pathFor(key))

  override protected def rawGetObject(key: String): Array[Byte] = {
    val path = pathFor(key)
    if (!Files.isRegularFile(path)) throw new BleepException.Text(s"Cache object not found: $path")
    Files.readAllBytes(path)
  }

  override protected def rawPutObject(key: String, content: Array[Byte]): Unit = {
    val path = pathFor(key)
    Files.createDirectories(path.getParent)
    val temp = Files.createTempFile(path.getParent, s".${path.getFileName.toString}", ".tmp")
    try {
      Files.write(temp, content)
      Files.move(temp, path, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      logger.debug(s"cache PUT $path (${content.length} bytes)")
    } finally Files.deleteIfExists(temp): Unit
  }
}

object LocalDirStore {

  /** Interpret a `file://` cache URI as an absolute directory. */
  def fromUri(logger: Logger, uri: java.net.URI): LocalDirStore = {
    val root =
      try Path.of(uri).toAbsolutePath.normalize()
      catch {
        case e: IllegalArgumentException =>
          throw new BleepException.Text(s"Invalid file cache uri '$uri': ${e.getMessage}. Expected an absolute path like file:///path/to/cache")
      }
    new LocalDirStore(logger, root)
  }
}
