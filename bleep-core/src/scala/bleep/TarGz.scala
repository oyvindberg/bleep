package bleep

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.file.{Files, Path}
import java.util.zip.{GZIPInputStream, GZIPOutputStream}
import scala.jdk.StreamConverters.*

/** Pack and unpack tar.gz archives from directory trees. Uses only JDK built-ins (no external dependencies).
  *
  * Implements only the subset of tar needed for caching: regular files with relative paths, no symlinks/hardlinks/devices.
  */
object TarGz {

  /** Sanity ceiling for a single tar entry's declared size, checked before ever allocating a buffer for it. Generous on purpose: this only needs to reject a
    * corrupted/implausible size field, never a legitimate one -- nothing this mechanism caches (one project's compiled classes, one sourcegen declaration's
    * output) comes anywhere near 1 GiB for a single file.
    */
  private val maxPlausibleEntrySize: Long = 1L << 30

  /** Create a tar.gz archive from a directory tree.
    *
    * @param root
    *   the directory to archive
    * @param include
    *   predicate over each regular file's absolute path; only paths returning true are packed
    * @return
    *   gzipped tar bytes
    */
  def pack(root: Path, include: Path => Boolean): Array[Byte] = {
    val files = scala.util
      .Using(Files.walk(root)) { stream =>
        stream.toScala(List).filter(p => Files.isRegularFile(p) && include(p)).sorted
      }
      .getOrElse(Nil)

    val bout = new ByteArrayOutputStream()
    val gzOut = new GZIPOutputStream(bout)

    files.foreach { file =>
      val relPath = root.relativize(file).toString.replace('\\', '/')
      val content = Files.readAllBytes(file)
      writeTarEntry(gzOut, relPath, content)
    }

    // Two 512-byte zero blocks mark end of archive
    gzOut.write(new Array[Byte](1024))
    gzOut.close()
    bout.toByteArray
  }

  /** Extract a tar.gz archive into a directory.
    *
    * @param archive
    *   gzipped tar bytes
    * @param targetDir
    *   directory to extract into (created if needed)
    */
  def unpack(archive: Array[Byte], targetDir: Path): Unit = {
    // Extract to a temp dir first, then merge for atomicity (see mergeInto below for why "merge" and not "replace").
    // This prevents partial state if the process is killed mid-extraction.
    //
    // The pid alone is not a unique enough tmp dir name: two archives unpacked concurrently into the SAME `targetDir` by the SAME process — e.g.
    // RemoteCache's thread pool pulling two sourcegen declarations for one consumer at once — would share one tmp dir and corrupt each other's
    // extraction. A random component makes every call's tmp dir unique regardless of what else is unpacking into the same destination at the same time.
    val tmpDir = targetDir.resolveSibling(
      targetDir.getFileName.toString + ".cache-tmp-" + ProcessHandle.current().pid() + "-" + java.util.UUID.randomUUID()
    )
    try {
      Files.createDirectories(tmpDir)
      val gzIn = new GZIPInputStream(new ByteArrayInputStream(archive))
      val headerBuf = new Array[Byte](512)

      var done = false
      // Set by a preceding PAX extended header ('x') entry; consumed by the regular entry that follows it. PAX is how
      // we represent a path that doesn't fit the ustar name field (see writeTarEntry) -- it's always a header of its
      // own, immediately before the entry it describes.
      var paxPath: Option[String] = None
      while (!done) {
        val bytesRead = readFully(gzIn, headerBuf)
        // A short read here is corruption or truncation, never a legitimate end-of-archive signal — conflating the two is exactly the bug this whole
        // block exists to not repeat (see the end-of-archive branch below for the real fix). `pack` always writes full 512-byte blocks; anything less
        // means the stream ended somewhere it structurally cannot.
        if (bytesRead < 512)
          throw new java.io.IOException(s"corrupt or truncated tar stream: expected a 512-byte header block, got only $bytesRead byte(s)")

        if (isZeroBlock(headerBuf)) {
          // POSIX tar's real end-of-archive marker is TWO consecutive all-zero 512-byte blocks (`pack` always writes exactly both, nothing after).
          // A bug fixed here: this used to stop at the FIRST zero block (or even a short read — see above) without ever reading further, so
          // `GZIPInputStream` never reached its own end-of-stream state and its CRC32+ISIZE trailer — covering every byte of the WHOLE decompressed
          // payload, every tar header included, not just file content — was never validated. A corrupted archive that still looked structurally
          // plausible past that point unpacked silently, with `pull` reporting a normal successful hit while serving wrong or missing files. Requiring
          // the real two-block marker, then explicitly draining whatever's left (forcing that trailer check) and requiring nothing remain, closes it:
          // any corruption anywhere in the stream — a header field, file content, the marker itself, or the trailer — now throws instead of passing.
          val secondBlockRead = readFully(gzIn, headerBuf)
          if (secondBlockRead < 512 || !isZeroBlock(headerBuf))
            throw new java.io.IOException("corrupt tar stream: end-of-archive marker is a single zero block, not the required two")
          val leftover = gzIn.readAllBytes()
          if (leftover.nonEmpty)
            throw new java.io.IOException(s"corrupt tar stream: ${leftover.length} unexpected byte(s) found after the end-of-archive marker")
          done = true
        } else {
          val typeFlag = headerBuf(156)
          val size = extractOctal(headerBuf, 124, 12)
          // A corrupted size field could otherwise demand an absurd or negative allocation. This used to bound against the archive's own
          // *compressed* byte length, which is wrong: an entry's size here is uncompressed, and a small, highly-compressible entry (generated
          // source text is exactly this) can legitimately be larger uncompressed than the whole gzip archive is compressed -- that false
          // positive rejected perfectly valid cache entries as "corrupt". Bound against a fixed, generous ceiling instead; nothing this
          // mechanism was ever meant to cache (compiled classes, generated sources) comes anywhere close to it.
          if (size < 0 || size > TarGz.maxPlausibleEntrySize)
            throw new java.io.IOException(s"corrupt tar stream: implausible entry size $size")

          if (typeFlag == 'x'.toByte) {
            val data = new Array[Byte](size.toInt)
            val dataRead = readFully(gzIn, data)
            if (dataRead < data.length)
              throw new java.io.IOException(s"corrupt or truncated tar stream: PAX header declared ${data.length} byte(s), got only $dataRead")
            val padding = (512 - (size % 512).toInt) % 512
            if (padding > 0) gzIn.skipNBytes(padding)
            paxPath = parsePaxRecords(data).get("path")
          } else {
            val namePart = extractString(headerBuf, 0, 100)
            val prefix = extractString(headerBuf, 345, 155)
            val ustarName = if (prefix.nonEmpty) s"$prefix/$namePart" else namePart
            val name = paxPath.getOrElse(ustarName)
            paxPath = None

            if (name.nonEmpty && size >= 0) {
              val content = new Array[Byte](size.toInt)
              val contentRead = readFully(gzIn, content)
              if (contentRead < content.length)
                throw new java.io.IOException(s"corrupt or truncated tar stream: entry '$name' declared ${content.length} byte(s), got only $contentRead")

              // Skip padding to 512-byte boundary
              val padding = (512 - (size % 512).toInt) % 512
              if (padding > 0) gzIn.skipNBytes(padding)

              val targetFile = entryPath(tmpDir, name)
              Files.createDirectories(targetFile.getParent)
              Files.write(targetFile, content): Unit
            }
          }
        }
      }

      gzIn.close()

      mergeInto(tmpDir, targetDir)
    } finally
      // Clean up temp dir
      try internal.FileUtils.deleteDirectory(tmpDir)
      catch { case _: Exception => () }
  }

  /** Move every regular file under `fromDir` to the same relative path under `intoDir`, creating parent directories as needed and overwriting whatever already
    * sits at that exact destination path — but never touching anything under `intoDir` that isn't the destination of one of `fromDir`'s own files (finding 4).
    *
    * The previous version of [[unpack]] deleted each TOP-LEVEL entry under `intoDir` that shared a name with one found in `fromDir` (e.g. the whole
    * `generated-sources` directory), then moved the freshly-extracted one into its place. An archive scoped to one sourcegen declaration's output only ever
    * contains that declaration's own sub-path (`generated-sources/<main>/...`), so that delete silently wiped every SIBLING declaration's output, any
    * pre-existing annotation-processor/KSP output living under that same top-level directory, and anything else not part of this particular archive. Merging
    * file-by-file instead means unpacking an archive can only ever ADD or OVERWRITE the exact files it contains — never remove something it didn't itself pack.
    *
    * This also means a project's ordinary `classes`/`.zinc` pull no longer wholesale-deletes stale `.class` files for sources removed since the archive was
    * pushed — same trade already accepted for copy-state (D8): the next real compile's own Zinc/ECJ incremental invalidation cleans those up, and deleting
    * [[bleep.commands.RemoteCache]]'s noop-manifest shortcut (D8, same change) guarantees that next compile is always a real one.
    */
  private def mergeInto(fromDir: Path, intoDir: Path): Unit = {
    Files.createDirectories(intoDir)
    scala.util
      .Using(Files.walk(fromDir)) { stream =>
        stream.toScala(List).filter(Files.isRegularFile(_)).foreach { file =>
          val dest = intoDir.resolve(fromDir.relativize(file))
          Files.createDirectories(dest.getParent)
          Files.deleteIfExists(dest)
          Files.move(file, dest, java.nio.file.StandardCopyOption.ATOMIC_MOVE): Unit
        }
      }
      .get
  }

  /** Resolve one archive entry inside the extraction directory, refusing any name that would land outside it.
    *
    * Archives come from the build cache, which is a trust boundary: whoever can write to the bucket or cache directory decides these bytes. An entry named
    * `../../../.ssh/authorized_keys` (or an absolute path) would otherwise be written wherever it points — the classic tar-traversal write primitive. Bleep
    * only ever packs relative paths under the project directory, so an escaping name is never a legitimate archive: throw instead of extracting it.
    */
  private def entryPath(intoDir: Path, name: String): Path = {
    val resolved = intoDir.resolve(name).normalize()
    if (!resolved.startsWith(intoDir.normalize()))
      throw new IllegalArgumentException(s"refusing to extract '$name': it resolves to $resolved, outside $intoDir")
    resolved
  }

  // ============================================================================
  // Tar format helpers (POSIX ustar subset)
  // ============================================================================

  /** Writes one logical entry. The classic ustar header has only a 100-byte name field (plus a 155-byte prefix field that a reader may splice in front of it,
    * which we still read for old archives but no longer write). Scala encodes any character that isn't a legal JVM identifier char as `$uXXXX` -- a single
    * space becomes `$u0020` -- so a backtick-quoted identifier with a few spaces in it produces a `.class` basename well past 100 bytes, with no `/` in it to
    * split on. POSIX pax works around exactly this: a `path` value of any length, carried in an extended header (`typeFlag == 'x'`) that precedes the entry it
    * applies to. We only ever pay for it when needed: anything that already fits the plain field is written exactly as before, so this doesn't touch the format
    * of a single entry already sitting in someone's cache.
    */
  private def writeTarEntry(out: java.io.OutputStream, name: String, content: Array[Byte]): Unit = {
    val nameBytes = name.getBytes("UTF-8")
    if (nameBytes.length <= 100) {
      writeTarBlock(out, nameBytes, '0'.toByte, content)
    } else {
      val paxData = paxRecord("path", name).getBytes("UTF-8")
      writeTarBlock(out, "PaxHeader".getBytes("UTF-8"), 'x'.toByte, paxData)
      // The real name field is unused by our own reader (it applies the preceding PAX path instead), but keep it a
      // valid 100-byte prefix of the real name for tools that don't understand PAX.
      writeTarBlock(out, nameBytes.take(100), '0'.toByte, content)
    }
  }

  /** One 512-byte ustar header followed by its content, padded to the next 512-byte boundary. `nameBytes` must already be at most 100 bytes.
    */
  private def writeTarBlock(out: java.io.OutputStream, nameBytes: Array[Byte], typeFlag: Byte, content: Array[Byte]): Unit = {
    val header = new Array[Byte](512)
    System.arraycopy(nameBytes, 0, header, 0, nameBytes.length)

    // File mode: 0644
    writeOctal(header, 100, 8, 0x1a4)
    // UID/GID: 0
    writeOctal(header, 108, 8, 0)
    writeOctal(header, 116, 8, 0)
    // Size
    writeOctal(header, 124, 12, content.length.toLong)
    // Mtime: 0 (reproducible)
    writeOctal(header, 136, 12, 0)
    // Type
    header(156) = typeFlag
    // USTAR magic
    "ustar\u0000".getBytes("UTF-8").copyToArray(header, 257): Unit
    // USTAR version
    "00".getBytes("UTF-8").copyToArray(header, 263): Unit

    // Compute checksum (sum of all bytes in header, treating checksum field as spaces)
    java.util.Arrays.fill(header, 148, 156, ' '.toByte)
    val checksum = header.map(b => (b.toInt & 0xff).toLong).sum
    writeOctal(header, 148, 7, checksum)
    header(155) = ' '.toByte

    out.write(header)
    out.write(content)

    // Pad to 512-byte boundary
    val padding = (512 - (content.length % 512)) % 512
    if (padding > 0) out.write(new Array[Byte](padding))
  }

  /** One PAX extended-header record: `"<len> <key>=<value>\n"`, where `<len>` is the length of the whole record, including its own digits. The length depends
    * on its own digit count, so compute it to a fixed point.
    */
  private def paxRecord(key: String, value: String): String = {
    val suffix = s" $key=$value\n"
    var length = suffix.length
    var prev = -1
    while (length != prev) {
      prev = length
      length = prev.toString.length + suffix.length
    }
    s"$length$suffix"
  }

  /** Parses the body of a PAX extended header ('x' typeFlag) into its key/value records. */
  private def parsePaxRecords(data: Array[Byte]): Map[String, String] = {
    val s = new String(data, "UTF-8")
    val records = scala.collection.mutable.Map.empty[String, String]
    var idx = 0
    while (idx < s.length) {
      val spaceIdx = s.indexOf(' ', idx)
      if (spaceIdx < 0) idx = s.length
      else {
        val len = s.substring(idx, spaceIdx).toInt
        val recordEnd = idx + len
        val eqIdx = s.indexOf('=', spaceIdx)
        val key = s.substring(spaceIdx + 1, eqIdx)
        val value = s.substring(eqIdx + 1, recordEnd - 1) // drop trailing '\n'
        records(key) = value
        idx = recordEnd
      }
    }
    records.toMap
  }

  private def writeOctal(buf: Array[Byte], offset: Int, length: Int, value: Long): Unit = {
    val octal = String.format(s"%${length - 1}o", value).replace(' ', '0')
    octal.getBytes("UTF-8").copyToArray(buf, offset): Unit
    buf(offset + length - 1) = 0
  }

  private def extractString(buf: Array[Byte], offset: Int, length: Int): String = {
    val end = buf.indexOf(0, offset).min(offset + length)
    val actualEnd = if (end < offset) offset + length else end
    new String(buf, offset, actualEnd - offset, "UTF-8").trim
  }

  private def extractOctal(buf: Array[Byte], offset: Int, length: Int): Long = {
    val s = extractString(buf, offset, length).trim
    if (s.isEmpty) 0L
    else java.lang.Long.parseLong(s, 8)
  }

  private def isZeroBlock(buf: Array[Byte]): Boolean =
    buf.forall(_ == 0)

  private def readFully(in: java.io.InputStream, buf: Array[Byte]): Int = {
    var total = 0
    while (total < buf.length) {
      val n = in.read(buf, total, buf.length - total)
      if (n < 0) return total
      total += n
    }
    total
  }

  private implicit class ArrayIndexOfOps(val arr: Array[Byte]) extends AnyVal {
    def indexOf(b: Byte, from: Int): Int = {
      var i = from
      while (i < arr.length) {
        if (arr(i) == b) return i
        i += 1
      }
      -1
    }
  }
}
