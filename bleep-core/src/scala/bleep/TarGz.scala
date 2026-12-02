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
    // Extract to a temp dir first, then rename for atomicity.
    // This prevents partial state if the process is killed mid-extraction.
    val tmpDir = targetDir.resolveSibling(targetDir.getFileName.toString + ".cache-tmp-" + ProcessHandle.current().pid())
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
        if (bytesRead < 512 || isZeroBlock(headerBuf)) {
          done = true
        } else {
          val typeFlag = headerBuf(156)
          val size = extractOctal(headerBuf, 124, 12)

          if (typeFlag == 'x'.toByte) {
            val data = new Array[Byte](size.toInt)
            readFully(gzIn, data): Unit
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
              readFully(gzIn, content): Unit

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

      // Move extracted files into target dir
      Files.createDirectories(targetDir)
      scala.util
        .Using(Files.list(tmpDir)) { stream =>
          stream.forEach { entry =>
            val dest = targetDir.resolve(tmpDir.relativize(entry))
            // Delete existing target if present, then move
            if (Files.isDirectory(dest)) internal.FileUtils.deleteDirectory(dest)
            else Files.deleteIfExists(dest)
            Files.move(entry, dest, java.nio.file.StandardCopyOption.ATOMIC_MOVE): Unit
          }
        }
        .get
    } finally
      // Clean up temp dir
      try internal.FileUtils.deleteDirectory(tmpDir)
      catch { case _: Exception => () }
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
