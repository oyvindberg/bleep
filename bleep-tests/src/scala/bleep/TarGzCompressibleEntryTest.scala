package bleep

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.io.ByteArrayOutputStream
import java.nio.file.{Files, Path}
import java.util.zip.GZIPOutputStream

/** `TarGz.unpack`'s corruption check used to reject a valid entry whenever its *uncompressed* declared size exceeded the *compressed* archive's total byte
  * length. That bound is wrong on its own terms: a highly compressible entry (repetitive bytes, or real-world generated source text) routinely has an
  * uncompressed size bigger than the whole gzip archive is compressed down to. This test pins the fix: such an entry must extract normally, not throw
  * "implausible entry size".
  */
class TarGzCompressibleEntryTest extends AnyFunSuite with Matchers {

  /** A minimal ustar entry, same construction as TarGzTraversalTest. */
  private def tarGzWithEntry(name: String, content: Array[Byte]): Array[Byte] = {
    val bout = new ByteArrayOutputStream()
    val gz = new GZIPOutputStream(bout)
    val header = new Array[Byte](512)
    name.getBytes("UTF-8").copyToArray(header, 0): Unit
    val size = String.format("%11o", content.length.toLong).replace(' ', '0')
    size.getBytes("UTF-8").copyToArray(header, 124): Unit
    header(156) = '0'.toByte
    "ustar ".getBytes("UTF-8").copyToArray(header, 257): Unit
    gz.write(header)
    gz.write(content)
    val padding = (512 - (content.length % 512)) % 512
    if (padding > 0) gz.write(new Array[Byte](padding))
    gz.write(new Array[Byte](1024))
    gz.close()
    bout.toByteArray
  }

  private def withTempDir(f: Path => Unit): Unit = {
    val dir = Files.createTempDirectory("bleep-targz-compressible")
    try f(dir)
    finally internal.FileUtils.deleteDirectory(dir)
  }

  test("an entry whose uncompressed size exceeds the compressed archive's total length still extracts") {
    withTempDir { dir =>
      // Highly repetitive content compresses far smaller than it is uncompressed -- exactly the shape of generated
      // source text, and enough on its own to make the archive's compressed length smaller than this one entry's
      // declared uncompressed size.
      val content = ("x" * 10000).getBytes("UTF-8")
      val archive = tarGzWithEntry("generated-sources/Big.java", content)

      content.length should be > archive.length

      val target = dir.resolve("target")
      TarGz.unpack(archive, target)

      Files.readString(target.resolve("generated-sources/Big.java")) shouldBe new String(content, "UTF-8")
    }
  }
}
