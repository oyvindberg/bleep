package bleep

import bleep.analysis.*
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.nio.file.Files
import java.nio.file.attribute.FileTime
import java.time.Instant

/** Regression test for a real bug found while testing the digest/sourcegen/remote-cache/copy-state rewrite on a production monorepo: `ZincBridge`'s per-source
  * stat check only consulted the content hash when `(ctime, mtime)` showed a difference — `FileStatEntry` stored those at MILLISECOND resolution
  * (`FileTime.toMillis`), so two writes to the same path landing in the same millisecond, with the same size, were indistinguishable from "no write happened at
  * all": the hash was never read, and a genuine content change silently passed as a noop. Confirmed empirically (a throwaway diagnostic, not kept) to reproduce
  * within single-digit attempts out of thousands when racing two real back-to-back writes — not a one-in-a-million edge case.
  *
  * Fixed by reading `ctime`/`mtime` at nanosecond resolution instead of truncating to milliseconds (`statFile`'s doc comment has the full reasoning, including
  * why this narrows the race rather than eliminating it in principle). This test pins the fix deterministically — no racing real file writes against OS timing,
  * which [[NoopManifestOptionsHashTest]]-style unit tests in this codebase deliberately avoid in favor of controlling the inputs directly:
  * `Files.setLastModifiedTime` lets us set two instants that share the same millisecond but differ within it, with no race at all.
  */
class NoopManifestTimestampPrecisionTest extends AnyFunSuite with Matchers {

  test("statFile distinguishes two timestamps that share the same millisecond but differ within it") {
    if (!NoopManifestStore.ctimeAvailable) cancel("noop-manifest mechanism is disabled on this platform (ctimeAvailable = false)")

    val path = Files.createTempFile("noop-precision-test-", ".txt")
    try {
      // Same millisecond (…123), different sub-millisecond component (100_000ns vs 900_000ns past it) — exactly the shape of two writes racing inside
      // one millisecond tick. A toMillis()-truncated comparison would read these as identical; a correct nanosecond comparison must not.
      val baseMillis = 1_700_000_000_123L
      val instantA = Instant.ofEpochMilli(baseMillis).plusNanos(100_000)
      val instantB = Instant.ofEpochMilli(baseMillis).plusNanos(900_000)

      Files.setLastModifiedTime(path, FileTime.from(instantA))
      val statA = NoopManifestStore.statFile(path)

      Files.setLastModifiedTime(path, FileTime.from(instantB))
      val statB = NoopManifestStore.statFile(path)

      withClue(s"both instants truncate to the same millisecond ($baseMillis) — sanity check on the test's own premise: ") {
        FileTime.from(instantA).toMillis shouldBe FileTime.from(instantB).toMillis
      }

      withClue(
        "LOAD-BEARING: mtimeNanos must distinguish these two writes — if it reads back equal, the fix has regressed to millisecond-only precision " +
          "and the original bug (a same-millisecond content change silently treated as unchanged) is back: "
      ) {
        statA.mtimeNanos should not be statB.mtimeNanos
      }
    } finally Files.deleteIfExists(path): Unit
  }
}
