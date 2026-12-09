package bleep

import bleep.model.CrossProjectName
import cats.effect.{IO, Resource}

import java.io.RandomAccessFile
import java.nio.channels.{FileChannel, FileLock, OverlappingFileLockException}
import java.nio.file.{Files, Path}
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.locks.ReentrantLock
import scala.jdk.CollectionConverters.*

/** Per-project read/write lock for compile and link operations.
  *
  * Cross-process: backed by Java NIO FileLock with shared/exclusive modes.
  *   - Exclusive (writer): one holder at a time, no concurrent readers anywhere.
  *   - Shared (reader): multiple holders allowed concurrently across processes; no concurrent writer.
  *
  * Within-JVM: NIO file locks throw OverlappingFileLockException if the same JVM tries to lock the same file twice through different channels, even when both
  * want shared. We work around this by holding ONE shared file lock per project per JVM, refcounting within-JVM holders. The first shared acquirer opens the
  * channel and acquires the file lock; subsequent shared acquirers in this JVM bump a refcount; the last shared releaser closes the channel.
  *
  * Lock files live in the parent of the output directory (e.g. `target/.bleep-lock`, not `target/classes/.bleep-lock`). On Windows, mandatory file locks
  * prevent ALL access to the locked file — placing the lock inside the classes directory would break Zinc's class file scanning.
  *
  * Moved here from `bleep-bsp` (where it started as `bleep.bsp.ProjectLock`) so `RemoteCache`, which lives in `bleep-core`, can take the same lock a compile
  * takes — `bleep-bsp` depends on `bleep-core`, not the other way around, so the lock had to live wherever the lowest common user is. `bleep-core` already
  * depends on `org.typelevel::cats-effect` (see `bleep.yaml`'s `bleep-core` project), so this move does not add a new dependency edge.
  */
object ProjectLock {

  sealed trait LockMode
  object LockMode {
    case object Exclusive extends LockMode
    case object Shared extends LockMode
  }

  /** Acquire a lock for a project's read or write operations.
    *
    * @param project
    *   The project to lock
    * @param outputDir
    *   The project's output directory (lock file lives in its parent)
    * @param mode
    *   Exclusive for writes (compile/link), Shared for reads (compile of dependents that read this project's classes)
    * @param timeout
    *   Maximum time to wait for lock acquisition
    * @param onContention
    *   Called once on the first failed lock attempt (before retrying)
    * @param operation
    *   Short description of what this acquisition is for (e.g. `"compile"`, `"copy-state clone"`) — recorded in the holder sidecar so a timeout elsewhere can
    *   name what is actually holding the lock, instead of just naming the project.
    * @return
    *   Resource that holds the lock while in scope. The boolean indicates whether there was contention (true = had to wait).
    */
  def acquire(
      project: CrossProjectName,
      outputDir: Path,
      mode: LockMode,
      timeout: scala.concurrent.duration.FiniteDuration,
      onContention: () => Unit,
      operation: String
  ): Resource[IO, Boolean] =
    LockFiles.acquire(LockFiles.lockFileFor(outputDir), outputDir, project.value, mode, timeout, onContention, operation)

  /** Exception when lock acquisition times out. Names the project and, when a holder sidecar is on disk, the actual holder (pid, operation, how long ago it
    * started) — see [[LockFiles.readHolder]]. Before this, a timeout named only the project and the timeout duration, which made a stuck lock impossible to
    * diagnose server-side: nothing said who or what was holding it.
    *
    * `abandonedWriterStillRunning` names the other case a timeout can mean: no cross-process `FileLock` contention at all (no holder sidecar), but an abandoned
    * writer thread registered via [[registerAbandonedWriter]] for this exact `outputDir` is still alive — see that method's doc comment.
    */
  class LockTimeoutException(
      subject: String,
      timeout: scala.concurrent.duration.FiniteDuration,
      holder: Option[LockFiles.Holder],
      abandonedWriterStillRunning: Boolean
  ) extends Exception(LockFiles.timeoutMessage(subject, timeout, holder, abandonedWriterStillRunning))

  /** Register a thread that is still writing into `outputDir` after this JVM gave up waiting for it to stop on its own — [[ZincBridge.runEcj]]'s
    * abandoned-ECJ-thread case is the one caller today: ECJ cannot be interrupted (see that method's own doc comment on why), so a cancelled compile whose ECJ
    * thread doesn't exit within its own grace period returns control to its caller — and releases this project's lock — while that thread keeps running and
    * keeps writing `.class` files into `outputDir` on its own, entirely outside the lock that is supposed to protect it.
    *
    * Without this registration, the NEXT acquirer of this project's lock (a new compile, a copy-state clone, a remote-cache pull/push) would see the lock as
    * free the instant the cancelled request's `Resource` releases it, and could read or write `outputDir` concurrently with the straggler — a classes directory
    * being cloned or hashed mid-write by a thread the lock has no idea still exists. [[LockFiles.acquireLock]] checks this registry on every attempt and treats
    * a live registered writer exactly like ordinary lock contention: retry with the same backoff, eventually the same [[LockTimeoutException]] (with
    * `abandonedWriterStillRunning = true`) if it's still alive past the caller's own timeout. This only ever delays the NEXT acquirer, never the cancelled
    * request itself — cancellation stays responsive.
    *
    * The caller must deregister the same thread (via [[deregisterAbandonedWriter]]) once it actually finishes, in a `finally` that runs on every exit path, not
    * just the abandoned one — registering only matters for the window it's actually true.
    */
  def registerAbandonedWriter(outputDir: Path, thread: Thread): Unit = LockFiles.registerAbandonedWriter(outputDir, thread)

  /** Deregister a thread registered via [[registerAbandonedWriter]]. A no-op if it was never registered (the common case: most compiles finish normally and
    * never call [[registerAbandonedWriter]] at all) — see that method's doc comment on why callers deregister unconditionally.
    */
  def deregisterAbandonedWriter(outputDir: Path, thread: Thread): Unit = LockFiles.deregisterAbandonedWriter(outputDir, thread)

  /** Release every lock held by this JVM.
    *
    * DAEMON SHUTDOWN ONLY. This state is global to the process, shared by every BSP connection, so calling it from a per-connection finalizer would rip
    * exclusive locks out from under compiles still running on other connections — they would carry on writing to a directory they no longer own. Normal release
    * happens through the `Resource` returned by `acquire`, which runs on fiber cancellation too.
    */
  def releaseAllOnDaemonShutdown(): IO[Unit] = LockFiles.releaseAllOnDaemonShutdown()
}

/** One lock per `(workspace, consumer)` pair, covering a consumer project's generated sourcegen output (`generated-sources/` and `generated-resources/`, which
  * share one parent directory, `BuildPaths.crossProjectDir`, and are SHARED across build variants — see `BuildPaths`). Held by the sourcegen fork, Exclusive,
  * for its whole run (including failure cleanup); held Shared by a consumer's compile while it reads that output.
  *
  * Not wired into any caller yet — a follow-up PR (sourcegen staleness rework) takes this lock around the fork's run and the consumer's read of generated
  * output. Defined now so that PR, and `bleep-core`'s `ProjectLock` move, land on the same shared locking primitive (`LockFiles`) instead of each inventing
  * their own bookkeeping.
  */
object SourcegenLock {

  /** @param buildPaths
    *   The workspace whose generated output is being locked.
    * @param consumer
    *   The project the generated output belongs to.
    * @param mode
    *   Exclusive while the sourcegen fork writes; Shared while a consumer's compile reads.
    * @param timeout
    *   Maximum time to wait for lock acquisition.
    * @param onContention
    *   Called once on the first failed lock attempt (before retrying).
    * @param operation
    *   Short description of what this acquisition is for (e.g. `"sourcegen run"`, `"compile read"`) — recorded in the holder sidecar, same as
    *   [[ProjectLock.acquire]].
    */
  def acquire(
      buildPaths: BuildPaths,
      consumer: CrossProjectName,
      mode: ProjectLock.LockMode,
      timeout: scala.concurrent.duration.FiniteDuration,
      onContention: () => Unit,
      operation: String
  ): Resource[IO, Boolean] = {
    val outputDir = buildPaths.crossProjectDir(consumer)
    val lockFile = outputDir.resolve(".bleep-sourcegen-lock")
    LockFiles.acquire(lockFile, outputDir, s"sourcegen output of ${consumer.value}", mode, timeout, onContention, operation)
  }
}

/** Shared engine backing both [[ProjectLock]] and [[SourcegenLock]]: within-JVM refcounted bookkeeping plus a cross-process NIO `FileLock`, keyed by lock file
  * path (not by project — see the keying note on [[states]]). Not a public API of its own; both locks above are thin, differently-keyed wrappers around this.
  */
private[bleep] object LockFiles {

  /** Per-lock-file state. Mutated only under `getLock(lockFile).lock()`. */
  private final class LockFileState {
    // Within-JVM count of shared holders. When > 0, `sharedFileLock` must be defined.
    var sharedHolderCount: Int = 0
    var sharedFileLock: Option[LockInfo] = None
    var exclusiveLock: Option[LockInfo] = None
  }

  /** Keyed by lock file path, NOT by project name.
    *
    * The cross-process lock lives at `<targetDir>/.bleep-lock` (or, for `SourcegenLock`, `<crossProjectDir>/.bleep-sourcegen-lock`), which encodes workspace,
    * build variant and project. Keying the within-JVM bookkeeping by project name alone would make a `normal`-variant and a `bsp`-variant compile of the same
    * project contend on one state even though they write disjoint directories and take disjoint file locks — the loser then retried until the timeout. Since
    * each project has exactly one lock file path per lock kind, the path is a faithful 1:1 key for (workspace, variant, project).
    */
  private val states = new ConcurrentHashMap[Path, LockFileState]()

  /** Per-lock-file fair lock. Fairness (FIFO) prevents an exclusive waiter from being starved by a continuous stream of shared acquirers — under sustained IDE
    * compile bursts mixed with `bleep test` runs, a plain JVM-monitor model gave no ordering guarantees and could leave an exclusive wait queued for the full
    * timeout.
    */
  private val locks = new ConcurrentHashMap[Path, ReentrantLock]()

  def lockFileFor(outputDir: Path): Path =
    outputDir.getParent.resolve(".bleep-lock")

  private def getLock(lockFile: Path): ReentrantLock =
    locks.computeIfAbsent(lockFile, _ => new ReentrantLock( /* fair = */ true))

  private def getState(lockFile: Path): LockFileState =
    states.computeIfAbsent(lockFile, _ => new LockFileState)

  /** pid, what operation is holding the lock, and when that operation started — written to a sidecar file next to the lock file (`<lockFile>.holder`) by
    * whichever acquisition actually takes the OS-level lock, and read back, best-effort, by a timing-out waiter so it can name the holder instead of just the
    * project. Deleted when that OS-level lock is released. Best-effort because it is diagnostic only: losing a race to read it (the holder released between the
    * timeout firing and the read) is a normal, not exceptional, outcome — handled by returning `None`, not by throwing. A holder file that exists but fails to
    * *parse* is NOT treated as "no holder": that would hide a real bug (something wrote a corrupt sidecar) behind the same `None` that legitimately means
    * "nobody's written one" — see `readHolder`.
    */
  final case class Holder(pid: Long, operation: String, startedAtMillis: Long)

  private def holderFileFor(lockFile: Path): Path =
    lockFile.resolveSibling(lockFile.getFileName.toString + ".holder")

  private def writeHolder(lockFile: Path, operation: String): Unit = {
    val pid = ProcessHandle.current().pid()
    val content = s"pid=$pid\noperation=$operation\nstartedAtMillis=${System.currentTimeMillis()}\n"
    Files.writeString(holderFileFor(lockFile), content): Unit
  }

  /** Best-effort read of a holder sidecar. A missing file (never written, or already deleted by the holder's own release) is a legitimate state, narrowly
    * caught and reported as `None` — same one-catch-on-`NoSuchFileException` shape used elsewhere for "this file may legitimately not exist". Any other failure
    * (including a malformed sidecar) propagates: that is not "no holder", it is a bug in whoever wrote it.
    */
  private def readHolder(lockFile: Path): Option[Holder] =
    try {
      val fields = Files
        .readAllLines(holderFileFor(lockFile))
        .iterator()
        .asScala
        .map { line =>
          val idx = line.indexOf('=')
          line.substring(0, idx) -> line.substring(idx + 1)
        }
        .toMap
      Some(Holder(pid = fields("pid").toLong, operation = fields("operation"), startedAtMillis = fields("startedAtMillis").toLong))
    } catch { case _: java.nio.file.NoSuchFileException => None }

  def timeoutMessage(
      subject: String,
      timeout: scala.concurrent.duration.FiniteDuration,
      holder: Option[Holder],
      abandonedWriterStillRunning: Boolean
  ): String = {
    val base = s"Timeout acquiring lock for $subject after $timeout"
    holder match {
      case Some(h) =>
        val heldForMs = System.currentTimeMillis() - h.startedAtMillis
        s"$base (held by pid ${h.pid}, operation '${h.operation}', started ${heldForMs}ms ago)"
      case None if abandonedWriterStillRunning =>
        s"$base (no cross-process lock holder, but an earlier cancelled compile's abandoned thread is still writing to this project's output and has not " +
          "finished — see the server log for an 'abandoned threads' warning)"
      case None =>
        s"$base (holder unknown: no holder record on disk)"
    }
  }

  /** Per-`outputDir` registry of abandoned writer threads — see [[ProjectLock.registerAbandonedWriter]]. */
  private val abandonedWriters = new ConcurrentHashMap[Path, java.util.Set[Thread]]()

  def registerAbandonedWriter(outputDir: Path, thread: Thread): Unit =
    abandonedWriters.computeIfAbsent(outputDir, _ => ConcurrentHashMap.newKeySet[Thread]()).add(thread): Unit

  def deregisterAbandonedWriter(outputDir: Path, thread: Thread): Unit =
    Option(abandonedWriters.get(outputDir)).foreach(_.remove(thread): Unit)

  private def hasLiveAbandonedWriter(outputDir: Path): Boolean = {
    val threads = abandonedWriters.get(outputDir)
    threads != null && threads.asScala.exists(_.isAlive)
  }

  def acquire(
      lockFile: Path,
      outputDir: Path,
      subject: String,
      mode: ProjectLock.LockMode,
      timeout: scala.concurrent.duration.FiniteDuration,
      onContention: () => Unit,
      operation: String
  ): Resource[IO, Boolean] =
    Resource.make(acquireLock(lockFile, outputDir, subject, mode, timeout, onContention, operation))(_ => releaseLock(lockFile, mode))

  private def acquireLock(
      lockFile: Path,
      outputDir: Path,
      subject: String,
      mode: ProjectLock.LockMode,
      timeout: scala.concurrent.duration.FiniteDuration,
      onContention: () => Unit,
      operation: String
  ): IO[Boolean] = {
    val retryDelay = scala.concurrent.duration.Duration(50, scala.concurrent.duration.MILLISECONDS)
    val maxAttempts = (timeout.toMillis / retryDelay.toMillis).toInt.max(1)

    def attempt(remaining: Int, notified: Boolean): IO[Boolean] =
      IO.blocking {
        // Create the output dir OUTSIDE the per-project lock. mkdir is idempotent + safe to call
        // from many threads concurrently; doing it under the lock just serializes a stat syscall
        // that has no contention by itself.
        //
        // JDK's createDirectories has a known TOCTOU race when parallel threads create overlapping
        // trees — the internal symlink check uses NOFOLLOW_LINKS and can fail when the final
        // component is a symlink-to-directory created by another thread.
        try Files.createDirectories(outputDir)
        catch {
          case _: java.nio.file.FileAlreadyExistsException if Files.isDirectory(outputDir) => ()
        }

        // A thread registered via registerAbandonedWriter is still writing into outputDir, outside any lock this JVM is tracking — treat exactly like
        // ordinary cross-process contention (same retry/backoff/eventual timeout below) rather than granting a lock a straggling writer could still race.
        if (hasLiveAbandonedWriter(outputDir)) throw new LockNotAcquiredException(subject)

        val lock = getLock(lockFile)
        val state = getState(lockFile)
        lock.lock()
        try {
          mode match {
            case ProjectLock.LockMode.Shared =>
              if (state.exclusiveLock.isDefined) throw new LockNotAcquiredException(subject)
              state.sharedFileLock match {
                case Some(_) =>
                  // Already holding the within-JVM shared file lock. Bump refcount.
                  state.sharedHolderCount += 1
                case None =>
                  // First shared holder in this JVM. Open channel + acquire shared file lock.
                  val raf = new RandomAccessFile(lockFile.toFile, "rw")
                  var owned = false
                  try {
                    val channel = raf.getChannel
                    val fileLock = channel.tryLock(0L, java.lang.Long.MAX_VALUE, /* shared = */ true)
                    if (fileLock != null) {
                      state.sharedFileLock = Some(LockInfo(raf, channel, fileLock))
                      state.sharedHolderCount = 1
                      owned = true
                      writeHolder(lockFile, operation)
                    } else {
                      throw new LockNotAcquiredException(subject)
                    }
                  } catch {
                    case _: OverlappingFileLockException =>
                      throw new LockNotAcquiredException(subject)
                  } finally
                    if (!owned) {
                      try raf.close()
                      catch { case _: Exception => () }
                    }
              }

            case ProjectLock.LockMode.Exclusive =>
              if (state.exclusiveLock.isDefined || state.sharedFileLock.isDefined) {
                throw new LockNotAcquiredException(subject)
              }
              val raf = new RandomAccessFile(lockFile.toFile, "rw")
              var owned = false
              try {
                val channel = raf.getChannel
                val fileLock = channel.tryLock()
                if (fileLock != null) {
                  state.exclusiveLock = Some(LockInfo(raf, channel, fileLock))
                  owned = true
                  writeHolder(lockFile, operation)
                } else {
                  throw new LockNotAcquiredException(subject)
                }
              } catch {
                case _: OverlappingFileLockException =>
                  throw new LockNotAcquiredException(subject)
              } finally
                if (!owned) {
                  try raf.close()
                  catch { case _: Exception => () }
                }
          }
          notified
        } finally lock.unlock()
      }.handleErrorWith {
        case _: LockNotAcquiredException if remaining > 1 =>
          IO(if (!notified) onContention()) >>
            IO.sleep(retryDelay) >> attempt(remaining - 1, true)
        case _: LockNotAcquiredException =>
          IO.blocking((readHolder(lockFile), hasLiveAbandonedWriter(outputDir))).flatMap { case (holder, stillAbandoned) =>
            IO.raiseError(new ProjectLock.LockTimeoutException(subject, timeout, holder, stillAbandoned))
          }
        case e: java.io.IOException if remaining > 1 && isWindowsSharingViolation(e) =>
          // On Windows, antivirus scanners and indexing services can briefly hold exclusive handles
          // on newly-created files. Retry the same way as for lock contention.
          IO.sleep(retryDelay) >> attempt(remaining - 1, notified)
        case e: java.io.IOException if isWindowsSharingViolation(e) =>
          IO.blocking(readHolder(lockFile)).flatMap(holder => IO.raiseError(new ProjectLock.LockTimeoutException(subject, timeout, holder, false)))
        case e =>
          IO.raiseError(e)
      }

    attempt(maxAttempts, false)
  }

  private def releaseLock(lockFile: Path, mode: ProjectLock.LockMode): IO[Unit] =
    IO.blocking {
      val state = states.get(lockFile)
      if (state != null) {
        val lock = getLock(lockFile)
        // Snapshot the LockInfo that needs closing under the lock; do the actual file-handle
        // closure outside the lock. Closing a FileChannel under load can trip slow paths
        // (Windows file system filters, NFS) we don't want to hold the per-project lock for.
        var toClose: Option[LockInfo] = None
        lock.lock()
        try
          mode match {
            case ProjectLock.LockMode.Shared =>
              state.sharedHolderCount -= 1
              if (state.sharedHolderCount <= 0) {
                toClose = state.sharedFileLock
                state.sharedFileLock = None
                state.sharedHolderCount = 0
              }
            case ProjectLock.LockMode.Exclusive =>
              toClose = state.exclusiveLock
              state.exclusiveLock = None
          }
        finally lock.unlock()
        toClose.foreach { info =>
          Files.deleteIfExists(holderFileFor(lockFile)): Unit
          closeQuietly(info)
        }
      }
    }

  private def closeQuietly(info: LockInfo): Unit = {
    try info.fileLock.release()
    catch { case _: Exception => () }
    try info.channel.close()
    catch { case _: Exception => () }
    try info.raf.close()
    catch { case _: Exception => () }
  }

  /** Tracks an open file lock plus the resources backing it. */
  private case class LockInfo(raf: RandomAccessFile, channel: FileChannel, fileLock: FileLock)

  /** Check if an IOException is a Windows sharing violation (ERROR_SHARING_VIOLATION).
    *
    * This occurs when antivirus scanners, Windows Search, or backup tools briefly hold exclusive handles on files. The error message is "The process cannot
    * access the file because it is being used by another process".
    */
  private def isWindowsSharingViolation(e: java.io.IOException): Boolean =
    e.getMessage != null && e.getMessage.contains("being used by another process")

  /** Exception when lock couldn't be acquired (internal, triggers retry) */
  private class LockNotAcquiredException(subject: String) extends Exception(s"Could not acquire lock for $subject")

  def releaseAllOnDaemonShutdown(): IO[Unit] =
    IO.blocking {
      states.keys().asScala.toList.foreach { lockFile =>
        Option(states.remove(lockFile)).foreach { state =>
          Files.deleteIfExists(holderFileFor(lockFile)): Unit
          state.sharedFileLock.foreach(closeQuietly)
          state.exclusiveLock.foreach(closeQuietly)
        }
      }
    }
}
