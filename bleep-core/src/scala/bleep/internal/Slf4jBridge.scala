package bleep
package internal

import ryddig.{Logger, TypedLogger}

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}

/** Where SLF4J log calls from libraries go: plexus-archiver while coursier unpacks an archive, and anything else that logs through SLF4J.
  *
  * This is process-global state, and that is SLF4J's design rather than ours: a library asks `LoggerFactory` for a logger by name, with no way for us to pass
  * one in. `java.util.logging` is the same, and [[bleepLoggers.installLoggingBridges]] installs both bridges together.
  *
  * The provider that reads this lives in bleep-cli (`BleepSlf4jServiceProvider`). bleep-core is also a library that build scripts depend on, and it must not
  * claim SLF4J for them.
  */
object Slf4jBridge {
  private val target = new AtomicReference[Option[Logger]](None)
  private val warnedOnce = new AtomicBoolean(false)

  /** Send SLF4J to `logger` from now on, replacing whatever was installed before. */
  def install(logger: Logger): Unit =
    target.set(Some(logger))

  /** The installed logger, or a safe no-op fallback if nothing is installed — not just in theory: real, parallel `IntegrationTestHarness`-based tests each call
    * `install` independently, sharing this one process-global target by design (see that call site's own doc comment — "lands in whichever test installed
    * last," because a stray third-party log line's destination genuinely doesn't matter there). That design already accepts imprecision about WHERE such a line
    * lands; it never meant to let logging itself crash the operation that triggered it. It used to: several integration tests running in parallel, each
    * independently extracting the same archive via plexus-archiver (which logs through SLF4J mid-extraction), could race the gap between one test's `install`
    * and another's, landing on `None` and throwing — reproduced locally, not just in CI, and only when the archive wasn't already cache-warm (a warm cache
    * never reaches the logging call that races at all, which is why this looked like an unrelated flake for a long time).
    *
    * Falls back to [[TypedLogger.DevNull]] — thread-safe by construction, since it does nothing — with a one-time stderr warning so the one case this check
    * used to exist to catch (a real startup path that genuinely never calls [[bleepLoggers.installLoggingBridges]]) is still visible, just not fatal.
    */
  def installed: Logger =
    target.get() match {
      case Some(logger) => logger
      case None         =>
        if (warnedOnce.compareAndSet(false, true))
          System.err.println(
            "[bleep] warning: a library logged through SLF4J before any logger was installed (bleepLoggers.installLoggingBridges / Slf4jBridge.install). " +
              "Discarding that log line rather than crashing; if this isn't test parallelism racing its own setup, a startup path is missing that call."
          )
        TypedLogger.DevNull
    }
}
