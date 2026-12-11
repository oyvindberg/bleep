package bleep
package internal

import org.slf4j.event.Level
import org.slf4j.helpers.{BasicMDCAdapter, BasicMarkerFactory, LegacyAbstractLogger, MessageFormatter}
import org.slf4j.spi.{MDCAdapter, SLF4JServiceProvider}
import org.slf4j.{ILoggerFactory, IMarkerFactory, Marker}
import ryddig.{LogLevel, Logger, Metadata}
import sourcecode.{Enclosing, File, Line}

import java.time.Instant
import scala.math.Ordering.Implicits.infixOrderingOps

/** SLF4J provider that logs through whichever ryddig logger [[Slf4jBridge]] holds. Registered in `META-INF/services/org.slf4j.spi.SLF4JServiceProvider`.
  *
  * Vendored instead of ryddig-slf4j2 0.0.6, which takes its logger from a public `var`, and formats SLF4J's `{}` placeholders with `String.formatted`, so every
  * parameterised message lost its arguments.
  */
class BleepSlf4jServiceProvider extends SLF4JServiceProvider {
  private val loggerFactory: ILoggerFactory = name => new BleepSlf4jLogger(name, () => Slf4jBridge.installed)
  private val markerFactory: IMarkerFactory = new BasicMarkerFactory
  private val mdcAdapter: MDCAdapter = new BasicMDCAdapter

  override def getLoggerFactory: ILoggerFactory = loggerFactory
  override def getMarkerFactory: IMarkerFactory = markerFactory
  override def getMDCAdapter: MDCAdapter = mdcAdapter
  override def getRequestedApiVersion: String = "2.0.99"
  override def initialize(): Unit = ()
}

/** Libraries ask for their loggers early, often in static initialisers, so `target` is asked per call. That way a logger handed out before
  * [[Slf4jBridge.install]] still follows the latest install, e.g. into the file-only logger in TUI mode.
  *
  * `target()` returning a non-empty [[Logger]] doesn't guarantee that logger's underlying resource is still open: parallel `IntegrationTestHarness`-based tests
  * each call [[Slf4jBridge.install]] independently and share this one process-global target by design, so a logger installed by a test that has since finished
  * (and closed its own file writer) can still be the one a DIFFERENT, still-running test's background work (e.g. plexus-archiver, logging mid-extraction) reads
  * back. [[Slf4jBridge.installed]] only guards the case where nothing is installed at all; it cannot guard this one, since there's no way to know a logger's
  * resource is closed without trying to use it. Every actual use below is wrapped accordingly: a library's own logging must never be allowed to crash the
  * operation that triggered it, the same principle [[Slf4jBridge.installed]]'s own fallback exists for.
  */
final class BleepSlf4jLogger(loggerName: String, target: () => Logger) extends LegacyAbstractLogger {
  name = loggerName

  private def enabled(level: LogLevel): Boolean =
    try target().minLogLevel <= level
    catch { case e: Exception => BleepSlf4jLogger.warnOnceLoggingFailed(e); false }

  override def isTraceEnabled: Boolean = enabled(LogLevel.debug)
  override def isDebugEnabled: Boolean = enabled(LogLevel.debug)
  override def isInfoEnabled: Boolean = enabled(LogLevel.info)
  override def isWarnEnabled: Boolean = enabled(LogLevel.warn)
  override def isErrorEnabled: Boolean = enabled(LogLevel.error)

  override protected def getFullyQualifiedCallerName: String = null

  override protected def handleNormalizedLoggingCall(
      level: Level,
      marker: Marker,
      messagePattern: String,
      arguments: Array[AnyRef],
      throwable: Throwable
  ): Unit =
    try {
      val logLevel = level match {
        case Level.ERROR => LogLevel.error
        case Level.WARN  => LogLevel.warn
        case Level.INFO  => LogLevel.info
        case Level.DEBUG => LogLevel.debug
        case Level.TRACE => LogLevel.debug
      }
      val logger = target()
      val withMarker = if (marker == null) logger else logger.withContext("marker", marker.getName)
      val message = MessageFormatter.basicArrayFormat(messagePattern, arguments)
      val metadata = new Metadata(Instant.now, logLevel, Line(-1), File(loggerName), Enclosing("slf4j"))
      withMarker(message, Option(throwable), metadata)
    } catch { case e: Exception => BleepSlf4jLogger.warnOnceLoggingFailed(e) }
}

object BleepSlf4jLogger {
  private val warnedOnce = new java.util.concurrent.atomic.AtomicBoolean(false)

  /** One warning for the lifetime of this logger instance's class, not per call: the failure this guards (see the class doc comment) is expected to recur at
    * the same rate logging itself does, and spamming stderr for every discarded line would be worse than the problem it's protecting against.
    */
  private def warnOnceLoggingFailed(e: Exception): Unit =
    if (warnedOnce.compareAndSet(false, true))
      System.err.println(
        s"[bleep] warning: a library's SLF4J log line failed to write and was discarded (${e.getClass.getSimpleName}: ${e.getMessage}). " +
          "Expected if this races a finished test's closed logger under parallel test execution; a persistent recurrence outside that means the installed logger itself is broken."
      )
}
