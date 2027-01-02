package webjars.utils

import com.jamesward.zio_mavencentral.MavenCentral
import io.netty.channel.ChannelException
import io.netty.handler.codec.PrematureChannelClosureException
import zio.*
import zio.redis.RedisError

import java.io.{FileNotFoundException, IOException}
import java.nio.file.FileSystemException
import java.util.concurrent.TimeoutException
import java.util.zip.ZipException

/**
 * Picks the level a failure is logged at. heroku-ops alerts on `ERROR` lines,
 * so those are the ones that need a person: defects, a refused key, an answer
 * we can't read. Trouble elsewhere that passes by itself, and problems with
 * the package a user asked for, are a `WARN`.
 *
 * Only the log level: what a deploy's user sees, and whether an issue is
 * filed, is [[DeployFailure.classify]].
 */
object FailureLog:

  /** Rate limits, 5xx, timeouts and lost connections, including Redis's. */
  def isTransient(t: Throwable): Boolean = t match
    case ServerError(message, 403)                                         => message.toLowerCase(java.util.Locale.ROOT).contains("rate limit") // GitHub
    case ServerError(_, status)                                            => status == 429 || status >= 500
    case _: MavenCentral.TemporaryServerError                              => true
    case RedisError.IOError(_)                                             => true
    case _: FileNotFoundException | _: FileSystemException | _: ZipException => false
    // The rest of java.io is the network, except for a full disk, which has no type of its own.
    case e: IOException                                                    => !Option(e.getMessage).exists(_.contains("No space left"))
    case _: TimeoutException | _: ChannelException | _: PrematureChannelClosureException => true
    // zio-mavencentral reports these two as plain exceptions.
    case e: IllegalStateException                                          => Option(e.getMessage).exists(_.matches("(?s)Sonatype request failed \\D*(429|5\\d\\d)\\b.*"))
    case e: RuntimeException                                               => Option(e.getMessage).exists(_.startsWith("Timed out waiting for deployment"))
    case _                                                                 => false

  def level(t: Throwable): LogLevel =
    if isTransient(t) then LogLevel.Warning
    else t match
      // The package's own metadata; the deploy-failure tracker files an issue for it.
      case _: LicenseNotFoundException | _: NoValidLicenses | _: MissingMetadataException => LogLevel.Warning
      case _: NpmSecurityPlaceholder | _: MissingSourceRepository | _: WebJarCreator.ArchiveScanLimitExceeded => LogLevel.Warning
      case ServerError(_, 401 | 403)                                       => LogLevel.Error
      case _: ServerError                                                  => LogLevel.Warning
      // "Already deployed", unless Sonatype refused us.
      case e: IllegalStateException if !Option(e.getMessage).exists(_.startsWith("Sonatype request failed")) => LogLevel.Warning
      // Bad input: an exclude pattern, a URL.
      case _: IllegalArgumentException                                     => LogLevel.Warning
      // A plain `Exception` is this app saying what is wrong with a package, version or git URL it was asked for.
      case e if e.getClass == classOf[Exception]                           => LogLevel.Warning
      case _                                                               => LogLevel.Error

  /** Logs `cause` once; a defect is always an `ERROR`, and an interruption isn't logged. */
  def log(message: String, cause: Cause[Throwable]): UIO[Unit] =
    if cause.isInterruptedOnly then ZIO.unit
    else if cause.defects.isEmpty && cause.failures.forall(level(_) == LogLevel.Warning) then ZIO.logWarningCause(message, cause)
    else ZIO.logErrorCause(message, cause)
