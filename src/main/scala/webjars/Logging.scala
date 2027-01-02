package webjars

import zio.*
import zio.http.*
import zio.logging.*
import zio.logging.slf4j.bridge.Slf4jBridge

/**
 * Shared logger bootstrap for [[Main]], the one-off mains and the test app:
 * one JSON object per log line (a cause included), on stdout, which Heroku
 * collects and heroku-ops reads.
 *
 * The SLF4J v2 bridge ([[Slf4jBridge]]) routes all SLF4J logging from
 * third-party libraries (testcontainers, netty, redis, …) into ZIO logging.
 * It is the only SLF4J provider on the classpath — there is no
 * `slf4j-simple` binding — so there is no "Failed to load StaticLoggerBinder
 * / NOP logger" warning and no risk of circular logging.
 */
object Logging:

  /**
   * Like `LogFormat.default`, except that the cause is only there when there
   * is one, and the annotations (the request log's method, URL, status and
   * User-Agent, the guard's `client_ip`, `request_id`) are fields of their
   * own. `quoted` keeps an empty message from leaving broken JSON.
   */
  val format: LogFormat =
    import LogFormat.*
    label("timestamp", timestamp) |-|
      label("level", level) |-|
      label("thread", fiberId) |-|
      label("message", quoted(line)) +
      (space + label("cause", cause)).filter(LogFilter.causeNonEmpty) +
      annotations

  val bootstrap: ZLayer[Any, Nothing, Unit] =
    Runtime.removeDefaultLoggers >>>
      consoleJsonLogger(ConsoleLoggerConfig(format, LogFilter.LogLevelByNameConfig.default)) >+>
      Slf4jBridge.initialize

  /**
   * Puts the router's `X-Request-ID` on every line of a request. A route's
   * defect is logged here, by `sandbox`, so that its line has it too; the
   * server then finds a plain 500 and doesn't log it again.
   */
  def withRequestId[Env](routes: Routes[Env, Response]): Routes[Env, Response] =
    routes.transform: handler =>
      Handler.scoped[Env]:
        Handler.fromFunctionZIO[Request]: request =>
          val response = handler.sandbox.apply(request)
          request.headers.get("X-Request-ID").fold(response)(ZIO.logAnnotate("request_id", _)(response))
