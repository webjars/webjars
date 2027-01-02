package webjars

import webjars.utils.*
import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.redis.RedisError
import zio.test.*

object FailureLogSpec extends ZIOSpecDefault:

  private def levels(failures: Throwable*): Set[LogLevel] = failures.map(FailureLog.level).toSet

  def spec = suite("failure logging")(
    test("trouble elsewhere that passes by itself is a WARN"):
      assertTrue(levels(
        ServerError("busy", 503),
        ServerError("slow down", 429),
        ServerError("API rate limit exceeded", 403),
        RedisError.IOError(java.io.IOException("Connection reset")),
        java.net.ConnectException("refused"),
        java.util.concurrent.TimeoutException("slow"),
        IllegalStateException("Sonatype request failed BadGateway(502) : oops"),
      ) == Set(LogLevel.Warning))
    ,
    test("a problem with the requested package is a WARN"):
      assertTrue(levels(
        ServerError("no such package", 404),
        LicenseNotFoundException("no license"),
        NoValidLicenses(),
        MissingMetadataException("{}", Seq("name")),
        Exception("The Classic WebJar nope does not support this"),
      ) == Set(LogLevel.Warning))
    ,
    test("a refused key, an unreadable answer and an unexpected exception are an ERROR"):
      assertTrue(levels(
        ServerError("Bad credentials", 401),
        ServerError("Forbidden", 403),
        UnauthorizedError("no token"),
        IllegalStateException("Sonatype request failed Unauthorized(401) : no"),
        RuntimeException("Could not parse the file list"),
        NullPointerException("bug"),
        java.io.IOException("No space left on device"),
      ) == Set(LogLevel.Error))
    ,
    test("a defect is an ERROR whatever its type, an interruption nothing"):
      for
        _    <- FailureLog.log("died", Cause.die(ServerError("busy", 503)))
        _    <- FailureLog.log("interrupted", Cause.interrupt(FiberId.None))
        logs <- ZTestLogger.logOutput
      yield assertTrue(logs.map(e => e.message() -> e.logLevel) == Chunk("died" -> LogLevel.Error))
    ,
    test("a route's defect is one ERROR with its cause and the request id"):
      val defect = NullPointerException("bug")
      val routes = Logging.withRequestId(Routes(Method.GET / "boom" -> handler(ZIO.die(defect).as(Response.ok))) @@ Middleware.requestLogging())
      for
        response <- routes.runZIO(Request.get(URL(Path.root / "boom")).addHeader("X-Request-ID", "req-1"))
        errors   <- ZTestLogger.logOutput.map(_.filter(_.logLevel >= LogLevel.Error))
      yield assertTrue(
        response.status == Status.InternalServerError,
        errors.size == 1,
        errors.forall(_.cause.dieOption.contains(defect)),
        errors.forall(_.annotations.get("request_id").contains("req-1")),
      )
    ,
    test("a log line is one JSON object with level, message, cause and annotations"):
      val line = Logging.format.toJsonLogger(Trace.empty, FiberId.None, LogLevel.Error, () => "it \"broke\"\ntwice",
        Cause.die(NullPointerException("bug")), FiberRefs.empty, Nil, Map("request_id" -> "req-1"))
      val fields = line.fromJson[Json.Obj].toOption.fold(Map.empty[String, Json])(_.toMap)
      assertTrue(
        !line.contains("\n"),
        fields.get("level").contains(Json.Str("ERROR")),
        fields.get("message").contains(Json.Str("it \"broke\"\ntwice")),
        fields.get("cause").exists(_.toString.contains("NullPointerException: bug")),
        fields.get("request_id").contains(Json.Str("req-1")),
      )
    ,
    test("starting without a working Redis is FATAL, and doesn't show the password"):
      for
        // This server has no password, so it refuses ours.
        redis <- ZIO.acquireRelease(ZIO.attemptBlocking(TestInfrastructure.valkeyContainer()))(c => ZIO.attemptBlocking(c.stop()).orDie)
        _    <- TestSystem.putEnv("REDIS_URL", s"redis://:s3cret@${redis.host}:${redis.mappedPort(6379)}")
        _    <- Valkey.live.build
        logs <- ZTestLogger.logOutput
        fatal = logs.filter(_.logLevel == LogLevel.Fatal)
      yield assertTrue(fatal.size == 1, !logs.exists(e => (e.message() + e.cause.prettyPrint).contains("s3cret")))
    ,
    test("a malformed REDIS_URL doesn't show the password either"):
      for
        _    <- TestSystem.putEnv("REDIS_URL", "redis://:s3 cret@host")
        exit <- Valkey.live.build.exit
      yield assertTrue(exit.causeOption.exists(!_.prettyPrint.contains("s3 cret")))
    ,
  ).provide(Scope.default) @@ TestAspect.withLiveClock @@ TestAspect.timeout(1.minute)
