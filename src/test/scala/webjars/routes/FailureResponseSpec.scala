package webjars.routes

import webjars.utils.ServerError
import zio.*
import zio.http.*
import zio.test.*

object FailureResponseSpec extends ZIOSpecDefault:

  private val problems = ZTestLogger.logOutput.map(_.filter(_.logLevel >= LogLevel.Warning).map(_.logLevel))

  def spec = suite("failed requests")(
    test("/versions: an unknown package is a 404 and logs nothing"):
      for
        response <- AppRoutes.versionsFailure("npm:nope", Cause.fail(ServerError("not found", 404)))
        logged   <- problems
      yield assertTrue(response.status == Status.NotFound, logged.isEmpty)
    ,
    test("an upstream outage is a 503 and a WARN"):
      for
        versions  <- AppRoutes.versionsFailure("npm:jquery", Cause.fail(ServerError("busy", 502)))
        listFiles <- AppRoutes.failureStatus("/listfiles failed", Cause.fail(java.util.concurrent.TimeoutException("slow")))
        logged    <- problems
      yield assertTrue(versions.status == Status.ServiceUnavailable, listFiles == Status.ServiceUnavailable, logged == Chunk(LogLevel.Warning, LogLevel.Warning))
    ,
    test("an unreadable answer or a defect is a 500 and an ERROR"):
      for
        versions  <- AppRoutes.versionsFailure("npm:jquery", Cause.die(NullPointerException("bug")))
        listFiles <- AppRoutes.failureStatus("/listfiles failed", Cause.fail(RuntimeException("Could not parse the file list")))
        logged    <- problems
      yield assertTrue(versions.status == Status.InternalServerError, listFiles == Status.InternalServerError, logged == Chunk(LogLevel.Error, LogLevel.Error))
    ,
  )
