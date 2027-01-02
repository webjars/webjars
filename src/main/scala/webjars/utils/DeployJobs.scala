package webjars.utils

import com.jamesward.zio_mavencentral.MavenCentral.MavenCentralRepo
import zio.*
import zio.direct.*
import zio.http.Client
import zio.redis.Redis
import zio.stream.ZStream

trait DeployJobs[Env]:
  /** Start or join an in-process deployment job. Every subscriber sees the
   *  full message stream from the beginning, even if they attach after the
   *  job is already running. Concurrent requests for the same
   *  (deployable, nameOrUrlish, upstreamVersion) — including transitive
   *  dependencies of other in-flight jobs — share a single deploy. */
  def deploy(deployable: Deployable, nameOrUrlish: String, upstreamVersion: String, deployDependencies: Boolean = true): ZStream[Client & Redis & MavenCentralRepo & Env, Nothing, String]

object DeployJobs:

  private case class Key(deployableName: String, nameOrUrlish: String, upstreamVersion: String)

  private case class Job(
    log: Ref[Chunk[String]],
    subs: Ref[Set[Queue[Option[String]]]],
    lock: Semaphore,
    done: Promise[Nothing, Unit],
  )

  private object Job:
    val make: UIO[Job] =
      defer:
        val log = Ref.make(Chunk.empty[String]).run
        val subs = Ref.make(Set.empty[Queue[Option[String]]]).run
        val lock = Semaphore.make(1).run
        val done = Promise.make[Nothing, Unit].run
        Job(log, subs, lock, done)

  // Job entries are evicted this long after completion so quick reconnects
  // see the full transcript but the map doesn't grow unboundedly.
  private val completedJobTtl: Duration = 5.minutes

  // Cap on how long we'll wait for the GitHub-issue tracker to file/close
  // before giving up. A slow GitHub response must NOT drag out the SSE
  // stream the user is watching.
  private val trackerTimeout: Duration = 10.seconds

  def live[Env : Tag]: ZLayer[DeployWebJar[Env] & DeployFailureTracker, Nothing, DeployJobs[Env]] =
    ZLayer.fromZIO:
      defer:
        val deployWebJar = ZIO.service[DeployWebJar[Env]].run
        val tracker      = ZIO.service[DeployFailureTracker].run
        val jobs         = Ref.Synchronized.make(Map.empty[Key, Job]).run
        DeployJobsLive[Env](deployWebJar, tracker, jobs)

  private case class DeployJobsLive[Env](
    deployWebJar: DeployWebJar[Env],
    tracker: DeployFailureTracker,
    jobs: Ref.Synchronized[Map[Key, Job]],
  ) extends DeployJobs[Env]:

    def deploy(deployable: Deployable, nameOrUrlish: String, upstreamVersion: String, deployDependencies: Boolean = true): ZStream[Client & Redis & MavenCentralRepo & Env, Nothing, String] =
      val key = Key(deployable.name, nameOrUrlish, upstreamVersion)
      ZStream.unwrap:
        defer:
          val (job, isNew) = jobs.modifyZIO { current =>
            current.get(key) match
              case Some(existing) => ZIO.succeed(((existing, false), current))
              case None           => Job.make.map(j => ((j, true), current + (key -> j)))
          }.run

          if isNew then
            runProducer(deployable, nameOrUrlish, upstreamVersion, deployDependencies, job, key).forkDaemon.run

          subscribe(job)

    private def runProducer(deployable: Deployable, nameOrUrlish: String, upstreamVersion: String, deployDependencies: Boolean, job: Job, key: Key): URIO[Client & Redis & MavenCentralRepo & Env, Unit] =
      val deployKey = DeployFailureTracker.DeployKey(deployable.groupId, nameOrUrlish, upstreamVersion)

      val work: ZIO[Client & Redis & MavenCentralRepo & Env, Throwable, Unit] =
        ZIO.scoped[Client & Redis & MavenCentralRepo & Env]:
          defer:
            val deployStream =
              if deployDependencies then
                publish(job, "Validating root package").run
                val preflight = deployWebJar.preflight(deployable, nameOrUrlish, upstreamVersion).run
                if !preflight.alreadyDeployed then
                  runDependencyDeploys(deployable, preflight.packageInfo, job).run
                deployWebJar.deployPreflighted(deployable, nameOrUrlish, upstreamVersion, preflight)
              else
                deployWebJar.deploy(deployable, nameOrUrlish, upstreamVersion)

            deployStream.runForeach(msg => publish(job, msg)).run

      // Whatever happens, the job ends: subscribers wait for that, and its key
      // is only free for another attempt once it's cleaned up.
      work.foldCauseZIO(
        _.failureOrCause.fold(handleFailure(job, deployKey, _), handleDefect(job, deployKey, _)),
        _ => handleSuccess(deployKey),
      )
        .catchAllCause(ZIO.logErrorCause(s"deploy bookkeeping died ${describe(deployKey)}", _))
        .ensuring(finishJob(job) *> scheduleCleanup(key, job))

    private def describe(deployKey: DeployFailureTracker.DeployKey): String =
      s"groupId=${deployKey.groupId} name=${deployKey.nameOrUrlish} version=${deployKey.version}"

    /** A bug in this app rather than a [[DeployFailure]]: logged, with the
     *  same kind of message for the user as any other failure. */
    private def handleDefect(job: Job, deployKey: DeployFailureTracker.DeployKey, cause: Cause[Nothing]): UIO[Unit] =
      val failure = DeployFailure.Systemic(cause.squash)
      ZIO.logErrorCause(s"deploy died ${describe(deployKey)}", cause) *>
        publish(job, failure.userMessage) *>
        publish(job, s"[deploy-failure:${DeployFailure.tag(failure)}]")

    /** Failure path: publish the error message, the classification tag,
     *  and (for Systemic failures) the URL of the GitHub tracking issue
     *  the tracker filed/updated. The tracker call is bounded by
     *  `trackerTimeout` so a slow GitHub never drags the SSE stream. */
    private def handleFailure(job: Job, deployKey: DeployFailureTracker.DeployKey, e: Throwable): URIO[Redis, Unit] =
      val failure = DeployFailure.classify(e)
      val logMessage = s"deploy failed ${describe(deployKey)} category=${DeployFailure.tag(failure)}"

      FailureLog.log(logMessage, Cause.fail(e)) *>
        publish(job, failure.userMessage) *>
        publish(job, s"[deploy-failure:${DeployFailure.tag(failure)}]") *>
        defer:
          if !DeployFailure.shouldFileIssue(failure) then ()
          else
            val logSnapshot = job.log.get.run
            val maybeUrl = tracker
              .trackFailure(deployKey, failure, logSnapshot)
              .timeout(trackerTimeout)
              .map(_.flatten)
              .run
            maybeUrl match
              case Some(url) => publish(job, s"Tracking issue: ${url.encode}").run
              case None      => ()

    /** Success path: tell the tracker so it can auto-close any open issue
     *  it had filed for this deploy key. Bounded the same way as the
     *  failure path so a slow GitHub doesn't keep the job alive. Errors
     *  on the close are swallowed by `tracker.resolveSuccess` itself. */
    private def handleSuccess(deployKey: DeployFailureTracker.DeployKey): URIO[Redis, Unit] =
      tracker.resolveSuccess(deployKey).timeout(trackerTimeout).unit

    private def runDependencyDeploys(deployable: Deployable, packageInfo: PackageInfo, job: Job): ZIO[Scope & Client & Redis & MavenCentralRepo & Env, Throwable, Unit] =
      defer:
        publish(job, "Determining dependency graph").run
        val depGraph = deployable.depGraph(packageInfo).run
        val intro =
          if depGraph.isEmpty then "No dependencies."
          else "Deploying these dependencies:\n  " + depGraph.map((n, v) => s"$n#$v").mkString("\n  ")
        publish(job, intro).run
        ZIO.foreachDiscard(depGraph) { (depName, depVersion) =>
          publish(job, s"Deploying Dependency: ${deployable.name} $depName $depVersion") *>
            deploy(deployable, depName, depVersion, deployDependencies = false).runForeach(m => publish(job, m))
        }.run

    private def publish(job: Job, msg: String): UIO[Unit] =
      job.lock.withPermit:
        job.log.update(_ :+ msg) *>
        job.subs.get.flatMap(qs => ZIO.foreachDiscard(qs)(_.offer(Some(msg))))

    private def finishJob(job: Job): UIO[Unit] =
      job.lock.withPermit:
        job.subs.get.flatMap(qs => ZIO.foreachDiscard(qs)(_.offer(None))) *>
        job.done.succeed(()).unit

    private def subscribe(job: Job): ZStream[Any, Nothing, String] =
      ZStream.unwrap:
        job.lock.withPermit:
          defer:
            val snapshot = job.log.get.run
            val q = Queue.unbounded[Option[String]].run
            val alreadyDone = job.done.isDone.run
            if alreadyDone then q.offer(None).run
            else job.subs.update(_ + q).run
            val live = ZStream.fromQueue(q).collectWhileSome.ensuring:
              job.lock.withPermit(job.subs.update(_ - q)) *> q.shutdown
            ZStream.fromChunk(snapshot) ++ live

    private def scheduleCleanup(key: Key, job: Job): UIO[Unit] =
      (job.done.await *> ZIO.sleep(completedJobTtl) *> jobs.update(_ - key)).forkDaemon.unit
