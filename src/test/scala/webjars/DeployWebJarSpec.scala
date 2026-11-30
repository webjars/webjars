package webjars

import com.jamesward.zio_mavencentral.MavenCentral
import webjars.utils.*
import webjars.TestInfrastructure.{MockMavenCentralDeployer, testConfig}
import zio.*
import zio.direct.*
import zio.http.{Client, URL}
import zio.stream.ZStream
import zio.test.*

import java.io.FileNotFoundException
import scala.xml.Elem

object DeployWebJarSpec extends ZIOSpecDefault:

  private object FailingLicenseDeployable extends Deployable:
    val name: String = "FailingLicense"
    val groupId: MavenCentral.GroupId = MavenCentral.GroupId("org.webjars.test")
    val metadataFile: Option[String] = None
    def artifactId(nameOrUrlish: String): ZIO[Scope, Throwable, MavenCentral.ArtifactId] = ZIO.succeed(MavenCentral.ArtifactId(nameOrUrlish))
    def excludes(nameOrUrlish: String): ZIO[Scope, Throwable, Set[String]] = ZIO.dieMessage("not used")
    def maybeBaseDirGlob(nameOrUrlish: String): ZIO[Scope, Throwable, Option[String]] = ZIO.dieMessage("not used")
    def info(nameOrUrlish: String, version: String, maybeSourceUri: Option[URL] = None): ZIO[Scope, Throwable, PackageInfo] =
      ZIO.succeed(PackageInfo(
        nameOrUrlish,
        version,
        None,
        URL.unsafeParse("https://example.test/source"),
        None,
        Seq.empty,
        Map.empty,
        Map.empty,
        None,
      ))
    override def licenses(nameOrUrlish: String, version: String, packageInfo: PackageInfo): ZIO[Scope, Throwable, Set[License]] =
      ZIO.fail(LicenseNotFoundException("license lookup must be skipped"))
    def mavenDependencies(dependencies: Map[String, String]): ZIO[Scope, Throwable, Set[(MavenCentral.GroupArtifact, String)]] = ZIO.dieMessage("not used")
    def archive(nameOrUrlish: String, version: String): Deployable.ArchiveStream = ZStream.dieMessage("not used")
    def file(nameOrUrlish: String, version: String, filename: String): ZIO[Scope, Throwable, String] = ZIO.dieMessage("not used")
    def versions(nameOrUrlish: String): ZIO[Scope, Throwable, Set[String]] = ZIO.dieMessage("not used")
    def depGraph(packageInfo: PackageInfo, deps: Map[String, String] = Map.empty): ZIO[Scope, Throwable, Map[String, String]] = ZIO.dieMessage("not used")

  private def withDeploy[A](f: (DeployWebJar[Any], NPM, Classic) => ZIO[Scope & Client & zio.redis.Redis & MavenCentral.MavenCentralRepo, Throwable, A]): ZIO[Client & zio.redis.Redis & MavenCentral.MavenCentralRepo, Throwable, A] =
    withDeploy(pomExists = false)(f)

  private def withDeploy[A](pomExists: Boolean)(f: (DeployWebJar[Any], NPM, Classic) => ZIO[Scope & Client & zio.redis.Redis & MavenCentral.MavenCentralRepo, Throwable, A]): ZIO[Client & zio.redis.Redis & MavenCentral.MavenCentralRepo, Throwable, A] =
    ZIO.serviceWithZIO[Client] { client =>
      ZIO.scoped {
        val config = testConfig
        val cache = CacheLive()
        val git = GitLive(client)
        val gitHub = GitHubLive(client, config, cache)
        val semVer = SemVerLive(client)
        val maven = MavenLive(git, semVer)
        val sourceLocator = SourceLocatorLive(client, git)
        val webJarsFileService = WebJarsFileServiceLive(client, config)
        val npm = NPMLive(client, git, gitHub, maven, semVer)
        val classic = ClassicLive(client, gitHub, cache, config, npm)
        val mavenCentralDeployer: MavenCentralDeployer[Any] = MockMavenCentralDeployer()
        val mavenCentralWebJars = MockMavenCentralWebJars(config, webJarsFileService, AllDeployablesLive(classic, npm), pomExists)
        val deployWebJar: DeployWebJar[Any] = DeployWebJarLive[Any](mavenCentralWebJars, mavenCentralDeployer, sourceLocator)
        f(deployWebJar, npm, classic)
      }
    }

  def spec = suite("DeployWebJar")(
    test("work with npm") {
      withDeploy { (deployWebJar, npm, _) =>
        deployWebJar.deploy(npm, "jquery", "3.2.1").runCollect.map { output =>
          val last = output.lastOption.getOrElse("")
          assertTrue(
            last.contains("GroupID = org.webjars.npm"),
            last.contains("ArtifactID = jquery"),
            last.contains("Version = 3.2.1"),
          )
        }
      }
    },
    test("already deployed skips failing license preflight and dependencies") {
      withDeploy(pomExists = true) { (deployWebJar, _, _) =>
        defer:
          val jobs = DeployJobs.live[Any].build.provide(
            ZLayer.succeed[DeployWebJar[Any]](deployWebJar),
            TestInfrastructure.noopDeployFailureTrackerLayer,
            Scope.default,
          ).run.get[DeployJobs[Any]]
          val output = jobs.deploy(FailingLicenseDeployable, "already-there", "1.0.0", deployDependencies = true).runCollect.run
          assertTrue(
            output.exists(_.contains("has already been deployed to Maven Central")),
            output.exists(_.contains("Queued for cache refresh")),
            !output.exists(_.startsWith("[deploy-failure:")),
            !output.exists(_ == "Determining dependency graph"),
            !output.exists(_.contains("Resolving licenses")),
            !output.exists(_.contains("Deployed!")),
          )
      }
    },
    test("an empty release version fails as missing metadata before reaching Maven Central") {
      withDeploy { (deployWebJar, _, _) =>
        deployWebJar.deploy(FailingLicenseDeployable, "no-version", "").runCollect.exit.map { exit =>
          val failure = exit.causeOption.flatMap(_.failureOption).map(DeployFailure.classify)
          assertTrue(
            exit.causeOption.flatMap(_.failureOption).exists {
              case MissingMetadataException(_, errors) => errors == Seq("version")
              case _                                   => false
            },
            failure.exists(DeployFailure.shouldFileIssue),
            failure.exists(_.userMessage.startsWith("The package is missing metadata")),
          )
        }
      }
    },
    test("work with Classic") {
      withDeploy { (deployWebJar, _, classic) =>
        deployWebJar.deploy(classic, "swagger-ui", "v5.15.1").runCollect.map { output =>
          val all = output.mkString
          assertTrue(
            all.contains("Resolved Licenses: Apache-2.0"),
            all.contains("GroupID = org.webjars"),
            all.contains("ArtifactID = swagger-ui"),
            all.contains("Version = 5.15.1"),
            all.contains("Deployed!"),
          )
        }
      }
    },
    // Reproduces webjars/webjars#2229: a github-URL-based NPM deploy where
    // package.json has no `license` field but the GitHub repo has a
    // recognized SPDX license. Before the fix, this failed Systemically
    // with `LicenseNotFoundException` and the deploy log contained no
    // detail beyond "NPM - <url> <version>". After the fix, we fall back
    // to GitHub's repo-license API and the deploy proceeds.
    test("work with a github URL whose package.json has no license but repo has one (issue #2229)") {
      withDeploy { (deployWebJar, npm, _) =>
        deployWebJar.deploy(npm, "https://github.com/ingcreators/hypermedia-components", "v0.0.1-alpha.0").runCollect.map { output =>
          val all = output.mkString("\n")
          assertTrue(
            // Per-stage progress messages emit BEFORE the work runs, so
            // a partial transcript on failure tells you which stage was
            // in flight.
            all.contains("Resolving licenses"),
            // GitHub-detected license becomes the resolved license.
            all.contains("Resolved Licenses: MIT"),
            all.contains("Deployed!"),
          )
        }
      }
    },
  ).provide(Client.default, TestInfrastructure.sharedRedisLayer, MavenCentral.MavenCentralRepo.live) @@ TestAspect.withLiveClock @@ TestAspect.timeout(300.seconds)

class MockMavenCentralWebJars(config: webjars.config.AppConfig, webJarsFileService: WebJarsFileService, allDeployables: AllDeployables, pomExists: Boolean = false)
  extends MavenCentralWebJarsLive(config, webJarsFileService, allDeployables, TestInfrastructure.noopSearchIndex, TestInfrastructure.noopPopularRanking):
  override def fetchPom(gav: MavenCentral.GroupArtifactVersion): ZIO[MavenCentral.MavenCentralRepo, Throwable, Elem] =
    if pomExists then ZIO.succeed(<project/>)
    else ZIO.fail(new FileNotFoundException("no mock pom"))
