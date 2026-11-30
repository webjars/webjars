package webjars

import webjars.utils.*
import webjars.TestInfrastructure.testConfig
import zio.*
import zio.http.{Client, Path, URL}
import zio.test.*

// Locals so assertion sites stay readable: zio.http URL's scheme/host
// are Options, and zio.http URL drops userInfo on parse.
private def schemeName(url: URL): String = url.scheme.fold("")(_.encode)
private def hostName(url: URL): String = url.host.getOrElse("")

object NPMSpec extends ZIOSpecDefault:

  private def withNpm[A](f: NPM => ZIO[Scope, Throwable, A]): ZIO[Client, Throwable, A] =
    ZIO.serviceWithZIO[Client] { client =>
      ZIO.scoped {
        val cache = CacheLive()
        val git = GitLive(client)
        val gitHub = GitHubLive(client, testConfig, cache)
        val semVer = SemVerLive(client)
        val maven = MavenLive(git, semVer)
        val npm = NPMLive(client, git, gitHub, maven, semVer)
        f(npm)
      }
    }

  def spec = suite("NPM")(
    suite("repositoryToUri")(
      test("work with regular urls") {
        val ssh = NPM.repositoryToUri("ssh://host.xz/another/repo.git").get
        val git = NPM.repositoryToUri("git://host.xz/another/repo.git").get
        val https = NPM.repositoryToUri("https://host.xz/another/repo.git").get
        assertTrue(
          schemeName(ssh) == "ssh", hostName(ssh) == "host.xz", ssh.path == Path.decode("/another/repo.git"),
          schemeName(git) == "git", hostName(git) == "host.xz", git.path == Path.decode("/another/repo.git"),
          schemeName(https) == "https", hostName(https) == "host.xz", https.path == Path.decode("/another/repo.git"),
        )
      },
      test("work with git ssh short syntax") {
        val plain = NPM.repositoryToUri("host.xz:/another/repo.git").get
        val another = NPM.repositoryToUri("host.xz:another/repo.git").get
        val user = NPM.repositoryToUri("user@host.xz:/another/repo.git").get
        val anotherUser = NPM.repositoryToUri("user@host.xz:another/repo.git").get
        // Note: zio.http URL drops userInfo on parse, so we no longer assert
        // the `user@` part survives the round-trip. The git tooling still gets
        // the raw URL string for auth purposes.
        assertTrue(
          schemeName(plain) == "ssh", hostName(plain) == "host.xz", plain.path == Path.decode("/another/repo.git"),
          schemeName(another) == "ssh", hostName(another) == "host.xz", another.path == Path.decode("/another/repo.git"),
          schemeName(user) == "ssh", hostName(user) == "host.xz", user.path == Path.decode("/another/repo.git"),
          schemeName(anotherUser) == "ssh", hostName(anotherUser) == "host.xz", anotherUser.path == Path.decode("/another/repo.git"),
        )
      },
      test("work with gist short syntax") {
        val uri = NPM.repositoryToUri("gist:11081aaa281").get
        assertTrue(schemeName(uri) == "https", hostName(uri) == "gist.github.com", uri.path == Path.decode("/11081aaa281.git"))
      },
      test("work with bitbucket short syntax") {
        val uri = NPM.repositoryToUri("bitbucket:another/repo").get
        assertTrue(schemeName(uri) == "https", hostName(uri) == "bitbucket.org", uri.path == Path.decode("/another/repo.git"))
      },
      test("work with gitlab short syntax") {
        val uri = NPM.repositoryToUri("gitlab:another/repo").get
        assertTrue(schemeName(uri) == "https", hostName(uri) == "gitlab.com", uri.path == Path.decode("/another/repo.git"))
      },
      test("work with github short syntax") {
        val uri = NPM.repositoryToUri("another/repo").get
        assertTrue(schemeName(uri) == "https", hostName(uri) == "github.com", uri.path == Path.decode("/another/repo.git"))
      },
    ),
    suite("info")(
      test("inflight 1.0.4 has the correct github url") {
        withNpm { npm =>
          npm.info("inflight", "1.0.4").map { info =>
            assertTrue(info.maybeGitHubUrl.contains(URL.unsafeParse("https://github.com/isaacs/inflight-DEPRECATED-DO-NOT-USE")))
          }
        }
      },
      test("inherits 2.0.1 has a homepage") {
        withNpm { npm =>
          npm.info("inherits", "2.0.1").map { info =>
            assertTrue(info.maybeHomepageUrl.contains(URL.unsafeParse("https://github.com/isaacs/inherits")))
          }
        }
      },
      test("simple-fmt has an issue tracking url") {
        withNpm { npm =>
          npm.info("simple-fmt", "0.1.0").map { info =>
            assertTrue(info.maybeIssuesUrl.contains(URL.unsafeParse("https://github.com/olov/simple-fmt/issues")))
          }
        }
      },
      test("weinre 2.0.0-pre-I0Z7U9OV has no github url") {
        withNpm { npm =>
          npm.info("weinre", "2.0.0-pre-I0Z7U9OV").map { info =>
            assertTrue(info.maybeGitHubUrl.isEmpty)
          }
        }
      },
      test("git repo tagged version info works") {
        withNpm { npm =>
          npm.info("mochajs/mocha", "2.2.5").map { info =>
            assertTrue(info.name == "mocha", info.version == "2.2.5")
          }
        }
      },
      test("git repo without a package.json version uses the requested tag (mozilla/pdf.js)") {
        withNpm { npm =>
          npm.info("mozilla/pdf.js", "v6.5.438").map { info =>
            assertTrue(info.name == "pdf.js", npm.releaseVersion(None, info).toString == "6.5.438")
          }
        }
      },
      test("git defaults keep a declared version and fill a missing or blank one") {
        import zio.json.ast.Json
        def version(json: Json) = json.asObject.flatMap(_.get("version")).flatMap(_.asString)
        def repoUrl(json: Json) = json.asObject.flatMap(_.get("repository")).flatMap(_.asObject).flatMap(_.get("url")).flatMap(_.asString)
        val declared = NPM.withGitDefaults(Json.Obj("version" -> Json.Str("2.2.5")), "https://github.com/a/b.git", "v9")
        val missing = NPM.withGitDefaults(Json.Obj("name" -> Json.Str("b")), "https://github.com/a/b.git", "v9")
        val blank = NPM.withGitDefaults(Json.Obj("version" -> Json.Str(" ")), "https://github.com/a/b.git", "v9")
        assertTrue(
          version(declared).contains("2.2.5"),
          version(missing).contains("v9"),
          version(blank).contains("v9"),
          repoUrl(missing).contains("https://github.com/a/b.git"),
        )
      },
      test("@types/react works for 15.0.3") {
        withNpm { npm =>
          npm.info("@types/react", "15.0.3").map { info =>
            assertTrue(info.name == "@types/react", info.version == "15.0.3")
          }
        }
      },
      test("quadkeytools has bitbucket issues url") {
        withNpm { npm =>
          npm.info("quadkeytools", "0.0.2").map { info =>
            assertTrue(info.maybeIssuesUrl.contains(URL.unsafeParse("https://bitbucket.org/steele/quadkeytools/issues")))
          }
        }
      },
      test("async-validator has https sourceConnectionUri") {
        withNpm { npm =>
          npm.info("async-validator", "1.0.0").map { info =>
            assertTrue(
              schemeName(info.sourceConnectionUri) == "https",
              hostName(info.sourceConnectionUri) == "github.com",
              info.sourceConnectionUri.path == Path.decode("/yiminghe/async-validator.git"),
            )
          }
        }
      },
      test("amp-ui 3.2.0 fails because it declares no source repository") {
        withNpm { npm =>
          npm.info("amp-ui", "3.2.0").exit.map { result =>
            assertTrue(result.causeOption.flatMap(_.failureOption).contains(MissingSourceRepository("amp-ui", "3.2.0")))
          }
        }
      },
      test("optionalDependencies not be dependencies") {
        withNpm { npm =>
          npm.info("linkifyjs", "2.1.4").map { info =>
            assertTrue(info.dependencies.isEmpty, info.optionalDependencies.size == 3)
          }
        }
      },
      test("electron-to-chromium 1.3.28") {
        withNpm { npm =>
          npm.info("electron-to-chromium", "1.3.28").map { info =>
            assertTrue(info.sourceConnectionUri == URL.unsafeParse("https://github.com/kilian/electron-to-chromium.git"))
          }
        }
      },
      test("@babel/runtime 7.12.1") {
        withNpm { npm =>
          npm.info("@babel/runtime", "7.12.1").map { info =>
            assertTrue(info.sourceConnectionUri == URL.unsafeParse("https://github.com/babel/babel.git"))
          }
        }
      },
      test("libphonenumber-js 1.9.17") {
        withNpm { npm =>
          npm.info("libphonenumber-js", "1.9.17").map { info =>
            assertTrue(info.sourceConnectionUri == URL.unsafeParse("https://gitlab.com/catamphetamine/libphonenumber-js.git"))
          }
        }
      },
      test("ktx-parse 1.1.0 has the right url") {
        withNpm { npm =>
          npm.info("ktx-parse", "1.1.0").map { info =>
            assertTrue(info.sourceConnectionUri == URL.unsafeParse("https://github.com/donmccurdy/ktx-parse.git"))
          }
        }
      },
      test("@gip-recia/esco-content-menu-lit 0.2.0") {
        withNpm { npm =>
          npm.info("@gip-recia/esco-content-menu-lit", "0.2.0").map { info =>
            assertTrue(info.maybeGitHubUrl.contains(URL.unsafeParse("https://github.com/GIP-RECIA/uPortal-web-components")))
          }
        }
      },
      test("amdefine 0.0.4 works with a source override") {
        withNpm { npm =>
          val uri = URL.unsafeParse("https://webjars.org")
          npm.info("amdefine", "0.0.4", Some(uri)).map { info =>
            assertTrue(info.sourceConnectionUri == uri)
          }
        }
      },
      test("ketcher is rejected as an npm security placeholder") {
        withNpm { npm =>
          npm.info("ketcher", "0.0.1-security").exit.map { result =>
            assertTrue(result.causeOption.flatMap(_.failureOption).contains(NpmSecurityPlaceholder("ketcher", "0.0.1-security")))
          }
        }
      },
      test("security placeholders are detected for both repository shapes") {
        import zio.json.ast.Json
        def versionJson(version: String, repository: Json) =
          Json.Obj("name" -> Json.Str("x"), "version" -> Json.Str(version), "repository" -> repository)
        val repoObject = Json.Obj("type" -> Json.Str("git"), "url" -> Json.Str("git+https://github.com/npm/security-holder.git"))
        assertTrue(
          NPM.isSecurityPlaceholder(versionJson("0.0.1-security", Json.Str("npm/security-holder"))),
          NPM.isSecurityPlaceholder(versionJson("0.0.2-security", repoObject)),
          !NPM.isSecurityPlaceholder(versionJson("1.0.0", Json.Str("npm/security-holder"))),
          !NPM.isSecurityPlaceholder(versionJson("1.0.0-security", Json.Str("someone/security-tools"))),
        )
      },
    ) @@ TestAspect.withLiveClock,
    suite("versions")(
      test("valid git url has versions") {
        withNpm { npm =>
          npm.versions("visionmedia/mocha").map { versions =>
            assertTrue(versions.nonEmpty, versions.contains("1.0.0"))
          }
        }
      },
      test("invalid git url fails") {
        withNpm { npm =>
          npm.versions("foo/bar").exit.map { result =>
            assertTrue(result.isFailure)
          }
        }
      },
      test("redux returns versions") {
        withNpm { npm =>
          npm.versions("redux").map { versions =>
            assertTrue(versions.contains("3.0.4"), versions.contains("0.0.1"))
          }
        }
      },
      test("scoped packages have versions") {
        withNpm { npm =>
          npm.versions("@reactivex/rxjs").map { versions =>
            assertTrue(versions.contains("5.0.0-alpha.7"))
          }
        }
      },
      test("typescript versions") {
        withNpm { npm =>
          npm.versions("typescript").map { versions =>
            assertTrue(versions.contains("1.7.5"))
          }
        }
      },
      test("firebase has versions") {
        withNpm { npm =>
          npm.versions("firebase").map { versions =>
            assertTrue(versions.nonEmpty, versions.contains("10.13.0"))
          }
        }
      },
    ) @@ TestAspect.withLiveClock,
    suite("artifactId")(
      test("deal with orgs") {
        withNpm { npm =>
          npm.artifactId("@types/react").map { artifactId =>
            assertTrue(artifactId == com.jamesward.zio_mavencentral.MavenCentral.ArtifactId("types__react"))
          }
        }
      },
    ) @@ TestAspect.withLiveClock,
    suite("file")(
      test("work with an NPM artifact") {
        withNpm { npm =>
          npm.file("jquery", "3.5.1", "dist/jquery.js").map { file =>
            assertTrue(file.contains("jQuery JavaScript Library v3.5.1"))
          }
        }
      },
      test("work with a git repo") {
        withNpm { npm =>
          npm.file("jquery/jquery", "3.5.1", "dist/jquery.js").map { file =>
            assertTrue(file.contains("jQuery JavaScript Library v3.5.1"))
          }
        }
      },
    ) @@ TestAspect.withLiveClock,
    suite("licenses")(
      test("chokidar 1.0.1 has a license") {
        withNpm { npm =>
          for
            packageInfo <- npm.info("chokidar", "1.0.1")
            licenses <- npm.licenses("chokidar", "1.0.1", packageInfo)
          yield assertTrue(licenses.contains(LicenseWithName("MIT")))
        }
      },
      test("entities 1.0.0") {
        withNpm { npm =>
          for
            packageInfo <- npm.info("entities", "1.0.0")
            licenses <- npm.licenses("entities", "1.0.0", packageInfo)
          yield assertTrue(licenses == Set(LicenseWithName("BSD-like")))
        }
      },
      test("async-validator has an MIT license") {
        withNpm { npm =>
          for
            packageInfo <- npm.info("async-validator", "1.0.0")
            licenses <- npm.licenses("async-validator", "1.0.0", packageInfo)
          yield assertTrue(licenses.contains(LicenseWithName("MIT")))
        }
      },
      test("esprima 3.1.3 has BSD-2-Clause") {
        withNpm { npm =>
          for
            packageInfo <- npm.info("esprima", "3.1.3")
            licenses <- npm.licenses("esprima", "3.1.3", packageInfo)
          yield assertTrue(licenses.contains(LicenseWithName("BSD-2-Clause")))
        }
      },
      test("material-design-icons 2.2.3") {
        withNpm { npm =>
          for
            packageInfo <- npm.info("material-design-icons", "2.2.3")
            licenses <- npm.licenses("material-design-icons", "2.2.3", packageInfo)
          yield assertTrue(licenses == Set(LicenseWithName("CC-BY-4.0")))
        }
      },
      test("mapbox-gl license for version 2.15.0") {
        withNpm { npm =>
          for
            packageInfo <- npm.info("mapbox-gl", "2.15.0")
            licenses <- npm.licenses("mapbox-gl", "2.15.0", packageInfo)
          yield assertTrue(licenses == Set(LicenseWithUrl(URL.unsafeParse("file://LICENSE.txt"))))
        }
      },
    ) @@ TestAspect.withLiveClock,
    suite("licenseReference")(
      test("work with SPDX OR expressions") {
        withNpm { npm =>
          for
            result1 <- npm.licenseReference("foo", "0.0.0", "(Apache-2.0 OR MIT)")
            result2 <- npm.licenseReference("foo", "0.0.0", "(Apache-2.0 or MIT)")
          yield assertTrue(
            result1.contains(LicenseWithName("Apache-2.0")),
            result1.contains(LicenseWithName("MIT")),
            result2.contains(LicenseWithName("Apache-2.0")),
            result2.contains(LicenseWithName("MIT")),
          )
        }
      },
      test("convert github license URL to license") {
        // After dropping the OSS license detector we no longer fetch + classify
        // the file at the URL — the URL itself is recorded in the POM by
        // reference. Reviewers can click through to verify.
        withNpm { npm =>
          npm.licenseReference("foo", "0.0.0", "https://github.com/facebook/flux/blob/master/LICENSE").map { result =>
            assertTrue(result == Set(LicenseWithUrl(URL.unsafeParse("https://github.com/facebook/flux/blob/master/LICENSE"))))
          }
        }
      },
      test("legacy registry packages resolve MIT from their exact archives") {
        val affected = List(
          "@tabler/icons-webfont" -> "3.40.0",
          "@tabler/icons-webfont" -> "3.45.0",
          "@tabler/icons-webfont" -> "3.46.0",
          "@tabler/icons-webfont" -> "3.47.0",
          "growl" -> "1.0.1",
          "spawn-command" -> "0.0.2",
          "png-js" -> "1.1.0",
          "ms" -> "0.7.1",
        )

        withNpm { npm =>
          ZIO.foreach(affected) { (packageName, version) =>
            val packageInfo = PackageInfo(
              name = packageName,
              version = version,
              maybeHomepageUrl = None,
              sourceConnectionUri = URL.unsafeParse("https://example.test/source"),
              maybeIssuesUrl = None,
              metadataLicenses = Seq.empty,
              dependencies = Map.empty,
              optionalDependencies = Map.empty,
              maybeTag = None,
            )
            npm.licenses(packageName, version, packageInfo)
              .timeoutFail(RuntimeException(s"Exact archive license resolution timed out for $packageName $version"))(1.minute)
          }.map { allLicenses =>
            assertTrue(allLicenses.forall(_ == Set(LicenseWithName("MIT"))))
          }
        }
      },
      test("archive fallback rejects text without canonical MIT terms") {
        val detected = NPM.detectArchiveLicense(List(
          "package/LICENSE" -> "Copyright only. All rights reserved.",
          "package/README.md" -> "This project mentions MIT but does not contain its grant and disclaimer.",
        ))
        assertTrue(detected.isEmpty)
      },
      test("exact archive fallback resolves canonical MIT text locally") {
        val mit =
          """MIT License
            |Permission is hereby granted, free of charge, to any person obtaining a copy.
            |THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND.
            |""".stripMargin
        val archive = ArchiveCreator.archiveFiles(Map(
          "package/LICENSE" -> Chunk.fromArray(mit.getBytes),
          "package/dist/index.js" -> Chunk.fromArray("ignored".getBytes),
        ))

        NPM.licenseFromArchive(archive).map { detected =>
          assertTrue(detected.contains(LicenseWithName("MIT")))
        }
      },
      test("README license statements resolve for packages without license metadata (#2282, #2284)") {
        withNpm { npm =>
          def noMetadata(packageName: String, version: String) = PackageInfo(
            name = packageName,
            version = version,
            maybeHomepageUrl = None,
            sourceConnectionUri = URL.unsafeParse("https://example.test/source"),
            maybeIssuesUrl = None,
            metadataLicenses = Seq.empty,
            dependencies = Map.empty,
            optionalDependencies = Map.empty,
            maybeTag = None,
          )
          for
            asyncRetry <- npm.licenses("async-retry", "0.1.1", noMetadata("async-retry", "0.1.1"))
            mediaElement <- npm.licenses("mediaelement-plugins", "5.0.0", noMetadata("mediaelement-plugins", "5.0.0"))
          yield assertTrue(
            asyncRetry == Set(LicenseWithName("MIT")),
            mediaElement == Set(LicenseWithNameAndUrl("MIT", URL.unsafeParse("https://johndyer.mit-license.org/"))),
          )
        }
      },
      test("README license statements are detected") {
        assertTrue(
          ReadmeLicense.detect("## Credits\n\n- Copyright © 2016 Zeit, Inc.\n- Licensed under MIT.\n").contains(LicenseWithName("MIT")),
          ReadmeLicense.detect("* License: [MIT](https://johndyer.mit-license.org/)").contains(
            LicenseWithNameAndUrl("MIT", URL.unsafeParse("https://johndyer.mit-license.org/"))
          ),
          ReadmeLicense.detect("**License:** ISC").contains(LicenseWithName("ISC")),
          ReadmeLicense.detect("Licensed under the Apache-2.0 license.").contains(LicenseWithName("Apache-2.0")),
          ReadmeLicense.detect("## License\n\nMIT © Sindre Sorhus\n").contains(LicenseWithName("MIT")),
          ReadmeLicense.detect("# Licence\n\nBSD-3-Clause\n").contains(LicenseWithName("BSD-3-Clause")),
        )
      },
      test("README license statements reject prose, unknown ids and conflicting statements") {
        assertTrue(
          ReadmeLicense.detect("Unlike projects licensed under MIT terms, this one is proprietary.").isEmpty,
          ReadmeLicense.detect("This project mentions MIT but is not licensed.").isEmpty,
          ReadmeLicense.detect("License: GPL-3.0").isEmpty,
          ReadmeLicense.detect("License: MIT\n\nThe font is licensed under ISC.").contains(LicenseWithName("MIT")),
          ReadmeLicense.detect("License: MIT\n\nLicensed under the ISC license.").isEmpty,
          ReadmeLicense.detect("## License\n\nSee the LICENSE file.").isEmpty,
        )
      },
    ) @@ TestAspect.withLiveClock,
    suite("latestDep")(
      test("@headlessui/react ^1.7.15") {
        withNpm { npm =>
          npm.latestDep("@headlessui/react", "^1.7.15").map { latest =>
            assertTrue(latest == "1.7.19")
          }
        }
      },
      test("react-compiler-runtime 19.0.0-beta-37ed2a7-20241206") {
        withNpm { npm =>
          npm.latestDep("react-compiler-runtime", "19.0.0-beta-37ed2a7-20241206").map { version =>
            assertTrue(version == "19.0.0-beta-37ed2a7-20241206")
          }
        }
      },
    ) @@ TestAspect.withLiveClock,
    suite("depGraph")(
      test("work") {
        withNpm { npm =>
          for
            packageInfo <- npm.info("ng-bootstrap-modal", "1.1.19")
            depGraph <- npm.depGraph(packageInfo)
          yield assertTrue(depGraph.keys.toSet.contains("path-is-absolute"))
        }
      },
    ) @@ TestAspect.withLiveClock,
  ).provide(Client.default) @@ TestAspect.sequential @@ TestAspect.timeout(10.minutes)
