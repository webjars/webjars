package webjars.utils

import com.jamesward.zio_mavencentral.MavenCentral
import webjars.utils.Deployable.{ArchiveStream, NameOrUrlish, Version}
import webjars.utils.ResilientHttp.batchedResilient
import zio.*
import zio.direct.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.stream.*

trait NPM extends Deployable:
  override val name: String = "NPM"
  override val groupId: MavenCentral.GroupId = MavenCentral.GroupId("org.webjars.npm")
  override val metadataFile: Option[String] = Some("package.json")
  def versionJson(packageNameOrGitRepo: NameOrUrlish, version: Version): ZIO[Scope, Throwable, Json]
  def justDeps(nameOrUrlish: NameOrUrlish, version: Version): ZIO[Scope, Throwable, Map[String, String]]
  def latestDep(nameOrUrlish: NameOrUrlish, version: Version): ZIO[Scope, Throwable, Version]

/** The requested version is npm's empty placeholder for a package it removed
 *  for malicious code, so there is nothing to package. */
case class NpmSecurityPlaceholder(packageName: String, version: Version)
  extends Exception(s"$packageName $version is an npm security placeholder for a package removed from npm")

/** The npm version declares no usable `repository`, so the POM has no source
 *  URL. We don't guess one; the deployer can deploy from the GitHub URL. */
case class MissingSourceRepository(packageName: String, version: Version)
  extends Exception(s"$packageName $version does not declare a source repository in its npm metadata")

case class NPMLive(client: Client, git: Git, gitHub: GitHub, maven: Maven, semVer: SemVer) extends NPM:

  private val BASE_URL: URL = URL.unsafeParse("https://registry.npmjs.org")

  override def artifactId(nameOrUrlish: NameOrUrlish): ZIO[Scope, Throwable, MavenCentral.ArtifactId] =
    git.artifactId(nameOrUrlish).map(MavenCentral.ArtifactId(_))

  override def excludes(nameOrUrlish: NameOrUrlish): ZIO[Scope, Throwable, Set[String]] =
    ZIO.succeed(Set("node_modules"))

  override def maybeBaseDirGlob(nameOrUrlish: NameOrUrlish): ZIO[Scope, Throwable, Option[Version]] =
    ZIO.some("*/")

  private def registryMetadataUrl(packageName: String, maybeVersion: Option[Version] = None): URL =
    maybeVersion.fold {
      BASE_URL / packageName
    } { version =>
      BASE_URL / packageName / version
    }

  private def isScoped(maybeScopeAndPackageName: String): Boolean =
    maybeScopeAndPackageName.contains('/') && maybeScopeAndPackageName.startsWith("@")

  private def registryTgzUrl(maybeScopeAndPackageName: String, version: Version): URL =
    if isScoped(maybeScopeAndPackageName) then
      val parts = maybeScopeAndPackageName.split('/')
      val scope = parts.head
      val packageName = parts.last
      BASE_URL / scope / packageName / "-" / s"$packageName-$version.tgz"
    else
      BASE_URL / maybeScopeAndPackageName / "-" / s"$maybeScopeAndPackageName-$version.tgz"

  private def download(url: URL): ArchiveStream =
    client.stream(Request.get(url)): response =>
      if response.status.isSuccess then response.body.asStream
      else
        ZStream.unwrap:
          response.body.asString.map(body => ZStream.fail(ServerError(body, response.status.code)))

  override def versions(packageNameOrGitRepo: NameOrUrlish): ZIO[Scope, Throwable, Set[Version]] =
    if git.isGit(packageNameOrGitRepo) then
      git.versions(packageNameOrGitRepo)
    else
      defer:
        val url = registryMetadataUrl(packageNameOrGitRepo)
        val request = Request.get(url)
          .addHeader(Header.Accept(MediaType("application", "vnd.npm.install-v1+json")))
        val response = client.batchedResilient(request).run
        response.status match
          case Status.Ok =>
            val body = response.body.asString.run
            val json = ZIO.fromEither(body.fromJson[Json].left.map(RuntimeException(_))).run
            json.asObject.flatMap(_.get("versions")).flatMap(_.asObject).map(_.keys.toSet)
              .getOrElse(Set.empty)
          case _ =>
            val body = response.body.asString.run
            ZIO.fail(ServerError(body, response.status.code)).run

  def versionJson(packageNameOrGitRepo: NameOrUrlish, version: Version): ZIO[Scope, Throwable, Json] =
    defer:
      val url = registryMetadataUrl(packageNameOrGitRepo, Some(version))
      val response = client.batchedResilient(Request.get(url)).run
      response.status match
        case Status.Ok =>
          val body = response.body.asString.run
          ZIO.fromEither(body.fromJson[Json].left.map(RuntimeException(_))).run
        case _ =>
          val body = response.body.asString.run
          ZIO.fail(ServerError(body, response.status.code)).run

  private def jsonString(json: Json, field: String): Option[String] =
    json.asObject.flatMap(_.get(field)).flatMap(_.asString)

  private def jsonObject(json: Json, field: String): Option[Json] =
    json.asObject.flatMap(_.get(field))

  private def jsonMapStringString(json: Json, field: String): Map[String, String] =
    jsonObject(json, field).flatMap(_.asObject).map { obj =>
      obj.toMap.collect { case (k, v) if v.asString.isDefined => k -> v.asString.get }
    }.getOrElse(Map.empty)

  private def parsePackageInfo(json: Json): ZIO[Scope, Throwable, PackageInfo] =
    val name = jsonString(json, "name").getOrElse("")
    val version = jsonString(json, "version").getOrElse("")

    val maybeHomepageUrl = jsonString(json, "homepage").flatMap(URL.parseOption)

    val maybeSourceConnectionUri = jsonObject(json, "repository").flatMap { repo =>
      repo.asString.orElse(jsonString(repo, "url"))
    }.map(_.trim).filter(_.nonEmpty).flatMap(NPM.repositoryToUri)

    val maybeIssuesUrl =
      jsonString(json, "bugs").flatMap(URL.parseOption)
        .orElse(jsonObject(json, "bugs").flatMap(b => jsonString(b, "url")).flatMap(URL.parseOption))
        .orElse(maybeHomepageUrl.flatMap(u => GitHub.gitHubIssuesUrl(u).toOption.orElse(Bitbucket.bitbucketIssuesUrl(u).toOption)))

    val licenseSeq: Seq[String] = {
      val licenseField = jsonObject(json, "license")
      val licensesField = jsonObject(json, "licenses")
      licenseField.map { lic =>
        lic.asString.toSeq ++
          lic.asArray.toSeq.flatMap(_.flatMap(_.asString)) ++
          lic.asObject.flatMap(o => jsonString(lic, "type")).toSeq
      }.orElse {
        licensesField.map { lics =>
          lics.asArray.toSeq.flatMap(_.flatMap(l => jsonString(l, "type"))) ++
            lics.asString.toSeq
        }
      }.getOrElse(Seq.empty)
    }

    val metadataLicenses = licenseSeq.map(LicenseMetadata.SpdxLicense(_))
    val dependencies = jsonMapStringString(json, "dependencies")
    val optionalDependencies = jsonMapStringString(json, "optionalDependencies")

    ZIO.fromOption(maybeSourceConnectionUri).orElseFail(MissingSourceRepository(name, version)).map { sourceConnectionUri =>
      PackageInfo(
        name = name,
        version = version,
        maybeHomepageUrl = maybeHomepageUrl,
        sourceConnectionUri = sourceConnectionUri,
        maybeIssuesUrl = maybeIssuesUrl,
        metadataLicenses = metadataLicenses,
        dependencies = dependencies,
        optionalDependencies = optionalDependencies,
        maybeTag = None,
      )
    }

  override def info(packageNameOrGitRepo: NameOrUrlish, version: Version, maybeSourceUri: Option[URL] = None): ZIO[Scope, Throwable, PackageInfo] =

    def resolvePackageJson(packageJson: Json): ZIO[Scope, Throwable, Json] =
      defer:
        val withForkRepo = if git.isGit(packageNameOrGitRepo) then
          val gitUrlStr = git.gitUrl(packageNameOrGitRepo).run
          NPM.withGitDefaults(packageJson, gitUrlStr, version)
        else
          packageJson

        maybeSourceUri.fold(withForkRepo) { sourceUri =>
          val repoObj = Json.Obj("url" -> Json.Str(sourceUri.encode))
          withForkRepo.asObject.map(obj => Json.Obj(obj.toMap.updated("repository", repoObj).toSeq*)).getOrElse(withForkRepo)
        }

    def resolveGitHubUrls(info: PackageInfo): ZIO[Scope, Throwable, PackageInfo] =
      info.maybeGitHubUrl.fold(ZIO.succeed(info)) { gitHubUrl =>
        gitHub.currentUrls(gitHubUrl).map { case (homepage, sourceConnectionUri, issuesUrl) =>
          info.copy(
            maybeHomepageUrl = Some(homepage),
            sourceConnectionUri = sourceConnectionUri,
            maybeIssuesUrl = Some(issuesUrl)
          )
        }.catchSome {
          case error: ServerError if error.status == 404 && maybeSourceUri.isDefined =>
            ZIO.succeed(info.copy(
              maybeHomepageUrl = None,
              sourceConnectionUri = maybeSourceUri.get,
              maybeIssuesUrl = None
            ))
        }
      }

    def packageInfo(packageJson: Json): ZIO[Scope, Throwable, PackageInfo] =
      defer:
        val resolvedJson = resolvePackageJson(packageJson).run
        val initialInfo = parsePackageInfo(resolvedJson).run
        val dependenciesSansOptionals = initialInfo.dependencies.view.filterKeys(!initialInfo.optionalDependencies.contains(_)).toMap
        val infoWithResolvedOptionalDependencies = initialInfo.copy(dependencies = dependenciesSansOptionals)
        resolveGitHubUrls(infoWithResolvedOptionalDependencies).run

    defer:
      val json = if git.isGit(packageNameOrGitRepo) then
        val packageJsonString = file(packageNameOrGitRepo, version, "package.json").run
        ZIO.fromEither(packageJsonString.fromJson[Json].left.map(new Exception(_))).run
      else
        val registryJson = versionJson(packageNameOrGitRepo, version).run
        ZIO.fail(NpmSecurityPlaceholder(packageNameOrGitRepo, version)).when(NPM.isSecurityPlaceholder(registryJson)).run
        registryJson
      packageInfo(json).run

  /** Registry metadata is the primary license source. When an exact version
   *  has no usable `license` / `licenses` value, inspect a bounded set of
   *  root license/readme files from that exact published archive. This avoids
   *  consulting repository HEAD, whose license may differ from the requested
   *  release, while supporting legacy packages that predate SPDX metadata. */
  override def licenses(nameOrUrlish: NameOrUrlish, version: Version, packageInfo: PackageInfo): ZIO[Scope, Throwable, Set[License]] =
    super.licenses(nameOrUrlish, version, packageInfo).catchSome {
      case missing: LicenseNotFoundException if git.isGit(nameOrUrlish) =>
        packageInfo.maybeGitHubUrl match
          case Some(gitHubUrl) =>
            gitHub.repoLicense(gitHubUrl).flatMap {
              case Some(spdx) => ZIO.succeed(Set[License](LicenseWithName(spdx)))
              case None       =>
                ZIO.fail(LicenseNotFoundException(
                  s"${missing.getMessage} (GitHub repo at $gitHubUrl has no detected SPDX license either)"
                ))
            }
          case None =>
            ZIO.fail(LicenseNotFoundException(
              s"${missing.getMessage} (no GitHub URL to fall back on)"
            ))

      case missing: LicenseNotFoundException =>
        archiveLicense(nameOrUrlish, version).flatMap {
          case Some(license) =>
            ZIO.logInfo(s"Resolved license for $nameOrUrlish $version from exact NPM archive").as(Set(license))
          case None =>
            ZIO.fail(missing)
        }
    }

  private val maxCompressedLicenseArchiveBytes = 64L * 1024 * 1024

  private def archiveLicense(nameOrUrlish: NameOrUrlish, version: Version): ZIO[Scope, Throwable, Option[License]] =
    defer:
      val url = registryTgzUrl(nameOrUrlish, version)
      val compressed = download(url)
        .take(maxCompressedLicenseArchiveBytes + 1)
        .runCollect
        .run
      if compressed.length > maxCompressedLicenseArchiveBytes then
        ZIO.fail(WebJarCreator.ArchiveScanLimitExceeded(
          s"Compressed NPM archive for $nameOrUrlish $version exceeded $maxCompressedLicenseArchiveBytes bytes"
        )).run
      val archive = ZStream.fromChunk(compressed).via(Gzip.decompressOrIdentity)
      val candidates = NPM.archiveLicenseCandidates(archive).run
      val maybeLicense = NPM.detectArchiveLicense(candidates)
      ZIO.logWarning(
        s"No license found in exact NPM archive for $nameOrUrlish $version: ${compressed.length} compressed bytes, " +
          s"candidates=${candidates.map((path, text) => s"$path(${text.length} chars)").mkString("[", ", ", "]")}"
      ).when(maybeLicense.isEmpty).run
      maybeLicense

  override def archive(packageNameOrGitRepo: String, version: Version): ArchiveStream =
    if git.isGit(packageNameOrGitRepo) then
      git.archive(packageNameOrGitRepo, version, Set("node_modules"))
    else
      download(registryTgzUrl(packageNameOrGitRepo, version))
        .via(Gzip.decompressOrIdentity)

  override def file(packageNameOrGitRepo: String, version: Version, filename: String): ZIO[Scope, Throwable, String] =
    if git.isGit(packageNameOrGitRepo) then
      defer:
        val url = ZIO.fromTry(GitHub.gitHubUrl(packageNameOrGitRepo)).run
        gitHub.raw(url, version, filename).run
      .catchAll(_ => git.file(packageNameOrGitRepo, version, filename))
    else
      archiveFile(packageNameOrGitRepo, version, "package/" + filename)

  override def mavenDependencies(dependencies: Map[String, String]): ZIO[Scope, Throwable, Set[(MavenCentral.GroupArtifact, String)]] =
    maven.convertNpmDependenciesToMaven(dependencies).map { mavenDependencies =>
      mavenDependencies.map { case (artifactId, version) =>
        MavenCentral.GroupArtifact(groupId, MavenCentral.ArtifactId(artifactId)) -> version
      }.toSet
    }

  def justDeps(nameOrUrlish: NameOrUrlish, version: Version): ZIO[Scope, Throwable, Map[String, String]] =
    versionJson(nameOrUrlish, version).map { json =>
      jsonMapStringString(json, "dependencies")
    }

  def latestDep(nameOrUrlish: NameOrUrlish, version: Version): ZIO[Scope, Throwable, Version] =
    defer:
      val maybeRange = semVer.validRange(version).run
      val range = ZIO.fromOption(maybeRange)
        .orElseFail(new Exception(s"For $nameOrUrlish could not convert $version to range"))
        .run
      if (range == version) && (!range.startsWith(">")) && (!range.startsWith("=")) && (!range.startsWith("<")) && (range != "*") then
        version
      else
        val availableVersions = versions(nameOrUrlish).run
        val maybeMax = semVer.maxSatisfying(availableVersions, range).run
        ZIO.fromOption(maybeMax)
          .orElseFail(new Exception(s"For $nameOrUrlish could not find a satisfying version in range $range"))
          .run

  override def depGraph(packageInfo: PackageInfo, deps: Map[String, String] = Map.empty[String, String]): ZIO[Scope, Throwable, Map[String, String]] =

    def depResolver(unresolvedDeps: Map[String, String], resolvedDeps: Map[String, String]): ZIO[Scope, Throwable, (Map[String, String], Map[String, String])] =
      val packagesToResolve = unresolvedDeps.view.filterKeys(!resolvedDeps.contains(_)).toMap

      defer:
        val resolutions = ZIO.foreach(packagesToResolve.toSeq) { dep =>
          defer:
            val (nameOrUrlish, versionish) = parseDep(dep)
            val version = latestDep(nameOrUrlish, versionish).run
            val newResolvedDeps = resolvedDeps + (nameOrUrlish -> version)
            val newUnresolvedDeps = justDeps(nameOrUrlish, version).run
            (newUnresolvedDeps, newResolvedDeps)
        }.run

        val (newUnresolved, newResolved) =
          if resolutions.isEmpty then
            (Map.empty[String, String], resolvedDeps)
          else
            resolutions.reduce((acc, these) => (acc._1 ++ these._1, acc._2 ++ these._2))

        if newUnresolved.isEmpty then
          newUnresolved -> newResolved
        else
          depResolver(newUnresolved, newResolved).run

    depResolver(packageInfo.dependencies.map(parseDep), Map.empty[String, String]).map(_._2).timeoutFail(new Exception("Dependency graph resolution timed out"))(10.minutes)

object NPM:

  private val securityHolderRepo = "https://github.com/npm/security-holder"

  /** npm replaces packages it removes for malicious code with an empty
   *  `0.0.1-security` placeholder whose repository is `npm/security-holder`. */
  private[webjars] def isSecurityPlaceholder(versionJson: Json): Boolean =
    val fields = versionJson.asObject.map(_.toMap).getOrElse(Map.empty)
    val isSecurityVersion = fields.get("version").flatMap(_.asString).exists(_.endsWith("-security"))
    val maybeRepository = fields.get("repository").flatMap { repo =>
      repo.asString.orElse(repo.asObject.flatMap(_.get("url")).flatMap(_.asString))
    }
    isSecurityVersion && maybeRepository.exists(repo => uriIsh(repo).stripSuffix(".git") == securityHolderRepo)

  private val archiveLicensePrefixes = Set("license", "licence", "copying", "readme")

  private[utils] def isArchiveLicenseCandidate(path: String): Boolean =
    val parts = WebJarCreator.normalizeName(path).split('/').filter(_.nonEmpty)
    parts.length <= 2 && parts.lastOption.exists { filename =>
      val lower = filename.toLowerCase(java.util.Locale.ROOT)
      archiveLicensePrefixes.exists(lower.startsWith)
    }

  private[webjars] def isMitLicenseText(text: String): Boolean =
    val lower = text.toLowerCase(java.util.Locale.ROOT)
    lower.contains("permission is hereby granted, free of charge") &&
      (lower.contains("the software is provided \"as is\"") ||
        lower.contains("the software is provided 'as is'"))

  /** Full MIT text anywhere wins; otherwise accept a single short license
   *  statement (see [[ReadmeLicense]]) from one of the candidate files. */
  private[webjars] def detectArchiveLicense(files: List[(String, String)]): Option[License] =
    files.collectFirst {
      case (_, text) if isMitLicenseText(text) => LicenseWithName("MIT")
    }.orElse(files.view.flatMap((_, text) => ReadmeLicense.detect(text)).headOption)

  private[webjars] def archiveLicenseCandidates(archive: ArchiveStream): ZIO[Any, Throwable, List[(String, String)]] =
    WebJarCreator.archiveTextFiles(
      archive,
      isArchiveLicenseCandidate,
      maxMatches = 12,
      maxBytesPerFile = 256 * 1024,
      maxEntries = 10000,
      maxTotalBytes = 64L * 1024 * 1024,
      stopWhen = isMitLicenseText,
    )

  private[webjars] def licenseFromArchive(archive: ArchiveStream): ZIO[Any, Throwable, Option[License]] =
    archiveLicenseCandidates(archive).map(detectArchiveLicense)

  val live: ZLayer[Client & Git & GitHub & Maven & SemVer, Nothing, NPM] = ZLayer.derive[NPMLive]

  /** A git repo's `package.json` points at the repo itself, and when it has
   *  no `version` (e.g. mozilla/pdf.js, whose root package is private) the
   *  requested tag is the version; otherwise the WebJar version is empty. */
  private[webjars] def withGitDefaults(packageJson: Json, gitUrl: String, requestedVersion: Version): Json =
    packageJson.asObject.fold(packageJson) { obj =>
      val fields = obj.toMap.updated("repository", Json.Obj("url" -> Json.Str(gitUrl)))
      val hasVersion = fields.get("version").flatMap(_.asString).exists(_.trim.nonEmpty)
      val withVersion = if hasVersion then fields else fields.updated("version", Json.Str(requestedVersion))
      Json.Obj(withVersion.toSeq*)
    }

  def uriIsh(repository: String): String =
    if repository.startsWith("git+https://") then
      repository.stripPrefix("git+")
    else if repository.contains("://") then
      repository
    else if repository.startsWith("gist:") then
      repository.replace("gist:", "https://gist.github.com/") + ".git"
    else if repository.startsWith("bitbucket:") then
      repository.replace("bitbucket:", "https://bitbucket.org/") + ".git"
    else if repository.startsWith("github:") then
      repository.replace("github:", "https://github.com/") + ".git"
    else if repository.startsWith("gitlab:") then
      repository.replace("gitlab:", "https://gitlab.com/") + ".git"
    else if repository.contains(":/") then
      "ssh://" + repository.replace(":/", "/")
    else if repository.contains(":") then
      "ssh://" + repository.replace(":", "/")
    else if repository.contains("/") then
      "https://github.com/" + repository + ".git"
    else
      repository

  def repositoryToUri(repositoryUrl: String): Option[URL] =
    URL.parseOption(uriIsh(repositoryUrl))
