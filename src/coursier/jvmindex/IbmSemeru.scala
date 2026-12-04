package coursier.jvmindex

import Index.{Arch, Os}

import scala.math.Ordering.Implicits.seqOrdering

object IbmSemeru {

  // Java versions are read from the repositories of the ibmruntimes organization, rather than
  // probed one after the other, so that a missing version doesn't stop the indexing
  def fullIndex(ghToken: String): Index =
    GitHub.javaVersionRepositories("ibmruntimes", ghToken, "semeru([0-9]+)-binaries".r)
      .map(v => index(ghToken, v.toString))
      .foldLeft(Index.empty)(_ + _)

  // Like jdk-23.0.1+11_openj9-0.49.0-m2. Newer milestone releases are flagged as pre-releases
  // on GitHub, but older ones aren't.
  private val milestoneRegex = ".*-m[0-9]+[a-z]?".r

  def isMilestone(tagName: String): Boolean =
    milestoneRegex.matches(tagName)

  /** Sort key for releases, so that the most recent ones come last
    *
    * Tags are compared component by component, like jdk-18.0.2+9_openj9-0.33.1 after
    * jdk-18.0.2+9_openj9-0.33.0, or jdk-21.0.10+7.1_openj9-0.57.0 after jdk-21.0.10+7_openj9-0.57.0
    * (coursier.version.Version ignores what's after "+" otherwise). Milestones come before other
    * releases, so that the latter win when they have the same version.
    */
  def sortKey(tagName: String): (Boolean, Seq[coursier.version.Version]) =
    (
      !isMilestone(tagName),
      tagName.replace('+', '.').split('_').toSeq.map(coursier.version.Version(_))
    )

  def index(
    ghToken: String,
    javaVersion: String
  ): Index = {

    val ghOrg     = "ibmruntimes"
    val ghProj    = s"semeru$javaVersion-binaries"
    val releases0 = Release.releaseIds(ghOrg, ghProj, ghToken)
      .filter(!_.prerelease)
      .toVector
      .sortBy(release => sortKey(release.tagName))

    def osOpt(input: String): Option[(Os, String)] =
      input match
        case input if input.startsWith("linux") => Some((Os("linux"), input.stripPrefix("linux_")))
        case input if input.startsWith("mac")   => Some((Os("darwin"), input.stripPrefix("mac_")))
        case input if input.startsWith("windows") =>
          Some((Os("windows"), input.stripPrefix("windows_")))
        case input if input.startsWith("aix") => Some((Os("aix"), input.stripPrefix("aix_")))
        case _                                => None

    def archOpt(input: String): Option[(Arch, String)] =
      input match
        case input if input.startsWith("x64") => Some((Arch("amd64"), input.stripPrefix("x64_")))
        case input if input.startsWith("aarch64") =>
          Some((Arch("arm64"), input.stripPrefix("aarch64_")))
        case input if input.startsWith("ppc64le") =>
          Some((Arch("ppc64le"), input.stripPrefix("ppc64le_")))
        case input if input.startsWith("ppc64") =>
          Some((Arch("ppc64"), input.stripPrefix("ppc64_")))
        case input if input.startsWith("s390x") =>
          Some((Arch("s390x"), input.stripPrefix("s390x_")))
        case _ => None

    def archiveTypeOpt(input: String): Option[(String, String)] =
      input match
        case input if input.endsWith(".zip")    => Some(("zip", input.stripSuffix(".zip")))
        case input if input.endsWith(".tar.gz") => Some(("tgz", input.stripSuffix(".tar.gz")))
        case _                                  => None

    val indices = releases0
      .filter { release =>
        release.tagName.startsWith((if (javaVersion == "8") "jdk" else "jdk-") + javaVersion)
      }
      .flatMap { release =>
        val version =
          if (javaVersion == "8")
            release.tagName.stripPrefix("jdk").split("-b").apply(0).replace("8u", "8.0.")
          else
            release.tagName.stripPrefix("jdk-")
        val shortVersion    = version.takeWhile(_ != '+')
        val assetNamePrefix = "ibm-semeru-open-jdk_"
        val assets          = Asset.releaseAssets(ghOrg, ghProj, ghToken, release.tagName).toVector
        val assetsByName    = assets.map(asset => asset.name -> asset).toMap
        assets
          .filter(asset => asset.name.startsWith(assetNamePrefix))
          .flatMap { asset =>
            val assetName = asset.name.stripPrefix(assetNamePrefix)
            val name      = s"jdk@ibm-semeru-openj9-java$javaVersion"
            val shortName = "jdk@ibm-semeru"
            val opt       =
              for {
                (arch, rem)      <- archOpt(assetName).toSeq
                (os, rem0)       <- osOpt(rem).toSeq
                (archiveType, _) <- archiveTypeOpt(rem0).toSeq
                entry = Asset.indexEntry(asset, archiveType, assetsByName)
              } yield Seq(
                Index(os, arch, name, version, entry),
                Index(os, arch, shortName, shortVersion, entry)
              )
            opt.flatten
          }
      }

    indices.foldLeft(Index.empty)(_ + _)
  }

}
