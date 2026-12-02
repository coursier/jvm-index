package coursier.jvmindex

import Index.{Arch, Os}

import scala.math.Ordering.Implicits.seqOrdering

object IbmSemeru {

  def fullIndex(ghToken: String): Index = (Iterator("8", "11") ++ Iterator.from(16).map(_.toString))
    .map(index(ghToken, _))
    .takeWhile(!_.isEmpty)
    .foldLeft(Index.empty)(_ + _)

  // Like jdk-23.0.1+11_openj9-0.49.0-m2. Newer milestone releases are flagged as pre-releases
  // on GitHub, but older ones aren't.
  private val milestoneRegex = ".*-m[0-9]+[a-z]?".r

  def isMilestone(tagName: String): Boolean =
    milestoneRegex.matches(tagName)

  /** Whether a release tag is a release of a given Java version
    *
    * Tags look like jdk-21.0.1+12_openj9-0.42.0 or jdk-21.0.13.0 (or jdk8u392-b08_openj9-0.41.0 and
    * jdk-8.0.512.0 for Java 8).
    */
  def isReleaseOf(tagName: String, javaVersion: String): Boolean =
    tagName.startsWith(s"jdk-$javaVersion.") ||
    tagName.startsWith(s"jdk-$javaVersion+") ||
    (javaVersion == "8" && tagName.startsWith("jdk8u"))

  /** Version of a release, like 21.0.1+12_openj9-0.42.0, 21.0.13.0, or 8.0.392 */
  def version(tagName: String): String =
    if (tagName.startsWith("jdk8u"))
      tagName.stripPrefix("jdk").split("-b").apply(0).replace("8u", "8.0.")
    else
      tagName.stripPrefix("jdk-")

  def osOpt(input: String): Option[(Os, String)] =
    Seq(
      "linux_"   -> Os("linux"),
      "mac_"     -> Os("darwin"),
      "windows_" -> Os("windows"),
      "aix_"     -> Os("aix")
    )
      .collectFirst {
        case (prefix, os) if input.startsWith(prefix) =>
          (os, input.stripPrefix(prefix))
      }

  def archOpt(input: String): Option[(Arch, String)] =
    Seq(
      "x64_"     -> Arch("amd64"),
      "x86-32_"  -> Arch("x86"),
      "aarch64_" -> Arch("arm64"),
      "ppc64le_" -> Arch("ppc64le"),
      "ppc64_"   -> Arch("ppc64"),
      "s390x_"   -> Arch("s390x")
    ).collectFirst {
      case (prefix, arch) if input.startsWith(prefix) =>
        (arch, input.stripPrefix(prefix))
    }

  def archiveTypeOpt(input: String): Option[(String, String)] =
    input match
      case input if input.endsWith(".zip")    => Some(("zip", input.stripSuffix(".zip")))
      case input if input.endsWith(".tar.gz") => Some(("tgz", input.stripSuffix(".tar.gz")))
      case _                                  => None

  /** OS, CPU, and archive type of a JDK archive, like
    * ibm-semeru-open-jdk_x64_linux_21.0.1_12_openj9-0.42.0.tar.gz
    */
  def assetDetailsOpt(assetName: String, javaVersion: String): Option[(Os, Arch, String)] =
    for {
      name                    <- Some(assetName).filter(_.startsWith(assetNamePrefix))
      (arch, rem)             <- archOpt(name.stripPrefix(assetNamePrefix))
      (os, rem0)              <- osOpt(rem)
      (archiveType, version0) <- archiveTypeOpt(rem0)
      // like 21.0.1_12_openj9-0.42.0, 21.0.10.1, 8u392b08_openj9-0.41.0, or 8.0.512.0
      if version0.startsWith(javaVersion) &&
      version0.lift(javaVersion.length).exists(c => c == '.' || c == '_' || c == 'u')
    } yield (os, arch, archiveType)

  private def assetNamePrefix = "ibm-semeru-open-jdk_"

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
      .filter(release => isReleaseOf(release.tagName, javaVersion))
      .toVector
      .sortBy(release => sortKey(release.tagName))

    val indices = releases0
      .flatMap { release =>
        val version      = this.version(release.tagName)
        val shortVersion = version.takeWhile(_ != '+')
        val assets       = Asset.releaseAssets(ghOrg, ghProj, ghToken, release.tagName).toVector
        val assetsByName = assets.map(asset => asset.name -> asset).toMap
        val name         = s"jdk@ibm-semeru-openj9-java$javaVersion"
        val shortName    = "jdk@ibm-semeru"
        assets.flatMap { asset =>
          assetDetailsOpt(asset.name, javaVersion).toSeq.flatMap {
            case (os, arch, archiveType) =>
              val entry = Asset.indexEntry(asset, archiveType, assetsByName)
              Seq(
                Index(os, arch, name, version, entry),
                Index(os, arch, shortName, shortVersion, entry)
              )
          }
        }
      }

    indices.foldLeft(Index.empty)(_ + _)
  }

}
