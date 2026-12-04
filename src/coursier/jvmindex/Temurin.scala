package coursier.jvmindex

import Index.{Arch, Os}

import scala.math.Ordering.Implicits.seqOrdering

object Temurin {

  /** Possible versions of a release in its archive names
    *
    * Tags look like jdk-17.0.9+9, jdk8u352-b08, or for respins jdk-17.0.9+9.1 or jdk8u352-b08.1.
    * Archives are named like …_17.0.9_9.tar.gz or …_8u352b08.tar.gz, without the respin suffix most
    * of the time, but we accept names with it too.
    */
  def versionsInFileName(tagName: String): Seq[String] = {
    val version0   = tagName.stripPrefix("jdk-").stripPrefix("jdk")
    val withRespin = version0.split('+') match {
      case Array(before, after) => s"${before}_$after"
      case _                    => version0
    }
    val withoutRespin = version0.split('+') match {
      case Array(before, after) => s"${before}_${after.takeWhile(_ != '.')}"
      case _                    => version0.replaceAll("(-b[0-9]+)\\.[0-9]+$", "$1")
    }
    Seq(withoutRespin, withRespin).distinct.map(_.filter(_ != '-'))
  }

  def fullIndex(ghToken: String): Index = {
    val adoptIndices = (8 to 16).map(ver => ver -> index(ghToken, ver, adopt = true))
    // Java versions are read from the repositories of the adoptium organization, rather than
    // probed one after the other, so that a missing version doesn't stop the indexing
    val temurinIndices =
      GitHub.javaVersionRepositories("adoptium", ghToken, "temurin([0-9]+)-binaries".r)
        .map(ver => ver -> index(ghToken, ver, adopt = false))

    // Temurin entries take precedence over AdoptOpenJDK ones, but AdoptOpenJDK entries are
    // kept for the platforms and versions Temurin doesn't provide (like JDK 8 on s390x, or
    // versions older than the first Temurin release). Index#+ keeps the value on the right
    // when both sides have the same entry.
    val adoptiumIndices = (adoptIndices.iterator ++ temurinIndices.iterator)
      .map(_._2)
      .map { index0 =>
        index0.mapJdkName { name =>
          val suffix = name
            .stripPrefix("jdk@adopt")
            .stripPrefix("jdk@temurin")
          "jdk@adoptium" + suffix
        }
      }

    val allIndices = adoptIndices.iterator.map(_._2) ++
      temurinIndices.iterator.map(_._2) ++
      adoptiumIndices.iterator
    allIndices.foldLeft(Index.empty)(_ + _)
  }

  def index(
    ghToken: String,
    baseVersion: Int,
    adopt: Boolean
  ): Index = {
    val ghOrg         = if (adopt) "AdoptOpenJDK" else "adoptium"
    val projectPrefix = if (adopt) "openjdk" else "temurin"
    val ghProj        = s"$projectPrefix$baseVersion-binaries"
    // Sorting releases by version, so that respins (like jdk-17.0.9+9.1) win over the
    // releases they respin (jdk-17.0.9+9), as both get the same version in the index
    val releases0 = Release.releaseIds(ghOrg, ghProj, ghToken)
      .filter(!_.prerelease)
      .toVector
      .sortBy(release => Release.tagVersionKey(release.tagName))

    def jdkName(suffix: String = ""): String =
      "jdk@" + (if (adopt) "adopt" else "temurin") + suffix

    def assetNamePrefix(jdkStr: String) = Seq(
      s"OpenJDK${baseVersion}U-${jdkStr}_",
      s"OpenJDK$baseVersion-${jdkStr}_"
    )

    def archOpt(input: String): Option[(Arch, String)] =
      Map(
        Arch("amd64")   -> "x64_",
        Arch("x86")     -> "x86-32_",
        Arch("arm64")   -> "aarch64_",
        Arch("arm")     -> "arm_",
        Arch("s390x")   -> "s390x_",
        Arch("ppc64")   -> "ppc64_",
        Arch("ppc64le") -> "ppc64le_",
        Arch("riscv64") -> "riscv64_"
      ).collectFirst {
        case (k, v) if input.startsWith(v) =>
          k -> input.stripPrefix(v)
      }

    def oses(input: String): Seq[(Os, String)] =
      if (input.startsWith("linux_"))
        Seq((Os("linux"), input.stripPrefix("linux_")))
      else if (input.startsWith("alpine-linux_")) {
        val remaining = input.stripPrefix("alpine-linux_")
        Seq(
          (Os("alpine-linux"), remaining), // deprecated, use linux-musl instead
          (Os("linux-musl"), remaining)
        )
      }
      else if (input.startsWith("mac_"))
        Seq((Os("darwin"), input.stripPrefix("mac_")))
      else if (input.startsWith("windows_"))
        Seq((Os("windows"), input.stripPrefix("windows_")))
      else if (input.startsWith("aix_"))
        Seq((Os("aix"), input.stripPrefix("aix_")))
      else
        Nil

    def archiveTypeOpt(input: String): Option[String] =
      if (input == "zip") Some("zip")
      else if (input == "tar.gz") Some("tgz")
      else None

    val prefixes =
      if (baseVersion == 8) Seq("jdk8u")
      else Seq(s"jdk-$baseVersion.", s"jdk-$baseVersion+")
    val indices = releases0
      .filter { release =>
        prefixes.exists(prefix => release.tagName.startsWith(prefix))
      }
      .flatMap { release =>
        val version0           = release.tagName.stripPrefix("jdk-").stripPrefix("jdk")
        val versionsInFileName = Temurin.versionsInFileName(release.tagName)
        val assets = Asset.releaseAssets(ghOrg, ghProj, ghToken, release.tagName).to(LazyList)
        lazy val assetsByName = assets.map(asset => asset.name -> asset).toMap
        def index(jdkName: String, assetNamePrefix: Seq[String]) = assets
          .iterator
          .filter(asset => assetNamePrefix.exists(asset.name.startsWith))
          .flatMap { asset =>
            val name0 = assetNamePrefix.foldLeft(asset.name)(_ stripPrefix _)
            for {
              (arch, rem) <- archOpt(name0).toSeq
              (os, rem0)  <- oses(rem)
              ext         <- versionsInFileName
                .map(version => "hotspot_" + version + ".")
                .find(rem0.startsWith)
                .map(rem0.stripPrefix(_))
                .toSeq
              archiveType <- archiveTypeOpt(ext).toSeq
            } yield Index(
              os,
              arch,
              jdkName,
              "1." + version0.takeWhile(c => c != '-' && c != '+' && c != '_').replace("u", ".0-"),
              Asset.indexEntry(asset, archiveType, assetsByName)
            )
          }
        def releaseIndex = index(jdkName(), assetNamePrefix("jdk"))
        def debugIndex   = index(jdkName("-debugimage"), assetNamePrefix("debugimage"))
        def testIndex    = index(jdkName("-testimage"), assetNamePrefix("testimage"))
        def jreIndex     = index(jdkName("-jre"), assetNamePrefix("jre"))
        releaseIndex ++ debugIndex ++ testIndex ++ jreIndex
      }

    indices.foldLeft(Index.empty)(_ + _)
  }

}
