package coursier.jvmindex

import Index.{Arch, Os}

object GraalvmLegacy {

  private def ghOrg  = "graalvm"
  private def ghProj = "graalvm-ce-builds"

  private def javaVersions = Seq("8", "11", "16", "17", "19")

  /** @param releases
    *   tags of the releases of graalvm/graalvm-ce-builds, see [[Graalvm.releases]]
    */
  def fullIndex(releases: Seq[String], ghToken: String): Index =
    // Each release has archives for several Java versions: its assets are fetched once, and
    // looked at for each Java version
    releases
      .filter(_.startsWith("vm-"))
      .flatMap { tagName =>
        val assets = Asset.releaseAssets(ghOrg, ghProj, ghToken, tagName).toVector
        javaVersions.map(v => index(tagName, assets, v))
      }
      .foldLeft(Index.empty)(_ + _)

  def index(
    tagName: String,
    assets: Seq[Asset],
    javaVersion: String
  ): Index = {

    val javaVersionInName0 = javaVersion != "8"
    val name               =
      if (javaVersionInName0)
        s"jdk@graalvm-java$javaVersion"
      else
        "jdk@graalvm"

    val assetNamePrefix = s"graalvm-ce-java$javaVersion-"

    def osOpt(input: String): Option[(Os, String)] =
      if (input.startsWith("linux-"))
        Some((Os("linux"), input.stripPrefix("linux-")))
      else if (input.startsWith("darwin-"))
        Some((Os("darwin"), input.stripPrefix("darwin-")))
      else if (input.startsWith("windows-"))
        Some((Os("windows"), input.stripPrefix("windows-")))
      else
        None

    def archOpt(input: String): Option[(Arch, String)] =
      if (input.startsWith("amd64-"))
        Some((Arch("amd64"), input.stripPrefix("amd64-")))
      else if (input.startsWith("aarch64-"))
        Some((Arch("arm64"), input.stripPrefix("aarch64-")))
      else
        None

    def archiveTypeOpt(input: String): Option[String] =
      if (input == "zip") Some("zip")
      else if (input == "tar.gz") Some("tgz")
      else None

    val indices = {
      val version      = tagName.stripPrefix("vm-")
      val assetsByName = assets.map(asset => asset.name -> asset).toMap
      assets
        .filter(asset => asset.name.startsWith(assetNamePrefix))
        .flatMap { asset =>
          val name0 = asset.name.stripPrefix(assetNamePrefix)
          val opt   = for {
            (os, rem)    <- osOpt(name0)
            (arch, rem0) <- archOpt(rem)
            ext          <- Some(rem0)
              .filter(_.startsWith(version + "."))
              .map(_.stripPrefix(version + "."))
            archiveType <- archiveTypeOpt(ext)
          } yield Index(
            os,
            arch,
            name,
            version,
            Asset.indexEntry(asset, archiveType, assetsByName)
          )
          opt.toSeq
        }
    }

    indices.foldLeft(Index.empty)(_ + _)
  }

}
