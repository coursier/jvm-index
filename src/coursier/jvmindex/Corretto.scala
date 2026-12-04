package coursier.jvmindex

import sttp.client3.quick._
import Index.{Arch, Os}

/*
- Latest Corretto binaries are listed at https://docs.aws.amazon.com/corretto/
  - Previous tags for various JDK versions are in GitHub
    - See all Corretto JDK versions: https://github.com/orgs/corretto/repositories?q=corretto,
    - See all tag names for a given JDK version: e.g. https://github.com/corretto/corretto-17/releases
  - In GitHub releases, artefacts are stored as links to downloads on the Corretto website:
    - e.g. https://corretto.aws/downloads/resources/17.0.6.10.1/amazon-corretto-17.0.6.10.1-linux-x64.tar.gz
- Based on this, we used a mix of approaches based on e.g. Graalvm (GitHub path) and Zulu (try combinations of downloads)
  - 1. use GitHub to get the tag names for a given JDK version
  - 2. Make HEAD requests to the Corretto site, to check for valid combinations
  - This lets us verify downloads are valid
    - Invalid combinations give HTTP 403 (or 301 and a redirect, for GET requests)
    - Valid combinations give HTTP 200
 */
object Corretto {

  final case class CorrettoParams(
    indexOs: Os,
    indexArch: Arch,
    indexArchiveType: String
  ) {
    lazy val os = indexOs match {
      case Os("linux-musl") => "alpine-linux"
      case Os("darwin")     => "macosx"
      case x                => x
    }

    lazy val ext = indexArchiveType match {
      case "tgz" => "tar.gz"
      case x     => x
    }

    lazy val arch = indexArch match {
      case Arch("arm64") => "aarch64"
      case Arch("amd64") => "x64"
      case _             => ???
    }

    lazy val jdk = indexOs match {
      case Os("windows") => "-jdk"
      case _             => ""
    }

    // linux-musl archives are also listed under the deprecated alpine-linux OS
    private def indexOses: Seq[Os] =
      if (indexOs == Os("linux-musl")) Seq(Os("alpine-linux"), indexOs)
      else Seq(indexOs)

    def index(jdkTagVersion: String, entry: IndexEntry): Index =
      indexOses
        .map(os => Index(os, indexArch, "jdk@corretto", jdkTagVersion, entry))
        .foldLeft(Index.empty)(_ + _)
  }

  private val backQuotedHexRegex = "`([0-9a-fA-F]+)`".r

  // Release descriptions have a table listing the downloads, with their checksums, like
  // |[Linux x64](…)|JDK|[amazon-corretto-….tar.gz](https://corretto.aws/…/amazon-corretto-….tar.gz)|`md5` /<br /> `sha256`|[Download](….sig)|
  // Older releases only list MD5 checksums, and the oldest ones don't list checksums at all.
  private def checksums(description: String, url: String): Map[String, String] =
    description
      .linesIterator
      .find(_.contains(s"($url)"))
      .iterator
      .flatMap(backQuotedHexRegex.findAllMatchIn(_))
      .map(_.group(1))
      .flatMap(hex => Checksums.checksumTypeOpt(hex).map(_ -> hex))
      .toMap

  // Java versions are read from the repositories of the corretto organization, rather than
  // probed one after the other, so that a missing version doesn't stop the indexing
  def fullIndex(ghToken: String): Index =
    GitHub.javaVersionRepositories("corretto", ghToken, "corretto-([0-9]+)".r)
      .map(v => index(ghToken, v.toString))
      .foldLeft(Index.empty)(_ + _)

  def index(
    ghToken: String,
    javaVersion: String
  ): Index = {
    val ghOrg     = "corretto"
    val ghProj    = s"corretto-$javaVersion"
    val releases0 = Release.releaseIds(ghOrg, ghProj, ghToken, withDescription = true)
      .filter(!_.prerelease)

    // See https://github.com/corretto/corretto-17/releases/tag/17.0.6.10.1 for os/cpu combinations
    val oses      = Seq(Os("darwin"), Os("linux"), Os("windows"), Os("linux-musl"))
    val cpus      = Seq(Arch("amd64"), Arch("arm64"))
    val allParams = for {
      os  <- oses
      cpu <- cpus
      ext = if (os == Os("windows")) "zip" else "tgz"
    } yield CorrettoParams(os, cpu, ext)

    val candidates = releases0.toVector.flatMap(release => allParams.map(release -> _))

    Parallel
      .map(candidates, s"corretto-$javaVersion", 8) { (release, params) =>
        // url is like:
        // https://corretto.aws/downloads/resources/17.0.4.9.1/amazon-corretto-17.0.4.9.1-alpine-linux-x64.tar.gz
        val url: sttp.model.Uri =
          uri"https://corretto.aws/downloads/resources/${release.tagName}/amazon-corretto-${release.tagName}-${params.os}-${params.arch}${params.jdk}.${params.ext}"
        // Http.exists fails on unexpected errors (like 5xx ones that persist), so that
        // existing archives don't silently disappear from the index
        if (Http.exists(url)) {
          System.err.println(s"Valid url: $url")
          params.index(
            jdkTagVersion = release.tagName,
            entry = IndexEntry(
              params.indexArchiveType,
              url.toString,
              checksums = checksums(release.description, url.toString)
            )
          )
        }
        else {
          System.err.println(s"Invalid url: $url")
          Index.empty
        }
      }
      .foldLeft(Index.empty)(_ + _)
  }
}
