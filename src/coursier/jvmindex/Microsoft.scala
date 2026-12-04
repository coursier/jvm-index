package coursier.jvmindex

import coursier.jvmindex.Index.{Arch, Os}
import org.jsoup.Jsoup
import sttp.client3.quick._

import scala.jdk.CollectionConverters.*

object Microsoft {

  // The Java 17 GA archives are named like microsoft-jdk-17.35.1-…, that is
  // feature.build.respin rather than feature.interim.update, which would sort
  // above any 17.0.x version
  private def normalizeVersion(version: String): String =
    version.split('.') match {
      case Array("17", "35", _) => "17.0.0"
      case _                    => version
    }

  private def osArchOpt(os: String, arch: String): Option[(Os, Arch)] = {
    val osOpt = os match {
      case "linux"           => Some(Os("linux"))
      case "alpine"          => Some(Os("linux-musl"))
      case "macos" | "macOS" => Some(Os("darwin"))
      case "windows"         => Some(Os("windows"))
      case _                 => None
    }
    val archOpt = arch match {
      case "x64"     => Some(Arch("amd64"))
      case "aarch64" => Some(Arch("arm64"))
      case _         => None
    }
    osOpt.zip(archOpt)
  }

  /** OS, CPU, and version of an archive URL
    *
    * URLs look like https://aka.ms/download-jdk/microsoft-jdk-21.0.5-linux-x64.tar.gz, or like
    * https://aka.ms/download-jdk/microsoft-jdk-25.0.5.1-1-linux-x64.tar.gz for re-packaged
    * archives, that are indexed under the same version as the archives they replace. A few older
    * ones also have a build number, like microsoft-jdk-11.0.14.1_1-31205-linux-x64.tar.gz, indexed
    * as 11.0.14.1.
    */
  def detailsOpt(url: String): Option[(Os, Arch, String)] =
    if (
      url.startsWith("https://aka.ms/download-jdk/microsoft-jdk-") &&
      (url.endsWith(".tar.gz") || url.endsWith(".zip"))
    ) {
      // just in case
      assert(!url.endsWith(".tar.gz.zip"))
      assert(!url.endsWith(".zip.tar.gz"))

      val elems = url
        .stripPrefix("https://aka.ms/download-jdk/microsoft-jdk-")
        .stripSuffix(".tar.gz")
        .stripSuffix(".zip")
        .split('-')
      elems match {
        case Array("debugsymbols", _*) =>
          // ignored
          None
        case Array(_, "ea", _, _) =>
          // early access builds, ignored
          None
        case Array(version, _*) if !version.contains('.') =>
          // URLs for major versions only, like microsoft-jdk-25-linux-x64.tar.gz, point to the
          // latest release of that major version, and change with each new release
          None
        case Array(version, os, arch) if osArchOpt(os, arch).nonEmpty =>
          osArchOpt(os, arch).map((os0, arch0) => (os0, arch0, version))
        case Array(version, build, os, arch)
            if build.nonEmpty && build.forall(_.isDigit) && osArchOpt(os, arch).nonEmpty =>
          osArchOpt(os, arch).map((os0, arch0) => (os0, arch0, version.takeWhile(_ != '_')))
        case _ =>
          System.err.println(s"Warning: unrecognized Microsoft JDK URL $url")
          None
      }
    }
    else
      None

  /** Archive URLs of a Microsoft OpenJDK download page, from top to bottom */
  def pageUrls(content: String): Seq[String] =
    Jsoup.parse(content)
      .select("a")
      .asScala
      .iterator
      .map(_.attr("href"))
      .filter(_.startsWith("https://aka.ms/download-jdk/"))
      .filter(!_.endsWith(".sig"))
      .filter(!_.endsWith(".msi"))
      .filter(!_.endsWith(".exe"))
      .filter(!_.endsWith(".pkg"))
      .toVector

  /** Index of the archives of Microsoft OpenJDK download pages
    *
    * @param pages
    *   URLs of each page, from top to bottom, with the pages listing the most recent releases
    *   coming last
    */
  def index(pages: Seq[Seq[String]]): Index = {
    // Pages list the most recent releases at the top, so we process URLs from the bottom to the
    // top, and the pages with the most recent releases last, so that the most recent ones win
    // when several archives have the same version (Index#+ keeps the entry on the right)
    val urls = pages.flatMap(_.reverse)
    // like https://aka.ms/download-jdk/microsoft-jdk-21.0.5-linux-x64.tar.gz.sha256sum.txt
    val checksumFileUrls = urls.filter(_.endsWith(".sha256sum.txt")).toSet
    val indices = urls.iterator.flatMap(url => detailsOpt(url).iterator.map((_, url))).map {
      case ((os, arch, ver), url) =>
        val archiveType =
          if (url.endsWith(".zip")) "zip"
          else if (url.endsWith(".tar.gz")) "tgz"
          else sys.error(s"Unexpected extension in $url")
        val entry = IndexEntry(
          archiveType,
          url,
          checksumFileUrl = Some(url + ".sha256sum.txt").filter(checksumFileUrls)
        )
        Index(os, arch, "jdk@microsoft-openjdk", normalizeVersion(ver), entry)
    }
    indices.foldLeft(Index.empty)(_ + _)
  }

  def fullIndex(): Index = {
    def list(url: String): Seq[String] = {
      System.err.println(s"Getting $url")
      pageUrls(Http.getString(uri"$url"))
    }
    val older  = list("https://learn.microsoft.com/en-us/java/openjdk/older-releases")
    val latest = list("https://learn.microsoft.com/en-us/java/openjdk/download")
    index(Seq(older, latest))
  }

}
