package coursier.jvmindex

import sttp.client3.quick._
import scala.util.control.NonFatal
import Index.{Arch, Os}

object Liberica {

  final case class LibericaEntry(
    featureVersion: Int,
    interimVersion: Int,
    updateVersion: Int,
    patchVersion: Int,
    extraVersion: Int,
    buildVersion: Int,
    bitness: Int,
    os: String,
    url: String,
    sha1: Option[String],
    bundleType: String,
    packageType: String,
    architecture: String
  ) {
    lazy val sortKey = (
      featureVersion,
      interimVersion,
      updateVersion,
      patchVersion,
      extraVersion,
      buildVersion,
      // Index#+ keeps the entry on the right, so preferred archives need to come last
      packageType == preferredPackageType
    )

    // When both are available, we prefer zip archives on Windows, and tar.gz ones elsewhere,
    // that keep file permissions and symlinks, like for other JDKs
    private def preferredPackageType =
      if (os == "windows") "zip" else "tar.gz"

    // Liberica versions look like 21.0.13, 21.0.12.1 or 21.0.13.0.3
    // (feature.interim.update[.patch[.extra]])
    def jdkVersion: String = {
      val base = s"$featureVersion.$interimVersion.$updateVersion"
      if (extraVersion > 0) s"$base.$patchVersion.$extraVersion"
      else if (patchVersion > 0) s"$base.$patchVersion"
      else base
    }

    def indexOs: Os = os match {
      case "macos" => Os("darwin")
      case x       => Os(x)
    }
    def indexArchOpt = (architecture, bitness) match {
      case ("arm", 32) => Some(Arch("arm"))
      case ("arm", 64) => Some(Arch("arm64"))
      case ("x86", 32) => Some(Arch("x86"))
      case ("x86", 64) => Some(Arch("amd64"))
      // The API reports little-endian ppc64le packages as "ppc" with a 64 bitness too
      case ("ppc", 64) if url.contains("ppc64le") => Some(Arch("ppc64le"))
      case ("ppc", 64)                            => Some(Arch("ppc64"))
      case ("riscv", 64)                          => Some(Arch("riscv64"))
      case _                                      => None
    }

    def indexJdkName = bundleType match {
      case "jdk"                         => "jdk@liberica"
      case jdk if jdk.startsWith("jdk-") => "jdk@liberica" + jdk.stripPrefix("jdk")
      case x                             => s"jdk@liberica-$x"
    }

    def indexEntry = {
      val archiveType = packageType match {
        case "tar.gz" => "tgz"
        case x        => x
      }
      IndexEntry(archiveType, url, checksums = sha1.map("sha1" -> _).toMap)
    }

    def indexOpt: Option[Index] =
      if (packageType == "zip" || packageType == "tar.gz")
        indexArchOpt.map { indexArch =>
          Index(indexOs, indexArch, indexJdkName, jdkVersion, indexEntry)
        }
      else
        None
  }

  object LibericaEntry {
    def apply(obj: ujson.Obj): LibericaEntry =
      LibericaEntry(
        featureVersion = obj("featureVersion").num.toInt,
        interimVersion = obj("interimVersion").num.toInt,
        updateVersion = obj("updateVersion").num.toInt,
        patchVersion = obj("patchVersion").num.toInt,
        extraVersion = obj.value.get("extraVersion").flatMap(_.numOpt).fold(0)(_.toInt),
        buildVersion = obj("buildVersion").num.toInt,
        bitness = obj("bitness").num.toInt,
        os = obj("os").str,
        url = obj("downloadUrl").str,
        sha1 = obj.value.get("sha1").flatMap(_.strOpt).filter(_.nonEmpty),
        bundleType = obj("bundleType").str,
        packageType = obj("packageType").str,
        architecture = obj("architecture").str
      )
  }

  private[jvmindex] def userAgent =
    "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_9_5) AppleWebKit/601.7.8 (KHTML, like Gecko) Version/9.1.3 Safari/537.86.7"

  /** Gets JSON from the BellSoft API, failing if it can't be read */
  private[jvmindex] def getJson(url: sttp.model.Uri): ujson.Value = {
    System.err.println(s"Getting $url")
    val body = Http.getString(url, Map("User-Agent" -> userAgent))
    try ujson.read(body)
    catch {
      case NonFatal(e) =>
        System.err.println(s"Error parsing '${body.take(1000)}'")
        throw e
    }
  }

  def index(): Index =
    index(getJson(uri"https://api.bell-sw.com/v1/liberica/releases"))

  def index(json: ujson.Value): Index = {
    val count = json.arr.length
    System.err.println(s"Found $count elements")

    json
      .arr
      .toArray
      .map(elem => LibericaEntry(elem.obj))
      .sortBy(_.sortKey)
      .iterator
      .flatMap(_.indexOpt.iterator)
      .foldLeft(Index.empty)(_ + _)
  }

}
