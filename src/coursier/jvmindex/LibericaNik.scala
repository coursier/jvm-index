package coursier.jvmindex

import sttp.client3.quick._
import Index.{Arch, Os}

object LibericaNik {

  final case class LibericaNikEntry(
    version: String,
    jdkVersion: String,
    bitness: Int,
    os: String,
    url: String,
    sha1: Option[String],
    bundleType: String,
    packageType: String,
    architecture: String
  ) {
    lazy val sortKey = (
      coursier.version.Version(version),
      coursier.version.Version(jdkVersion),
      // Index#+ keeps the entry on the right, so preferred archives need to come last
      packageType == preferredPackageType
    )

    // When both are available, we prefer zip archives on Windows, and tar.gz ones elsewhere,
    // that keep file permissions and symlinks, like for other JDKs
    private def preferredPackageType =
      if (os == "windows") "zip" else "tar.gz"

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
      case "core"     => "jdk@liberica-nik-core"
      case "standard" => "jdk@liberica-nik"
      case "full"     => "jdk@liberica-nik-full"
      case x          => s"jdk@liberica-nik-$x"
    }

    def indexEntry = {
      val archiveType = packageType match {
        case "tar.gz" => "tgz"
        case x        => x
      }
      IndexEntry(archiveType, url, checksums = sha1.map("sha1" -> _).toMap)
    }

    def indexOpt: Option[Index] =
      if packageType == "zip" || packageType == "tar.gz" then
        indexArchOpt.map { indexArch =>
          Index(indexOs, indexArch, indexJdkName, jdkVersion.takeWhile(_ != '+'), indexEntry)
        }
      else
        None
  }

  object LibericaNikEntry {
    def apply(obj: ujson.Obj): Option[LibericaNikEntry] =
      val jdkVersionOpt = obj("components")
        .arr
        .filter(_.obj("component").str == "liberica")
        .headOption
        .map(_.obj("version").str)

      jdkVersionOpt.map { jdkVersion =>
        LibericaNikEntry(
          version = obj("version").str.split('+').head,
          jdkVersion = jdkVersion,
          bitness = obj("bitness").num.toInt,
          os = obj("os").str,
          url = obj("downloadUrl").str,
          sha1 = obj.value.get("sha1").flatMap(_.strOpt).filter(_.nonEmpty),
          bundleType = obj("bundleType").str,
          packageType = obj("packageType").str,
          architecture = obj("architecture").str
        )
      }
  }

  def index(): Index =
    index(Liberica.getJson(uri"https://api.bell-sw.com/v1/nik/releases"))

  def index(json: ujson.Value): Index = {
    val count = json.arr.length
    System.err.println(s"Found $count elements")

    json
      .arr
      .toArray
      .flatMap(elem => LibericaNikEntry(elem.obj).toSeq)
      .sortBy(_.sortKey)
      .iterator
      .flatMap(_.indexOpt.iterator)
      .foldLeft(Index.empty)(_ + _)
  }

}
