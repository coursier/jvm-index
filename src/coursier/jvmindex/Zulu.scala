package coursier.jvmindex

import Index.{Arch, Os}
import sttp.client3.quick.*

import scala.math.Ordering.Implicits.seqOrdering

/** Azul Zulu JDKs and JREs, from the Azul metadata API
  *
  * See https://api.azul.com/metadata/v1/docs/swagger. Unlike the older v1.0 "bundles" API, this API
  * says which packages are CRaC builds, have JavaFX bundled, target soft-float ARM, are compact
  * profiles, etc., that we don't want to index as standard Zulu JDKs.
  */
object Zulu {

  /** A Zulu package, as returned by the metadata API */
  final case class Package(
    name: String,
    url: String,
    os: String,
    libCType: Option[String],
    arch: String,
    hwBitness: Int,
    abi: String,
    archiveType: String,
    packageType: String,
    features: Set[String],
    javafxBundled: Boolean,
    cracSupported: Boolean,
    javaVersion: Seq[Int],
    distroVersion: Seq[Int],
    sha256: Option[String]
  ) {

    def indexOsOpt: Option[Os] = (os, libCType) match {
      case ("linux", Some("musl")) => Some(Os("linux-musl"))
      case ("linux", _)            => Some(Os("linux"))
      case ("macos", _)            => Some(Os("darwin"))
      case ("windows", _)          => Some(Os("windows"))
      case _                       => None
    }

    def indexArchOpt: Option[Arch] = (arch, hwBitness, abi) match {
      case ("x86", 64, _)            => Some(Arch("amd64"))
      case ("x86", 32, _)            => Some(Arch("x86"))
      case ("arm", 64, _)            => Some(Arch("arm64"))
      case ("arm", 32, "hard-float") =>
        // soft-float builds can't run on the hard-float systems (like Raspberry Pi OS) that
        // the other arm JDKs target
        Some(Arch("arm"))
      case ("ppc", 64, _) => Some(Arch("ppc64"))
      case _              => None
    }

    def indexArchiveTypeOpt: Option[String] = archiveType match {
      case "tar.gz" => Some("tgz")
      case "zip"    => Some("zip")
      case _        => None
    }

    def indexJdkNameOpt: Option[String] = packageType match {
      case "jdk" => Some("jdk@zulu")
      case "jre" => Some("jdk@zulu-jre")
      case _     => None
    }

    /** Whether this is a standard JDK or JRE, rather than a variant of one
      *
      * Excludes CRaC builds, builds with JavaFX, compact profiles (missing parts of the Java SE
      * API), and anything else with unknown features.
      */
    def isStandard: Boolean =
      !javafxBundled && !cracSupported && features.subsetOf(Package.standardFeatures)

    /** Headless or C2-only builds, used only if there's no other build of a Java version */
    def isLessPreferred: Boolean =
      features.contains("headless") || name.contains("-c2-")

    /** Version in the index
      *
      * Like `21.0.5`, or `21.0.5.1` for releases with more components. Trailing zeros past the 3rd
      * component are dropped.
      */
    def indexVersion: String = {
      val trimmed = javaVersion.reverse.dropWhile(_ == 0).reverse
      (trimmed ++ Seq.fill(3 - trimmed.length)(0)).mkString(".")
    }

    /** Index#+ keeps the entry on the right, so preferred packages need to come last */
    def sortKey: (Seq[Int], Boolean, Seq[Int]) =
      (javaVersion, !isLessPreferred, distroVersion)

    def indexOpt: Option[Index] =
      for {
        os          <- indexOsOpt
        arch        <- indexArchOpt
        archiveType <- indexArchiveTypeOpt
        // like for other JDKs, zip archives on Windows, and tar.gz ones elsewhere
        if (archiveType == "zip") == (os == Os("windows"))
        jdkName <- indexJdkNameOpt
        if isStandard
      } yield Index(
        os,
        arch,
        jdkName,
        indexVersion,
        IndexEntry(archiveType, url, checksums = sha256.map("sha256" -> _).toMap)
      )
  }

  object Package {
    def standardFeatures: Set[String] = Set("jdk", "headfull", "headless", "crs_supported")

    def apply(obj: ujson.Value): Package =
      Package(
        name = obj("name").str,
        url = obj("download_url").str,
        os = obj("os").str,
        libCType = obj.obj.get("lib_c_type").flatMap(_.strOpt),
        arch = obj("arch").str,
        hwBitness = obj("hw_bitness").num.toInt,
        abi = obj.obj.get("abi").flatMap(_.strOpt).getOrElse("any"),
        archiveType = obj("archive_type").str,
        packageType = obj("java_package_type").str,
        features = obj.obj.get("java_package_features").flatMap(_.arrOpt).fold(Set.empty)(
          _.map(_.str).toSet
        ),
        javafxBundled = obj.obj.get("javafx_bundled").flatMap(_.boolOpt).getOrElse(false),
        cracSupported = obj.obj.get("crac_supported").flatMap(_.boolOpt).getOrElse(false),
        javaVersion = obj("java_version").arr.map(_.num.toInt).toSeq,
        distroVersion = obj("distro_version").arr.map(_.num.toInt).toSeq,
        sha256 = obj.obj.get("sha256_hash").flatMap(_.strOpt).filter(_.nonEmpty)
      )
  }

  private def fields = Seq(
    "os",
    "lib_c_type",
    "arch",
    "hw_bitness",
    "abi",
    "archive_type",
    "java_package_type",
    "java_package_features",
    "javafx_bundled",
    "crac_supported",
    "distro_version",
    "sha256_hash"
  )

  /** All GA packages of Zulu Community, with a given archive type */
  private def packages(archiveType: String): Seq[Package] = {
    val pageSize                       = 1000
    def page(n: Int): Seq[ujson.Value] = {
      val url =
        uri"https://api.azul.com/metadata/v1/zulu/packages/?archive_type=$archiveType&release_status=ga&availability_types=CA&page=$n&page_size=$pageSize&include_fields=${fields.mkString(",")}"
      System.err.println(s"Getting $url")
      val resp = Http.send(quickRequest.get(url))
      if (resp.code.code == 404)
        // Pages past the last one return a 404 error
        Nil
      else if (resp.code.isSuccess)
        ujson.read(resp.body).arr.toSeq
      else
        sys.error(s"Got status code ${resp.code} for $url")
    }
    Iterator.from(1)
      .map(page)
      .takeWhile(_.nonEmpty)
      .flatMap(_.iterator)
      .map(Package(_))
      .toVector
  }

  def index(packages: Seq[Package]): Index = {
    val index0 = packages
      .sortBy(_.sortKey)
      .iterator
      .flatMap(_.indexOpt.iterator)
      .foldLeft(Index.empty)(_ + _)
    for (entry <- index0.entries if entry.checksums.isEmpty)
      Warnings.add(s"no checksum found for ${entry.url}")
    index0
  }

  def index(): Index = {
    val all = packages("tar.gz") ++ packages("zip")
    System.err.println(s"Found ${all.length} Zulu packages")
    index(all)
  }
}
