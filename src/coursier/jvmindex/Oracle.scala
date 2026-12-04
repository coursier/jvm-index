package coursier.jvmindex

import sttp.client3.quick._
import Index.{Arch, Os}

import java.time.{LocalDate, ZoneOffset}
import java.time.temporal.ChronoUnit

object Oracle {

  private def minJavaVersion = 21

  /** Most recent Java version that might be released at a given date
    *
    * Java feature releases ship every 6 months, in March and September (Java 21 in September 2023,
    * Java 22 in March 2024, etc.). We look one version further, in case a release ships earlier
    * than expected.
    */
  def maxJavaVersion(date: LocalDate): Int = {
    val java21Release = LocalDate.of(2023, 9, 1)
    val months        = ChronoUnit.MONTHS.between(java21Release, date).max(0L)
    (minJavaVersion + months / 6 + 1).toInt
  }

  final case class Params(
    indexOs: Os,
    indexArch: Arch,
    indexJdkName: String,
    jdkVersion: String,
    indexArchiveType: String
  ) {
    lazy val url: sttp.model.Uri =
      uri"https://download.oracle.com/$indexJdkName/$jdkVersion/latest/$jdkName-${jdkVersion}_$os-${indexArch}_bin.$ext"

    lazy val jdkName = indexJdkName match {
      case "java"    => "jdk"
      case "graalvm" => "graalvm-jdk"
    }

    lazy val os = indexOs match {
      case Os("linux")   => "linux"
      case Os("darwin")  => "macos"
      case Os("windows") => "windows"
      case x             => x
    }

    lazy val arch = indexArch match {
      case Arch("aarch64") => Arch("arm64")
      case Arch("x64")     => Arch("amd64")
      case _               => ???
    }

    lazy val ext = indexArchiveType match {
      case "tgz" => "tar.gz"
      case x     => x
    }

    def index(url: String) =
      // Archives behind these URLs change with each new release, so we always get their
      // checksums afresh, rather than letting Checksums.resolve re-use already known ones
      val entry = IndexEntry(indexArchiveType, url, checksums = Checksums.fetch(url + ".sha256"))
      Index(indexOs, arch, s"jdk@$indexJdkName-oracle", jdkVersion, entry)
  }

  def index(): Index = {
    val oses      = Seq(Os("darwin"), Os("linux"), Os("windows"))
    val maxJdk    = maxJavaVersion(LocalDate.now(ZoneOffset.UTC))
    val jdks      = (minJavaVersion to maxJdk).map(_.toString)
    val jdkNames  = Seq("java", "graalvm")
    val allParams = for {
      os      <- oses
      cpu     <- if (os == Os("windows")) Seq(Arch("x64")) else Seq(Arch("x64"), Arch("aarch64"))
      jdk     <- jdks
      jdkName <- jdkNames
      ext = if (os == Os("windows")) "zip" else "tgz"
    } yield Params(os, cpu, jdkName, jdk, ext)

    allParams
      .map { params =>
        val resp = quickRequest.get(params.url)
          .followRedirects(false) // invalid URL => 301 + redirect to 200; keep the 301
          .response(ignore)       // don't download and hang on 200s
          .send(backend)

        if (resp.code.isSuccess) {
          System.err.println(s"Valid url (status code ${resp.code}): ${params.url}")
          params.index(params.url.toString)
        }
        else {
          System.err.println(s"Invalid url (status code ${resp.code}): ${params.url}")
          Index.empty
        }
      }
      .filter(_ != Index.empty)
      .foldLeft(Index.empty)(_ + _)
  }

}
