package coursier.jvmindex

import sttp.client3.quick._

import scala.util.control.NonFatal

object Checksums {

  /** Length of the hex-encoded checksums of the supported checksum types */
  val hexLengths: Map[String, Int] =
    Map("md5" -> 32, "sha1" -> 40, "sha256" -> 64, "sha512" -> 128)

  private def isHex(value: String): Boolean =
    value.forall(c =>
      (c >= '0' && c <= '9') ||
      (c >= 'a' && c <= 'f') ||
      (c >= 'A' && c <= 'F')
    )

  /** Checksum type of a hex-encoded checksum, inferred from its length */
  def checksumTypeOpt(hex: String): Option[String] =
    if (isHex(hex))
      hexLengths.collectFirst {
        case (checksumType, length) if length == hex.length => checksumType
      }
    else
      None

  /** Validates checksums, normalizing them to lowercase
    *
    * Checksums with an unsupported type, or that aren't hex-encoded values with the length expected
    * for their type, are dropped, with a warning.
    */
  def validate(checksums: Map[String, String], context: => String): Map[String, String] =
    checksums.flatMap { (checksumType0, value0) =>
      val checksumType = checksumType0.toLowerCase
      val value        = value0.trim.toLowerCase
      if (isHex(value) && hexLengths.get(checksumType).contains(value.length))
        Some(checksumType -> value)
      else {
        System.err.println(
          s"Warning: ignoring invalid $checksumType0 checksum '$value0' of $context"
        )
        None
      }
    }

  /** Parses a GitHub digest, like `sha256:…` */
  def fromGitHubDigest(digest: String): Map[String, String] =
    digest.split(":", 2) match {
      case Array(checksumType, value) =>
        validate(Map(checksumType -> value), s"GitHub digest '$digest'")
      case _ =>
        System.err.println(s"Warning: ignoring malformed GitHub digest '$digest'")
        Map.empty
    }

  /** Parses the content of a checksum file
    *
    * Checksum files contain either just a checksum, or a checksum followed by a file name, like
    * `sha256sum` outputs.
    */
  def parseChecksumFile(content: String): Option[(String, String)] = {
    val hex = content.trim.takeWhile(!_.isWhitespace).toLowerCase
    checksumTypeOpt(hex).map(_ -> hex)
  }

  /** Downloads a checksum file, and parses its content
    *
    * Transient errors are retried a few times. Entries whose checksum can't be read are still
    * indexed, but without a checksum, with a warning.
    */
  def fetch(checksumFileUrl: String): Map[String, String] = {
    val res: Either[String, Map[String, String]] =
      try {
        val resp = Http.send(quickRequest.get(uri"$checksumFileUrl"))
        if (resp.code.isSuccess)
          parseChecksumFile(resp.body).toMap match {
            case m if m.isEmpty => Left("no checksum found")
            case m              => Right(m)
          }
        else
          Left(s"got status code ${resp.code}")
      }
      catch {
        case NonFatal(e) =>
          Left(s"error: $e")
      }
    res.left.foreach { error =>
      System.err.println(s"Warning: no checksum for $checksumFileUrl ($error)")
    }
    res.getOrElse(Map.empty)
  }

  /** Reads the checksums from v2 indices, keyed by archive URL */
  def fromV2Indices(dir: os.Path): Map[String, Map[String, String]] =
    if (os.isDir(dir))
      os.list(dir)
        .filter(_.last.endsWith(".json"))
        .iterator
        .flatMap { file =>
          for {
            versions <- ujson.read(os.read(file)).obj.valuesIterator
            entry    <- versions.obj.valuesIterator
            checksums = entry("checksums").obj.view.mapValues(_.str).toMap
            if checksums.nonEmpty
          } yield entry("url").str -> checksums
        }
        .toMap
    else
      Map.empty

  /** Fills the checksums of entries that only have a checksum file URL
    *
    * Checksums are taken from `known` (keyed by archive URL) if they're there, and are downloaded
    * otherwise.
    */
  def resolve(index: Index, known: Map[String, Map[String, String]]): Index = {
    val toResolve = index.entries
      .filter(_.checksums.isEmpty)
      .flatMap(e => e.checksumFileUrl.map(e.url -> _))
      .toVector
      // the same archive could be listed with different checksum files, only get one of them
      .distinctBy(_._1)
    val (alreadyKnown, toFetch) = toResolve.partition((url, _) => known.contains(url))
    System.err.println(
      s"Found ${alreadyKnown.length} already known checksums, fetching ${toFetch.length} checksum files"
    )

    val fetched = Parallel
      .map(toFetch, "checksums", 16) { (url, checksumFileUrl) =>
        url -> fetch(checksumFileUrl)
      }
      .toMap

    val checksums = alreadyKnown.map((url, _) => url -> known(url)).toMap ++ fetched
    index.mapEntries { entry =>
      val checksums0 =
        if (entry.checksums.isEmpty) checksums.getOrElse(entry.url, Map.empty)
        else entry.checksums
      entry.copy(checksums = validate(checksums0, entry.url))
    }
  }
}
