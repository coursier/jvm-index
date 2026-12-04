package coursier.jvmindex

/** Index for a given OS and CPU, written under indices/ and indices-v2/
  *
  * Its versions are expected to be already padded (see [[Index.osArchIndices]]).
  */
final case class OsArchIndex(map: Map[String, Map[String, IndexEntry]]) {
  def json: String =
    Index.renderJdks(map, _.v1Value).render(indent = 2)
  def jsonV2: String =
    Index.renderJdks(map, _.v2Value).render(indent = 2)
}
