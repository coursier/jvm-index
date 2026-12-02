package coursier.jvmindex

import coursier.version.Version
import Index.{Arch, Os}

final case class Index(map: Map[Os, Map[Arch, Map[String, Map[String, IndexEntry]]]]) {

  /** Renames JDKs, merging the versions of JDKs that end up with the same name
    *
    * When merging, JDKs are processed in the order of their original names, and the entries of the
    * last ones win when several of them have the same version.
    */
  def mapJdkName(f: String => String): Index =
    Index(
      Index.mapValues(map) { archMap =>
        Index.mapValues(archMap) { jdkMap =>
          jdkMap
            .toVector
            .sortBy(_._1)
            .map((name, versions) => f(name) -> versions)
            .foldLeft(Map.empty[String, Map[String, IndexEntry]]) {
              case (acc, (name, versions)) =>
                acc.updated(name, acc.get(name).fold(versions)(Index.mergeVersions(_, versions)))
            }
        }
      }
    )

  /** Merges two indices, keeping the entries of `other` when both have the same JDK version */
  def +(other: Index): Index =
    Index(Index.merge(map, other.map))

  /** The index.json content */
  def json: String =
    Index.render(padded.map, _.v1Value).render(indent = 2)

  def entries: Iterator[IndexEntry] =
    map.valuesIterator.flatMap(_.valuesIterator).flatMap(_.valuesIterator).flatMap(_.valuesIterator)

  def mapEntries(f: IndexEntry => IndexEntry): Index =
    Index(
      Index.mapValues(map)(Index.mapValues(_)(Index.mapValues(_)(Index.mapValues(_)(f))))
    )

  /** This index, with versions padded with `.0`, like in index.json (see [[Index.padVersions]]) */
  def padded: Index =
    Index(Index.mapValues(map)(Index.mapValues(_)(Index.mapValues(_)(Index.padVersions(_)))))

  /** The per-OS and CPU indices, written under indices/ and indices-v2/
    *
    * These are computed from the same padded versions as index.json, so that both have the same
    * versions, `1.` prefixes aside.
    */
  def osArchIndices: Map[(Os, Arch), OsArchIndex] =
    padded
      .map
      .toVector
      .sortBy(_._1)
      .flatMap {
        case (os, osMap) =>
          val cleanedUpOs =
            if (os == Os("alpine-linux")) Os("linux-musl")
            else os
          osMap.toVector.map {
            case (arch, osArchMap) =>
              val cleanedUp = Index.mapValues(osArchMap) { versions =>
                versions.map((version, entry) => (version.stripPrefix("1."), entry))
              }
              val cleanedUp0 = cleanedUp.map((jdkName, map) => jdkName.stripPrefix("jdk@") -> map)
              ((cleanedUpOs, arch), cleanedUp0)
          }
      }
      .groupMapReduce(_._1)(_._2)(Index.mergeMaps(_, _)(Index.mergeVersions))
      .map((k, v) => k -> OsArchIndex(v))

  def isEmpty: Boolean =
    entries.isEmpty
}

object Index {

  opaque type Os = String
  object Os:
    def apply(value: String): Os        = value
    def unapply(os: Os): Option[String] = Some(os)

    given Ordering[Os] with
      def compare(a: Os, b: Os) = a.compareTo(b)

  opaque type Arch = String
  object Arch:
    def apply(value: String): Arch          = value
    def unapply(arch: Arch): Option[String] = Some(arch)

    given Ordering[Arch] with
      def compare(a: Arch, b: Arch) = a.compareTo(b)

  def empty: Index =
    Index(Map.empty)
  def apply(
    os: Os,
    architecture: Arch,
    jdkName: String,
    jdkVersion: String,
    entry: IndexEntry
  ): Index =
    Index(Map(os -> Map(architecture -> Map(jdkName -> Map(jdkVersion -> entry)))))

  private def mapValues[K, V, W](map: Map[K, V])(f: V => W): Map[K, W] =
    map.map((k, v) => k -> f(v))

  /** Merges two maps, with `f` merging the values of keys present in both */
  private def mergeMaps[K, V](a: Map[K, V], b: Map[K, V])(f: (V, V) => V): Map[K, V] =
    b.foldLeft(a) {
      case (acc, (k, vb)) =>
        acc.updated(k, acc.get(k).fold(vb)(f(_, vb)))
    }

  /** Merges the versions of a JDK, keeping the entries on the right for versions on both sides */
  private def mergeVersions(
    a: Map[String, IndexEntry],
    b: Map[String, IndexEntry]
  ): Map[String, IndexEntry] =
    mergeMaps(a, b)((_, b0) => b0)

  private def merge(
    a: Map[Os, Map[Arch, Map[String, Map[String, IndexEntry]]]],
    b: Map[Os, Map[Arch, Map[String, Map[String, IndexEntry]]]]
  ): Map[Os, Map[Arch, Map[String, Map[String, IndexEntry]]]] =
    mergeMaps(a, b)(mergeMaps(_, _)(mergeMaps(_, _)(mergeVersions)))

  private def obj(fields: Iterable[(String, ujson.Value)]): ujson.Obj =
    ujson.Obj.from(fields)

  private def render(
    map: Map[Os, Map[Arch, Map[String, Map[String, IndexEntry]]]],
    render: IndexEntry => ujson.Value
  ): ujson.Obj =
    obj(
      map.toVector.sortBy(_._1).map { (os, osMap) =>
        os.toString -> obj(
          osMap.toVector.sortBy(_._1).map { (arch, archMap) =>
            arch.toString -> renderJdks(archMap, render)
          }
        )
      }
    )

  /** Renders JDK versions, sorting JDKs by name, and versions with [[Version]] */
  def renderJdks(
    map: Map[String, Map[String, IndexEntry]],
    render: IndexEntry => ujson.Value
  ): ujson.Obj =
    obj(
      map.toVector.sortBy(_._1).map { (jdkName, versions) =>
        jdkName -> obj(
          versions
            .toVector
            .sortBy((version, _) => (Version(version), version))
            .map((version, entry) => version -> render(entry))
        )
      }
    )

  private def maxPaddedLength = 4

  /** Pads the shortest versions of a JDK with `.0`
    *
    * The versions of a JDK don't always have the same number of components, like `17` or `17.0.1`.
    * The shorter ones are padded with `.0` to the most frequent number of components (if there are
    * as many versions with several numbers of components, the largest one is picked), up to 4
    * components. `.0` components are inserted before build metadata, like `+36_openj9-0.55.0`.
    *
    * If a padded version is already a version of the JDK (like when padding `17` to `17.0.0` while
    * `17.0.0` is there too), the entry of the version that already had that value wins.
    */
  def padVersions(map: Map[String, IndexEntry]): Map[String, IndexEntry] = {
    val versions          = map.keysIterator.map(v => v -> Version(v)).toMap
    val requiredLengthOpt = {
      val countByLength = versions.valuesIterator.toVector.groupMapReduce(_.items.length)(_ => 1)(
        _ + _
      )
      if (countByLength.size > 1)
        Some(countByLength.maxBy((length, count) => (count, length))._1.min(maxPaddedLength))
      else
        None
    }
    requiredLengthOpt match {
      case None                 => map
      case Some(requiredLength) =>
        val padded = map.toVector.map {
          case (version, entry) =>
            val missing  = requiredLength - versions(version).items.length
            val version0 =
              if (missing > 0) {
                val (base, metadata) = version.span(_ != '+')
                base + (".0" * missing) + metadata
              }
              else version
            (version0, version, entry)
        }
        padded
          .groupBy(_._1)
          .map {
            case (version, Seq((_, _, entry))) => version -> entry
            case (version, candidates)         =>
              val retained = candidates
                .find(_._2 == version)
                .getOrElse(candidates.maxBy(c => versions(c._2)))
              System.err.println(
                s"Warning: versions ${candidates.map(_._2).sorted.mkString(", ")} all become " +
                  s"$version once padded, keeping the entry of ${retained._2}"
              )
              version -> retained._3
          }
    }
  }
}
