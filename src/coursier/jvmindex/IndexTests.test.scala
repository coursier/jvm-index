package coursier.jvmindex

import Index.{Arch, Os}

class IndexTests extends munit.FunSuite {

  private def entry(name: String) = IndexEntry("tgz", s"https://example.com/$name.tar.gz")

  private def padded(versions: String*): Map[String, String] =
    Index
      .padVersions(versions.map(v => v -> entry(v)).toMap)
      .map((k, v) => k -> v.url.stripPrefix("https://example.com/").stripSuffix(".tar.gz"))

  test("pad shorter versions") {
    assertEquals(
      padded("17", "17.0.1", "17.0.2"),
      Map("17.0.0" -> "17", "17.0.1" -> "17.0.1", "17.0.2" -> "17.0.2")
    )
  }

  test("don't pad versions with the same length") {
    assertEquals(padded("21", "25"), Map("21" -> "21", "25" -> "25"))
  }

  test("pad before build metadata") {
    assertEquals(
      padded("25+36_openj9-0.55.0", "25.0.1+8_openj9-0.56.0", "25.0.2+10_openj9-0.57.0").keySet,
      Set("25.0.0+36_openj9-0.55.0", "25.0.1+8_openj9-0.56.0", "25.0.2+10_openj9-0.57.0")
    )
  }

  test("break ties towards the longest versions") {
    assertEquals(padded("1.16", "1.16.0.1").keySet, Set("1.16.0.0", "1.16.0.1"))
    assertEquals(padded("1.16.0.1", "1.16").keySet, Set("1.16.0.0", "1.16.0.1"))
  }

  test("pad to 4 components at most") {
    assertEquals(
      padded("1.27", "1.27.0.1.1", "1.27.0.2.1").keySet,
      Set("1.27.0.0", "1.27.0.1.1", "1.27.0.2.1")
    )
  }

  test("keep the entry of an existing version when padding gives the same version") {
    assertEquals(
      padded("21", "21.0.0", "21.0.1"),
      Map("21.0.0" -> "21.0.0", "21.0.1" -> "21.0.1")
    )
  }

  test("index.json and per-OS / CPU indices have the same versions") {
    val index = Seq("1.27.0.1.1", "1.27.0.2.1", "1.27.0.1")
      .map(v => Index(Os("linux"), Arch("amd64"), "jdk@temurin", v, entry(v)))
      .foldLeft(Index.empty)(_ + _)
    val fromIndexJson = ujson.read(index.json)("linux")("amd64")("jdk@temurin").obj.keySet
      .map(_.stripPrefix("1."))
    val fromOsArchIndex =
      ujson.read(index.osArchIndices((Os("linux"), Arch("amd64"))).json)("temurin").obj.keySet
    assertEquals(fromOsArchIndex, fromIndexJson.toSet)
  }

  test("entries on the right win when merging") {
    val a = Index(Os("linux"), Arch("amd64"), "jdk@temurin", "1.17.0.1", entry("a"))
    val b = Index(Os("linux"), Arch("amd64"), "jdk@temurin", "1.17.0.1", entry("b"))
    assertEquals((a + b).entries.toList, List(entry("b")))
    assertEquals((b + a).entries.toList, List(entry("a")))
  }

  test("JDKs renamed to the same name are merged") {
    val index =
      Index(Os("linux"), Arch("amd64"), "jdk@adopt", "1.16.0.0", entry("adopt-16")) +
        Index(Os("linux"), Arch("amd64"), "jdk@adopt", "1.11.0.1", entry("adopt-11")) +
        Index(Os("linux"), Arch("amd64"), "jdk@temurin", "1.11.0.1", entry("temurin-11"))
    val renamed = index.mapJdkName(_ => "jdk@adoptium")
    assertEquals(
      renamed.map(Os("linux"))(Arch("amd64")),
      Map(
        "jdk@adoptium" -> Map(
          "1.16.0.0" -> entry("adopt-16"),
          "1.11.0.1" -> entry("temurin-11")
        )
      )
    )
  }

  test("isEmpty") {
    assert(Index.empty.isEmpty)
    assert(Index(Map(Os("linux") -> Map(Arch("amd64") -> Map("jdk@zulu" -> Map())))).isEmpty)
    assert(!Index(Os("linux"), Arch("amd64"), "jdk@zulu", "17", entry("17")).isEmpty)
  }
}
