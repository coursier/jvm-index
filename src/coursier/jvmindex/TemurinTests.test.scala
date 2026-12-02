package coursier.jvmindex

import scala.math.Ordering.Implicits.seqOrdering

class TemurinTests extends munit.FunSuite {

  test("versions in file names") {
    assertEquals(Temurin.versionsInFileName("jdk-17.0.9+9"), Seq("17.0.9_9"))
    assertEquals(Temurin.versionsInFileName("jdk-17.0.9+9.1"), Seq("17.0.9_9", "17.0.9_9.1"))
    assertEquals(Temurin.versionsInFileName("jdk-21+35"), Seq("21_35"))
    assertEquals(Temurin.versionsInFileName("jdk8u352-b08"), Seq("8u352b08"))
    assertEquals(Temurin.versionsInFileName("jdk8u352-b08.1"), Seq("8u352b08", "8u352b08.1"))
  }

  test("respins come after the releases they respin") {
    assertEquals(
      Seq("jdk-17.0.9+9.1", "jdk-17.0.10+7", "jdk-17.0.9+9").sortBy(Release.tagVersionKey),
      Seq("jdk-17.0.9+9", "jdk-17.0.9+9.1", "jdk-17.0.10+7")
    )
    assertEquals(
      Seq("jdk8u362-b09", "jdk8u352-b08.1", "jdk8u352-b08").sortBy(Release.tagVersionKey),
      Seq("jdk8u352-b08", "jdk8u352-b08.1", "jdk8u362-b09")
    )
  }
}
