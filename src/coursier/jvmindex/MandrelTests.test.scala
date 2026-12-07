package coursier.jvmindex

class MandrelTests extends munit.FunSuite {

  private def notes(versions: String) =
    s"This is a Mandrel release, using the standard OpenJDK project release of $versions."

  test("update versions") {
    assertEquals(
      Mandrel.jdkVersions(notes("jdk 21.0.13+9-LTS and jdk 25+36-LTS")),
      Some(Map("21" -> "21.0.13", "25" -> "25.0.0"))
    )
  }

  test("GA versions") {
    assertEquals(Mandrel.jdkVersions(notes("[JDK 24](https://…)")), Some(Map("24" -> "24.0.0")))
  }

  test("both update and GA versions") {
    assertEquals(
      Mandrel.jdkVersions(notes("jdk 21.0.6+7-LTS and jdk 24")),
      Some(Map("21" -> "21.0.6", "24" -> "24.0.0"))
    )
  }

  test("legacy release notes") {
    assertEquals(Mandrel.jdkVersions(notes("jdk11u and jdk17u")), None)
  }

  test("release notes without JDK versions") {
    intercept[RuntimeException](Mandrel.jdkVersions("Nothing about JDKs here"))
  }
}
