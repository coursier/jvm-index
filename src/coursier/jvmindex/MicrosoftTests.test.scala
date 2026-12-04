package coursier.jvmindex

import Index.{Arch, Os}

class MicrosoftTests extends munit.FunSuite {

  private def url(name: String) = s"https://aka.ms/download-jdk/microsoft-jdk-$name"

  test("archive URLs") {
    assertEquals(
      Microsoft.detailsOpt(url("21.0.5-linux-x64.tar.gz")),
      Some((Os("linux"), Arch("amd64"), "21.0.5"))
    )
    assertEquals(
      Microsoft.detailsOpt(url("25.0.5.1-1-alpine-aarch64.tar.gz")),
      Some((Os("linux-musl"), Arch("arm64"), "25.0.5.1"))
    )
    assertEquals(
      Microsoft.detailsOpt(url("17.35.1-macOS-aarch64.tar.gz")),
      Some((Os("darwin"), Arch("arm64"), "17.35.1"))
    )
    assertEquals(
      Microsoft.detailsOpt(url("11.0.14.1_1-31205-windows-x64.zip")),
      Some((Os("windows"), Arch("amd64"), "11.0.14.1"))
    )
    assertEquals(Microsoft.detailsOpt(url("11.0.14.9.1-ea-macOS-aarch64.tar.gz")), None)
    assertEquals(Microsoft.detailsOpt(url("25-linux-x64.tar.gz")), None)
    assertEquals(Microsoft.detailsOpt(url("debugsymbols-25.0.5.1-1-linux-x64.tar.gz")), None)
    assertEquals(Microsoft.detailsOpt(url("21.0.5-linux-x64.tar.gz.sha256sum.txt")), None)
  }

  test("most recent releases win") {
    val older    = Seq(url("25.0.5.1-linux-x64.tar.gz"), url("17.35.1-linux-x64.tar.gz"))
    val latest   = Seq(url("25.0.5.1-1-linux-x64.tar.gz"), url("17.0.0-linux-x64.tar.gz"))
    val versions = Microsoft.index(Seq(older, latest))
      .map(Os("linux"))(Arch("amd64"))("jdk@microsoft-openjdk")
      .map((k, v) => k -> v.url)
    assertEquals(
      versions,
      Map(
        "25.0.5.1" -> url("25.0.5.1-1-linux-x64.tar.gz"),
        "17.0.0"   -> url("17.0.0-linux-x64.tar.gz")
      )
    )
  }
}
