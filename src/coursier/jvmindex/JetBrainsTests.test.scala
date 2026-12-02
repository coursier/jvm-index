package coursier.jvmindex

class JetBrainsTests extends munit.FunSuite {
  test("URLs in release descriptions") {
    val base        = "https://cache-redirector.jetbrains.com/intellij-jbr"
    val description =
      s"""| [jbrsdk-21.0.11-linux-x64-b1163.116.tar.gz]($base/jbrsdk-21.0.11-linux-x64-b1163.116.tar.gz) | [checksum]($base/jbrsdk-21.0.11-linux-x64-b1163.116.tar.gz.checksum) |
          |<a href="$base/jbr-21.0.11-osx-aarch64-b1163.116.tar.gz">jbr</a>, <$base/jbr-21.0.11-windows-x64-b1163.116.zip>
          |[$base/jbr_jcef-21.0.11-linux-musl-x64-b1163.116.tar.gz]
          |""".stripMargin
    assertEquals(
      JetBrains.descriptionUrls(description),
      Seq(
        s"$base/jbrsdk-21.0.11-linux-x64-b1163.116.tar.gz",
        s"$base/jbrsdk-21.0.11-linux-x64-b1163.116.tar.gz.checksum",
        s"$base/jbr-21.0.11-osx-aarch64-b1163.116.tar.gz",
        s"$base/jbr-21.0.11-windows-x64-b1163.116.zip",
        s"$base/jbr_jcef-21.0.11-linux-musl-x64-b1163.116.tar.gz"
      )
    )
  }
}
