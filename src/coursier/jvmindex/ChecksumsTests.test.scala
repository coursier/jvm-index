package coursier.jvmindex

class ChecksumsTests extends munit.FunSuite {

  private val sha256 = "ab" * 32

  test("checksum types") {
    assertEquals(Checksums.checksumTypeOpt(sha256), Some("sha256"))
    assertEquals(Checksums.checksumTypeOpt(sha256.toUpperCase), Some("sha256"))
    assertEquals(Checksums.checksumTypeOpt("ab" * 16), Some("md5"))
    assertEquals(Checksums.checksumTypeOpt("ab" * 20), Some("sha1"))
    assertEquals(Checksums.checksumTypeOpt("ab" * 64), Some("sha512"))
    assertEquals(Checksums.checksumTypeOpt("ab" * 10), None)
    assertEquals(Checksums.checksumTypeOpt("zz" * 32), None)
  }

  test("checksum files") {
    assertEquals(Checksums.parseChecksumFile(s"$sha256\n"), Some("sha256" -> sha256))
    assertEquals(
      Checksums.parseChecksumFile(s"${sha256.toUpperCase}  jdk.tar.gz\n"),
      Some("sha256" -> sha256)
    )
    assertEquals(Checksums.parseChecksumFile("<html>Not found</html>"), None)
  }

  test("GitHub digests") {
    assertEquals(Checksums.fromGitHubDigest(s"sha256:$sha256"), Map("sha256" -> sha256))
    assertEquals(
      Checksums.fromGitHubDigest(s"SHA256:${sha256.toUpperCase}"),
      Map("sha256" -> sha256)
    )
    assertEquals(Checksums.fromGitHubDigest("sha256:abc"), Map.empty)
    assertEquals(Checksums.fromGitHubDigest("nope"), Map.empty)
  }

  test("validation") {
    assertEquals(
      Checksums.validate(Map("sha1" -> ("AB" * 20), "sha256" -> "nope", "crc" -> "12"), "test"),
      Map("sha1" -> ("ab" * 20))
    )
  }
}
