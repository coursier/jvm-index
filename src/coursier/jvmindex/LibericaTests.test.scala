package coursier.jvmindex

import Index.Arch

class LibericaTests extends munit.FunSuite {

  private def entry(architecture: String, bitness: Int, fileName: String) =
    Liberica.LibericaEntry(
      featureVersion = 21,
      interimVersion = 0,
      updateVersion = 9,
      patchVersion = 0,
      extraVersion = 0,
      buildVersion = 11,
      bitness = bitness,
      os = "linux",
      url = s"https://github.com/bell-sw/Liberica/releases/download/21.0.9+11/$fileName",
      sha1 = None,
      bundleType = "jdk",
      packageType = "tar.gz",
      architecture = architecture
    )

  test("ppc64le packages") {
    assertEquals(
      entry("ppc", 64, "bellsoft-jdk21.0.9+11-linux-ppc64le.tar.gz").indexArchOpt,
      Some(Arch("ppc64le"))
    )
  }

  test("other architectures") {
    assertEquals(
      entry("x86", 64, "bellsoft-jdk21.0.9+11-linux-amd64.tar.gz").indexArchOpt,
      Some(Arch("amd64"))
    )
    assertEquals(
      entry("riscv", 64, "bellsoft-jdk21.0.9+11-linux-riscv64.tar.gz").indexArchOpt,
      Some(Arch("riscv64"))
    )
    assertEquals(
      entry("sparc", 64, "bellsoft-jdk21.0.9+11-solaris-sparcv9.tar.gz").indexArchOpt,
      None
    )
  }
}
