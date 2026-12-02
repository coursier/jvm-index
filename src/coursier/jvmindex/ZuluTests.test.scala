package coursier.jvmindex

import Index.{Arch, Os}

class ZuluTests extends munit.FunSuite {

  private def pkg(
    name: String,
    javaVersion: Seq[Int] = Seq(21, 0, 5),
    distroVersion: Seq[Int] = Seq(21, 38, 21, 0),
    arch: String = "x86",
    abi: String = "any",
    features: Set[String] = Set("jdk"),
    javafxBundled: Boolean = false,
    cracSupported: Boolean = false
  ) =
    Zulu.Package(
      name = name,
      url = s"https://cdn.azul.com/zulu/bin/$name",
      os = "linux",
      libCType = Some("glibc"),
      arch = arch,
      hwBitness = if (arch == "arm" && abi != "any") 32 else 64,
      abi = abi,
      archiveType = "tar.gz",
      packageType = "jdk",
      features = features,
      javafxBundled = javafxBundled,
      cracSupported = cracSupported,
      javaVersion = javaVersion,
      distroVersion = distroVersion,
      sha256 = Some("ab" * 32)
    )

  private def urls(packages: Zulu.Package*): Map[(Os, Arch, String), String] =
    val index = Zulu.index(packages)
    for {
      (os, archMap)   <- index.map
      (arch, jdkMap)  <- archMap
      (_, versionMap) <- jdkMap
      (version, e)    <- versionMap
    } yield (os, arch, version) -> e.url.stripPrefix("https://cdn.azul.com/zulu/bin/")

  test("CRaC, JavaFX, and compact profile builds are ignored") {
    assertEquals(
      urls(
        pkg("zulu21.38.21-ca-crac-jdk21.0.5-linux_x64.tar.gz", cracSupported = true),
        pkg("zulu21.38.21-ca-fx-jdk21.0.5-linux_x64.tar.gz", javafxBundled = true),
        pkg("zulu8.76.0.17-ca-cp3-jre8.0.402-linux_ppc64.tar.gz", features = Set("cp3"))
      ),
      Map.empty
    )
  }

  test("soft-float ARM builds are ignored") {
    assertEquals(
      urls(
        pkg("zulu-sf.tar.gz", arch = "arm", abi = "soft-float"),
        pkg("zulu-hf.tar.gz", arch = "arm", abi = "hard-float")
      ),
      Map((Os("linux"), Arch("arm"), "21.0.5") -> "zulu-hf.tar.gz")
    )
  }

  test("standard builds win over headless ones, more recent builds win over older ones") {
    assertEquals(
      urls(
        pkg("standard-old.tar.gz", distroVersion = Seq(21, 38, 19, 0)),
        pkg(
          "headless.tar.gz",
          distroVersion = Seq(21, 38, 23, 0),
          features = Set("jdk", "headless")
        ),
        pkg("standard-new.tar.gz", distroVersion = Seq(21, 38, 21, 0))
      ),
      Map((Os("linux"), Arch("amd64"), "21.0.5") -> "standard-new.tar.gz")
    )
    assertEquals(
      urls(pkg("headless.tar.gz", features = Set("jdk", "headless"))),
      Map((Os("linux"), Arch("amd64"), "21.0.5") -> "headless.tar.gz")
    )
  }

  test("versions with more than 3 components are kept as is") {
    assertEquals(
      urls(
        pkg("a.tar.gz", javaVersion = Seq(21, 0, 13)),
        pkg("b.tar.gz", javaVersion = Seq(21, 0, 13, 1)),
        pkg("c.tar.gz", javaVersion = Seq(17, 0, 0, 0)),
        pkg("d.tar.gz", javaVersion = Seq(27, 0, 1, 1, 1))
      ).map((k, v) => k._3 -> v),
      Map(
        "21.0.13"    -> "a.tar.gz",
        "21.0.13.1"  -> "b.tar.gz",
        "17.0.0"     -> "c.tar.gz",
        "27.0.1.1.1" -> "d.tar.gz"
      )
    )
  }
}
