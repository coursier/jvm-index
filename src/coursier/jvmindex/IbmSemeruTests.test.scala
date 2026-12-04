package coursier.jvmindex

import Index.{Arch, Os}

import scala.math.Ordering.Implicits.seqOrdering

class IbmSemeruTests extends munit.FunSuite {

  test("release tags") {
    assert(IbmSemeru.isReleaseOf("jdk-21.0.1+12_openj9-0.42.0", "21"))
    assert(IbmSemeru.isReleaseOf("jdk-21+35_openj9-0.41.0", "21"))
    assert(IbmSemeru.isReleaseOf("jdk-21.0.13.0", "21"))
    assert(!IbmSemeru.isReleaseOf("jdk-21.0.13.0", "2"))
    assert(IbmSemeru.isReleaseOf("jdk8u392-b08_openj9-0.41.0", "8"))
    assert(IbmSemeru.isReleaseOf("jdk-8.0.512.0", "8"))
    assert(!IbmSemeru.isReleaseOf("jdk-8.0.512.0", "80"))
  }

  test("versions") {
    assertEquals(IbmSemeru.version("jdk-21.0.1+12_openj9-0.42.0"), "21.0.1+12_openj9-0.42.0")
    assertEquals(IbmSemeru.version("jdk-21.0.13.0"), "21.0.13.0")
    assertEquals(IbmSemeru.version("jdk8u392-b08_openj9-0.41.0"), "8.0.392")
    assertEquals(IbmSemeru.version("jdk8u482-b08.1_openj9-0.57.0"), "8.0.482")
    assertEquals(IbmSemeru.version("jdk-8.0.512.0"), "8.0.512.0")
  }

  test("asset names") {
    assertEquals(
      IbmSemeru.assetDetailsOpt(
        "ibm-semeru-open-jdk_x64_linux_21.0.1_12_openj9-0.42.0.tar.gz",
        "21"
      ),
      Some((Os("linux"), Arch("amd64"), "tgz"))
    )
    assertEquals(
      IbmSemeru.assetDetailsOpt("ibm-semeru-open-jdk_ppc64le_linux_21.0.10.1.tar.gz", "21"),
      Some((Os("linux"), Arch("ppc64le"), "tgz"))
    )
    assertEquals(
      IbmSemeru.assetDetailsOpt("ibm-semeru-open-jdk_ppc64_aix_8u392b08_openj9-0.41.0.tar.gz", "8"),
      Some((Os("aix"), Arch("ppc64"), "tgz"))
    )
    assertEquals(
      IbmSemeru.assetDetailsOpt("ibm-semeru-open-jdk_x86-32_windows_8.0.512.0.zip", "8"),
      Some((Os("windows"), Arch("x86"), "zip"))
    )
    // not a glibc Linux archive
    assertEquals(
      IbmSemeru.assetDetailsOpt("ibm-semeru-open-jdk_x64_linux-musl_21.0.1.tar.gz", "21"),
      None
    )
    assertEquals(
      IbmSemeru.assetDetailsOpt("ibm-semeru-open-jdk_x64_macos_21.0.1.tar.gz", "21"),
      None
    )
    assertEquals(
      IbmSemeru.assetDetailsOpt("ibm-semeru-open-jdk_x64_linux_21.0.1.tar.gz.sig", "21"),
      None
    )
    assertEquals(
      IbmSemeru.assetDetailsOpt("ibm-semeru-open-jdk_x64_linux_static-libs_21.0.1.tar.gz", "21"),
      None
    )
  }

  test("release ordering") {
    val tags = Seq(
      "jdk-18.0.2+9_openj9-0.33.1",
      "jdk-23.0.1+11_openj9-0.49.0-m2",
      "jdk-21.0.10+7.1_openj9-0.57.0",
      "jdk-18.0.2+9_openj9-0.33.0",
      "jdk-23.0.1+11_openj9-0.48.0",
      "jdk-21.0.10+7_openj9-0.57.0"
    )
    assertEquals(
      tags.sortBy(IbmSemeru.sortKey),
      Seq(
        "jdk-23.0.1+11_openj9-0.49.0-m2",
        "jdk-18.0.2+9_openj9-0.33.0",
        "jdk-18.0.2+9_openj9-0.33.1",
        "jdk-21.0.10+7_openj9-0.57.0",
        "jdk-21.0.10+7.1_openj9-0.57.0",
        "jdk-23.0.1+11_openj9-0.48.0"
      )
    )
  }
}
