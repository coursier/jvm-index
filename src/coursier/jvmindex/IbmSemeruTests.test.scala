package coursier.jvmindex

import scala.math.Ordering.Implicits.seqOrdering

class IbmSemeruTests extends munit.FunSuite {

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
