package coursier.jvmindex

import java.time.LocalDate

class OracleTests extends munit.FunSuite {
  test("maximum Java version") {
    assertEquals(Oracle.maxJavaVersion(LocalDate.of(2023, 9, 19)), 22)
    assertEquals(Oracle.maxJavaVersion(LocalDate.of(2026, 2, 28)), 26)
    assertEquals(Oracle.maxJavaVersion(LocalDate.of(2026, 3, 17)), 27)
    assertEquals(Oracle.maxJavaVersion(LocalDate.of(2026, 12, 2)), 28)
    assertEquals(Oracle.maxJavaVersion(LocalDate.of(2031, 9, 16)), 38)
  }
}
