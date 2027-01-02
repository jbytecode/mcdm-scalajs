import munit.Assertions as A

import org.expr.mcdm.lodeci
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestLodeci extends munit.FunSuite {

  // Example of Nhan and Hang (2026), https://doi.org/10.1590/1517-7076-RMAT-2025-0970
  // Two printed values do not give the printed weights and are corrected as in the tests of JMcDM
  val decmat = Array(
    Array(6.0, 105.0, 45.0, 0.2, 450.0, 306.0, 5.4),
    Array(6.0, 106.0, 50.0, 0.14, 460.0, 320.0, 5.2),
    Array(7.0, 88.0, 52.0, 0.22, 470.0, 330.0, 6.8),
    Array(6.0, 130.0, 45.0, 0.23, 420.0, 300.0, 4.3),
    Array(3.0, 98.0, 66.0, 0.25, 450.0, 286.0, 6.2),
    Array(3.0, 140.0, 52.0, 0.41, 490.0, 320.0, 5.8),
    Array(4.0, 120.0, 48.0, 0.32, 512.0, 346.0, 5.4)
  )

  val directions = Array(Minimize, Minimize, Minimize, Minimize, Minimize, Minimize, Minimize)

  test("LODECI gives the published weights") {
    val published = Array(0.2299, 0.1421, 0.1284, 0.2244, 0.07, 0.07, 0.1352)
    val result = lodeci(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 1e-4))
  }

  test("LODECI matches JMcDM") {
    val expected = Array(0.22991979784049005, 0.14214458475288205, 0.12840241811618647, 0.22441325484430394, 0.06996296968142525, 0.06996729974877447, 0.13518967501593782)
    val result = lodeci(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("LODECI with mixed directions matches JMcDM") {
    val mixed = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val expected = Array(0.24618477416112686, 0.26757314254372755, 0.19457975442405118, 0.29166232887109445)
    val result = lodeci(mixed, Array(Maximize, Minimize, Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("LODECI with constant criteria") {
    val constant = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val expected = Array(0.0, 0.5276900926921387, 0.47230990730786127)
    val result = lodeci(constant, Array(Maximize, Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))

    // The weights are equal if none of the criteria varies
    val same = lodeci(Array.fill(3, 3)(0.1), Array(Maximize, Minimize, Maximize))
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }
}
