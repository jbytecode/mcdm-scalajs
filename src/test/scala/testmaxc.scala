import munit.Assertions as A

import org.expr.mcdm.maxc
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix
import org.expr.mcdm.Normalization

class TestMaxc extends munit.FunSuite {

  // Example of Trung et al. (2026), https://doi.org/10.31181/dma412026166
  val decmat = Array(
    Array(0.15, 600.0, 8.47, 14.5, 1.98, 870.0),
    Array(0.2, 800.0, 6.76, 14.3, 1.82, 1290.0),
    Array(0.13, 550.0, 6.58, 13.8, 1.66, 985.0),
    Array(0.17, 695.0, 7.45, 14.89, 1.9, 1311.0),
    Array(0.16, 750.0, 6.96, 13.095, 2.04, 1288.0)
  )

  val directions = Array(Maximize, Maximize, Maximize, Maximize, Maximize, Maximize)

  test("MAXC gives the published weights") {
    val published = Array(0.2718, 0.2065, 0.1961, 0.0634, 0.0986, 0.1636)
    val result = maxc(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 1e-4))
  }

  test("MAXC matches JMcDM") {
    val expected = Array(0.27178363677941036, 0.20647635253662516, 0.1960951047256251, 0.06344418207860329, 0.09860906866352637, 0.16359165521620958)
    val result = maxc(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("MAXC with mixed directions matches JMcDM") {
    val mixed = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val expected = Array(0.17652655615696888, 0.3102587956698241, 0.16923207036535856, 0.3439825778078484)
    val result = maxc(mixed, Array(Maximize, Minimize, Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("MAXC with constant criteria") {
    val constant = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val expected = Array(0.0, 0.5251256281407035, 0.47487437185929654)
    val result = maxc(constant, Array(Maximize, Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))

    // The weights are equal if none of the criteria varies
    val same = maxc(Array.fill(3, 3)(0.1), Array(Maximize, Minimize, Maximize))
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }

  test("MAXC2 with the vector norm normalization") {
    val result = maxc(decmat, directions, Normalization.VectorNormNormalization)
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.2712, 0.2062, 0.1968, 0.0639, 0.0991, 0.1628), 1e-4))
  }
}
