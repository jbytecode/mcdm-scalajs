import munit.Assertions as A

import org.expr.mcdm.wenslo
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestWenslo extends munit.FunSuite {

  // Example of the financial market development, https://doi.org/10.3390/math14101677
  val decmat = Array(
    Array(38.0, 58.5, 60.75, 13.75, 56.5, 22.5),
    Array(56.0, 66.5, 75.25, 59.25, 86.0, 27.5),
    Array(28.0, 53.0, 45.75, 16.75, 68.75, 21.25),
    Array(33.25, 56.0, 53.75, 12.25, 72.5, 22.5),
    Array(20.0, 44.25, 53.25, 10.0, 75.5, 10.0),
    Array(47.25, 78.5, 85.0, 18.0, 77.0, 32.5),
    Array(23.75, 50.75, 59.5, 58.5, 78.0, 10.0),
    Array(10.0, 43.5, 41.75, 11.0, 65.0, 13.75),
    Array(47.0, 56.25, 82.5, 23.25, 62.75, 90.0),
    Array(39.25, 71.5, 88.0, 19.75, 75.25, 55.0),
    Array(12.25, 56.5, 34.0, 26.75, 69.25, 17.5),
    Array(16.5, 71.5, 33.5, 10.0, 64.25, 10.0),
    Array(28.5, 43.5, 61.25, 13.25, 61.0, 68.75),
    Array(58.25, 76.25, 92.75, 59.75, 74.0, 97.5),
    Array(61.0, 70.75, 85.0, 34.0, 70.75, 25.0),
    Array(34.0, 49.0, 45.25, 15.75, 70.0, 26.25),
    Array(43.0, 56.0, 63.25, 100.0, 76.5, 41.25),
    Array(55.5, 63.0, 86.25, 24.5, 75.5, 92.5),
    Array(31.25, 60.0, 75.5, 14.75, 73.75, 26.25),
    Array(34.75, 55.25, 50.5, 11.5, 68.75, 22.5),
    Array(21.75, 58.25, 49.75, 55.75, 76.0, 10.0),
    Array(99.5, 88.25, 94.5, 65.25, 78.25, 100.0),
    Array(48.5, 59.0, 75.5, 18.25, 81.25, 40.0),
    Array(45.75, 72.0, 76.75, 17.25, 85.0, 87.5),
    Array(31.75, 56.0, 75.5, 11.75, 71.75, 83.75),
    Array(17.75, 36.5, 79.75, 22.5, 69.0, 40.0)
  )

  val directions = Array(Maximize, Maximize, Maximize, Maximize, Maximize, Maximize)

  test("WENSLO gives the published weights") {
    val published = Array(0.2173, 0.0348, 0.0423, 0.4517, 0.0065, 0.2474)
    val result = wenslo(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 1e-4))
  }

  test("WENSLO matches JMcDM") {
    val expected = Array(0.21733591590026496, 0.03483912941274728, 0.04232100784227432, 0.45165527031453645, 0.006489021123570678, 0.24735965540660634)
    val result = wenslo(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("WENSLO with mixed directions matches JMcDM") {
    val mixed = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val expected = Array(0.19685880411039844, 0.29382671352581247, 0.10487637617844718, 0.40443810618534193)
    val result = wenslo(mixed, Array(Maximize, Minimize, Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("WENSLO with constant criteria") {
    val constant = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val expected = Array(0.0, 0.5527210206281572, 0.44727897937184274)
    val result = wenslo(constant, Array(Maximize, Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))

    // The weights are equal if none of the criteria varies
    val same = wenslo(Array.fill(3, 3)(0.1), Array(Maximize, Minimize, Maximize))
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }
}
