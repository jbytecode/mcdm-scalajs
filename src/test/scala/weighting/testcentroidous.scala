import munit.Assertions as A

import org.expr.mcdm.centroidous
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestCentroidous extends munit.FunSuite {

  // Example of Vinogradova-Zinkevic (2024), https://doi.org/10.3390/math12142269
  val decmat = Array(
    Array(1498.84, 512.0, 12.0, 5000.0, 11.59, 12.0, 200.0, 50.0),
    Array(1099.0, 256.0, 12.0, 4900.0, 10.65, 12.0, 50.0, 10.0),
    Array(698.92, 128.0, 8.0, 4500.0, 7.1, 10.0, 50.0, 12.0),
    Array(718.84, 128.0, 8.0, 3900.0, 8.16, 12.0, 50.0, 10.0),
    Array(529.0, 256.0, 8.0, 5000.0, 4.75, 32.0, 50.0, 12.0),
    Array(368.92, 128.0, 8.0, 5000.0, 4.4, 32.0, 50.0, 12.0),
    Array(158.92, 64.0, 4.0, 5000.0, 4.3, 13.0, 50.0, 2.0)
  )

  val directions = Array(Minimize, Maximize, Maximize, Maximize, Maximize, Maximize, Maximize, Maximize)

  test("CENTROIDOUS gives the published weights") {
    val published = Array(0.152, 0.154, 0.181, 0.111, 0.153, 0.062, 0.109, 0.077)
    val result = centroidous(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 6e-4))
  }

  test("CENTROIDOUS matches JMcDM") {
    val expected = Array(0.1524537441353266, 0.1541624656387554, 0.18113815642415343, 0.11068626227094562, 0.1534298091641239, 0.06228288445280233, 0.10870156118047443, 0.07714511673341838)
    val result = centroidous(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("CENTROIDOUS with mixed directions matches JMcDM") {
    val mixed = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val expected = Array(0.2410944759984592, 0.2823935401537822, 0.23677046637857715, 0.23974151746918135)
    val result = centroidous(mixed, Array(Maximize, Minimize, Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("CENTROIDOUS with constant criteria") {
    val constant = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val expected = Array(0.3791386232537357, 0.2911509280101817, 0.3297104487360825)
    val result = centroidous(constant, Array(Maximize, Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))

    // The weights are equal if none of the criteria varies
    val same = centroidous(Array.fill(3, 3)(0.1), Array(Maximize, Minimize, Maximize))
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }

  test("Centroidous with criteria at the center") {
    // The third criterion is the mean of the others
    val decmat = Array(Array(0.1, 0.3, 0.2), Array(0.9, 0.7, 0.8))
    val result = centroidous(decmat, Array(Maximize, Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.0, 0.0, 1.0), 1e-12))
  }
}
