import munit.Assertions as A

import org.expr.mcdm.spc
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestSpc extends munit.FunSuite {

  // Example of Gligoric et al. (2023), https://doi.org/10.32604/cmes.2023.025021
  val decmat = Array(
    Array(169601.0, 39.13, 0.325, 1.198),
    Array(170241.0, 30.72, 0.292, 0.418),
    Array(172156.0, 29.39, 0.381, 0.82),
    Array(172859.0, 62.78, 0.169, 0.928),
    Array(177388.0, 48.16, 0.267, 1.262)
  )

  val directions = Array(Maximize, Maximize, Maximize, Maximize)

  test("SPC gives the published weights") {
    val published = Array(0.0176, 0.3464, 0.2509, 0.3851)
    val result = spc(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 1e-4))
  }

  test("SPC matches JMcDM") {
    val expected = Array(0.01756447496987948, 0.3464240444027917, 0.25093959584400805, 0.38507188478332094)
    val result = spc(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("SPC with mixed directions matches JMcDM") {
    val mixed = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val expected = Array(0.19672463904723256, 0.28021126793570933, 0.15042455533841342, 0.3726395376786447)
    val result = spc(mixed, Array(Maximize, Minimize, Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("SPC with constant criteria") {
    val constant = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val expected = Array(0.0, 0.5694521306032098, 0.43054786939679035)
    val result = spc(constant, Array(Maximize, Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))

    // The weights are equal if none of the criteria varies
    val same = spc(Array.fill(3, 3)(0.1), Array(Maximize, Minimize, Maximize))
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }

  test("SPC rejects values that are not positive") {
    intercept[IllegalArgumentException] {
      spc(Array(Array(0.0, 1.0), Array(2.0, 3.0)), Array(Maximize, Maximize))
    }
  }
}
