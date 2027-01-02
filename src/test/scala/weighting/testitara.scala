import munit.Assertions as A

import org.expr.mcdm.itara
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestItara extends munit.FunSuite {

  // Example of Ulutas et al. (2020), https://doi.org/10.3390/math8101672
  val decmat = Array(
    Array(660.0, 1000.0, 1600.0, 18.0, 1200.0),
    Array(800.0, 1000.0, 1600.0, 24.0, 900.0),
    Array(980.0, 1000.0, 2500.0, 24.0, 900.0),
    Array(920.0, 1500.0, 1600.0, 24.0, 900.0),
    Array(1380.0, 1500.0, 1500.0, 24.0, 1150.0),
    Array(1230.0, 1000.0, 1600.0, 24.0, 1150.0),
    Array(680.0, 1500.0, 1600.0, 18.0, 1100.0),
    Array(960.0, 2000.0, 1600.0, 12.0, 1150.0)
  )

  val directions = Array(Minimize, Maximize, Maximize, Maximize, Maximize)

  test("ITARA gives the published weights") {
    val published = Array(0.1097, 0.3393, 0.3698, 0.1063, 0.0748)
    val result = itara(decmat, directions, Some(Array(120.0, 100.0, 100.0, 4.0, 100.0)))
    A.assert(Matrix.elementwise_equal(result.weights, published, 1e-3))
  }

  test("ITARA matches JMcDM") {
    val expected = Array(0.110331794444258, 0.3390478754531374, 0.37019147716734657, 0.10595246107910541, 0.07447639185615257)
    val result = itara(decmat, directions, Some(Array(120.0, 100.0, 100.0, 4.0, 100.0)))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("ITARA with mixed directions matches JMcDM") {
    val mixed = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val expected = Array(0.21659968889302508, 0.2961076103836988, 0.16087103971465402, 0.3264216610086221)
    val result = itara(mixed, Array(Maximize, Minimize, Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("ITARA with constant criteria") {
    val constant = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val expected = Array(0.0, 0.5256397643259301, 0.47436023567406993)
    val result = itara(constant, Array(Maximize, Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))

    // The weights are equal if none of the criteria varies
    val same = itara(Array.fill(3, 3)(0.1), Array(Maximize, Minimize, Maximize))
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }

  test("ITARA with p = 1, calculated by hand") {
    // The first criterion has the differences 2 and 1, the column sums are 8 and 10
    val small = Array(Array(1.0, 2.0), Array(3.0, 6.0), Array(4.0, 2.0))
    val result = itara(small, Array(Maximize, Maximize), Some(Array(0.0, 1.0)), p = 1.0)
    // The second criterion has the differences 0 and 4, which exceed 1 by 0 and 3
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.375 / 0.675, 0.3 / 0.675), 1e-12))
  }

  test("ITARA gives equal weights if no difference exceeds the thresholds") {
    val result = itara(decmat, directions, Some(Array(1e6, 1e6, 1e6, 1e6, 1e6)))
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.2, 0.2, 0.2, 0.2, 0.2), 1e-12))
  }

  test("ITARA rejects invalid thresholds") {
    intercept[IllegalArgumentException] { itara(decmat, directions, Some(Array(1.0, 2.0))) }
    intercept[IllegalArgumentException] { itara(decmat, directions, Some(Array(1.0, 2.0, 3.0, 4.0, -5.0))) }
  }
}
