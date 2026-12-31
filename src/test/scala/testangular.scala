import munit.Assertions as A

import org.expr.mcdm.angular
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestAngular extends munit.FunSuite {

  // Example of Shuai et al. (2012), https://doi.org/10.1109/CCDC.2012.6244621
  val decmat = Array(
    Array(30.0, 30.0, 38.0, 29.0),
    Array(19.0, 54.0, 86.0, 29.0),
    Array(19.0, 15.0, 85.0, 28.9),
    Array(68.0, 70.0, 60.0, 29.0)
  )

  val directions = Array(Maximize, Maximize, Maximize, Maximize)

  test("ANGULAR gives the published weights") {
    val published = Array(0.415, 0.3612, 0.2227, 0.0012)
    val result = angular(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 1e-4))
  }

  test("ANGULAR matches JMcDM") {
    val expected = Array(0.41498583517546134, 0.3611925276716846, 0.22266182042046567, 0.0011598167323884985)
    val result = angular(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("ANGULAR with mixed directions matches JMcDM") {
    val mixed = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val expected = Array(0.21821657982584736, 0.2853100449922698, 0.16506111872895768, 0.33141225645292505)
    val result = angular(mixed, Array(Maximize, Minimize, Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("ANGULAR with constant criteria") {
    val constant = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val expected = Array(0.0, 0.5373907218414585, 0.4626092781585415)
    val result = angular(constant, Array(Maximize, Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))

    // The weights are equal if none of the criteria varies
    val same = angular(Array.fill(3, 3)(0.1), Array(Maximize, Minimize, Maximize))
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }
}
