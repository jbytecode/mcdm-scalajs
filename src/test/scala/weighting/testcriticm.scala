import munit.Assertions as A

import org.expr.mcdm.criticm
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestCriticm extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("CRITICM, example of Zizovic et al. (2020)") {
    val decmat = Array(
      Array(8.0, 4.0, 10.0, 2.0),
      Array(7.0, 6.0, 4.0, 6.0),
      Array(5.0, 5.0, 6.0, 7.0),
      Array(6.0, 6.0, 7.0, 8.0),
      Array(5.0, 7.0, 6.0, 6.0)
    )
    val directions = Array(Maximize, Maximize, Maximize, Maximize)
    val published = Array(0.2405, 0.2632, 0.1825, 0.3139)
    val result = criticm(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 2e-4))
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.2404947566974453, 0.26315865288579354, 0.18246531625779255, 0.3138812741589685), 1e-10))
  }

  test("CRITICM with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = criticm(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.376253120138737, 0.211509512944533, 0.2279567858364081, 0.18428058108032175), 1e-10))
  }

  test("CRITICM with constant criteria") {
    val decmat = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val directions = Array(Maximize, Maximize, Maximize)
    val result = criticm(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.0, 0.5067436064765976, 0.49325639352340256), 1e-10))

    // The weights are equal if none of the criteria varies
    val same = criticm(Array.fill(3, 3)(0.1), directions)
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }

  test("CRITICM without the correlations") {
    val decmat = Array(
      Array(8.0, 4.0, 10.0, 2.0),
      Array(7.0, 6.0, 4.0, 6.0),
      Array(5.0, 5.0, 6.0, 7.0),
      Array(6.0, 6.0, 7.0, 8.0),
      Array(5.0, 7.0, 6.0, 6.0)
    )
    val directions = Array(Maximize, Maximize, Maximize, Maximize)
    val result = criticm(decmat, directions, correlation = false)
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.23491727086517872, 0.27264335429679765, 0.177970051416149, 0.31446932342187456), 1e-10))
  }

  test("CRITICM rejects negative values") {
    intercept[IllegalArgumentException] {
      criticm(Array(Array(1.0, -2.0), Array(2.0, 3.0), Array(4.0, 5.0)), Array(Maximize, Maximize))
    }
  }
}
