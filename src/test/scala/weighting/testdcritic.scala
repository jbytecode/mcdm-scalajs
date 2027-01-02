import munit.Assertions as A

import org.expr.mcdm.dcritic
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestDcritic extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("DCRITIC, example of Krishnan et al. (2021)") {
    val decmat = Array(
      Array(649.0, 4.7, 326.0, 7.1, 143.0),
      Array(749.0, 5.5, 401.0, 7.3, 192.0),
      Array(740.0, 5.7, 520.0, 7.6, 171.0),
      Array(400.0, 5.7, 520.0, 11.1, 179.0),
      Array(600.0, 5.5, 538.0, 8.9, 152.0)
    )
    val directions = Array(Minimize, Maximize, Maximize, Minimize, Minimize)
    val published = Array(0.2021, 0.1956, 0.2031, 0.1874, 0.2118)
    val result = dcritic(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 1.5e-4))
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.2020630755017481, 0.19560816484952281, 0.2031600726638643, 0.1874056375158443, 0.21176304946902041), 1e-10))
  }

  test("DCRITIC with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = dcritic(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.2675810593317952, 0.2576656260703992, 0.23536064065976692, 0.23939267393803865), 1e-10))
  }

  test("DCRITIC with constant criteria") {
    val decmat = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val directions = Array(Maximize, Maximize, Maximize)
    val result = dcritic(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.0, 0.5094866463747671, 0.49051335362523296), 1e-10))

    // The weights are equal if none of the criteria varies
    val same = dcritic(Array.fill(3, 3)(0.1), directions)
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }

  test("DCRITIC with perfectly correlated criteria") {
    val result = dcritic(Array(Array(1.0, 2.0), Array(2.0, 4.0), Array(4.0, 8.0)), Array(Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.5, 0.5), 1e-10))
  }
}
