import munit.Assertions as A

import org.expr.mcdm.vikor
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestVikor extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0

  test("VIKOR") {
    val decmat = Array(
      Array(100.0, 92.0, 10.0, 2.0, 80.0, 70.0, 95.0, 80.0),
      Array(80.0, 70.0, 8.0, 4.0, 100.0, 80.0, 80.0, 90.0),
      Array(90.0, 85.0, 5.0, 0.0, 75.0, 95.0, 70.0, 70.0),
      Array(70.0, 88.0, 20.0, 18.0, 60.0, 90.0, 95.0, 85.0)
    )
    val weights = Array(0.11, 0.035, 0.379, 0.384, 0.002, 0.002, 0.01, 0.077)
    val directions = Array(Maximize, Maximize, Maximize, Maximize, Maximize, Maximize, Maximize, Maximize)
    val result = vikor(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.7489877763052237, 0.7332093914796731, 1.0, 0.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(3.0, 2.0, 4.0, 1.0), 1e-10))
  }

  test("VIKOR with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = vikor(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(1.0, 0.02083333333333328, 0.4418633235004915, 0.07325467059980337, 0.5471976401179941), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }

  test("VIKOR with v = 0.8") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.1, 0.2, 0.3, 0.4)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = vikor(decmat, weights, directions, v = 0.8)
    A.assert(Matrix.elementwise_equal(result.scores, Array(1.0, 0.00833333333333332, 0.45698131760078653, 0.11720747295968532, 0.5421828908554571), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }
}
