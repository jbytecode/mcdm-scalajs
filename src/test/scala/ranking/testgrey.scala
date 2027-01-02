import munit.Assertions as A

import org.expr.mcdm.grey
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestGrey extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("Grey relational analysis") {
    val decmat = Array(
      Array(105000.0, 105.0, 10.0, 4.0, 300.0, 10.0),
      Array(120000.0, 110.0, 15.0, 4.0, 500.0, 8.0),
      Array(150000.0, 120.0, 12.0, 3.0, 550.0, 12.0),
      Array(115000.0, 105.0, 20.0, 4.0, 600.0, 9.0),
      Array(135000.0, 115.0, 15.0, 5.0, 400.0, 9.0)
    )
    val weights = Array(0.05, 0.2, 0.1, 0.15, 0.1, 0.4)
    val directions = Array(Minimize, Maximize, Minimize, Maximize, Maximize, Minimize)
    val result = grey(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.525, 0.7007142857142857, 0.5464285714285715, 0.5762820512820512, 0.650952380952381), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 4.0, 3.0, 2.0), 1e-10))
  }

  test("Grey relational analysis with zeta = 0.2") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = grey(decmat, weights, directions, zeta = 0.2)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.17500000000000004, 0.8043478260869567, 0.29982456140350877, 0.6075757575757577, 0.3314549791293978), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 4.0, 2.0, 3.0), 1e-10))
  }
}
