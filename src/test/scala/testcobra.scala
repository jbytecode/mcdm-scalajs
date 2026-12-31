import munit.Assertions as A

import org.expr.mcdm.cobra
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestCobra extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("COBRA with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = cobra(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.06398005423568677, -0.0638153392071876, -0.01136037246305045, -0.058997989231509035, 0.014690822259487495), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }

  test("COBRA with a minimized criterion") {
    val decmat = Array(
      Array(2.0, 1.0),
      Array(1.0, 2.0)
    )
    val weights = Array(0.5, 0.5)
    val directions = Array(Maximize, Minimize)
    val result = cobra(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(-0.10401334764831845, 0.10401334764831845), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(1.0, 2.0), 1e-10))
  }

  test("COBRA with maximized criteria") {
    val decmat = Array(
      Array(7.0, 9.0, 7.0, 5.0, 8.0, 7.0),
      Array(8.0, 2.0, 3.0, 7.0, 2.0, 6.0),
      Array(2.0, 3.0, 2.0, 6.0, 3.0, 3.0),
      Array(3.0, 7.0, 4.0, 2.0, 4.0, 6.0),
      Array(5.0, 7.0, 8.0, 5.0, 6.0, 3.0),
      Array(7.0, 8.0, 7.0, 6.0, 9.0, 4.0),
      Array(6.0, 7.0, 8.0, 6.0, 6.0, 5.0),
      Array(9.0, 5.0, 8.0, 6.0, 6.0, 5.0),
      Array(4.0, 4.0, 6.0, 3.0, 4.0, 5.0),
      Array(5.0, 2.0, 3.0, 5.0, 2.0, 9.0)
    )
    val weights = Array(0.2, 0.1, 0.25, 0.15, 0.2, 0.1)
    val directions = Array(Maximize, Maximize, Maximize, Maximize, Maximize, Maximize)
    val result = cobra(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(-0.07599431678097555, 0.029904319563941593, 0.09500892442770895, 0.06272421137892922, -0.03981376063746518, -0.07813518736139732, -0.0600489909076766, -0.07871383975082355, 0.030715179380339814, 0.058451548614754295), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(3.0, 6.0, 10.0, 9.0, 5.0, 2.0, 4.0, 1.0, 7.0, 8.0), 1e-10))
  }
}
