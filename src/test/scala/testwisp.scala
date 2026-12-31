import munit.Assertions as A

import org.expr.mcdm.wisp
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestWisp extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("WISP, example of Stanujkic et al. (2021)") {
    val decmat = Array(
      Array(1.0, 5.0, 1.0, 3.0),
      Array(5.0, 1.0, 4.0, 4.0),
      Array(4.0, 2.0, 4.0, 3.0),
      Array(5.0, 1.0, 1.0, 5.0),
      Array(3.0, 2.0, 1.0, 2.0)
    )
    val weights = Array(0.25, 0.25, 0.25, 0.25)
    val directions = Array(Maximize, Maximize, Minimize, Minimize)
    val result = wisp(decmat, weights, directions)
    val published = Array(0.908, 0.69, 0.735, 0.799, 1.0)
    A.assert(Matrix.elementwise_equal(result.scores, published, 1e-3))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.9076968570462995, 0.6899932719977473, 0.7354845584036601, 0.7994517396988046, 1.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(2.0, 5.0, 4.0, 3.0, 1.0), 1e-10))
  }

  test("WISP with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = wisp(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.5322708472287945, 1.0, 0.6665428365196131, 0.742489156372078, 0.657682839267407), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }

  test("WISP with only maximized criteria") {
    val decmat = Array(
      Array(1.0, 2.0),
      Array(5.0, 4.0),
      Array(3.0, 3.0)
    )
    val weights = Array(0.5, 0.5)
    val directions = Array(Maximize, Maximize)
    val result = wisp(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.5675, 1.0, 0.75375), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(3.0, 1.0, 2.0), 1e-10))
  }

  test("WISP with only minimized criteria") {
    val decmat = Array(
      Array(1.0, 2.0),
      Array(5.0, 4.0),
      Array(3.0, 3.0)
    )
    val weights = Array(0.5, 0.5)
    val directions = Array(Minimize, Minimize)
    val result = wisp(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(1.0, 0.38163642184945057, 0.5850589163025556), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(1.0, 3.0, 2.0), 1e-10))
  }
}
