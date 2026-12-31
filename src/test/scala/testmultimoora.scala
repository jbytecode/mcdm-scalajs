import munit.Assertions as A

import org.expr.mcdm.multimoora
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestMultimoora extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("MULTIMOORA, renewable energy example") {
    val decmat = Array(
      Array(3.0, 3.0, 3.0, 3.0, 3.0, 2.0, 3.0, 1.0, 4.0, 3.0, 3.0),
      Array(2.0, 2.0, 3.0, 3.0, 4.0, 2.0, 4.0, 1.0, 2.0, 2.0, 3.0),
      Array(3.0, 2.0, 3.0, 3.0, 3.0, 3.0, 3.0, 1.0, 2.0, 2.0, 3.0),
      Array(3.0, 3.0, 2.0, 3.0, 3.0, 3.0, 3.0, 2.0, 2.0, 3.0, 2.0),
      Array(4.0, 4.0, 4.0, 4.0, 4.0, 3.0, 2.0, 2.0, 3.0, 4.0, 1.0),
      Array(3.0, 3.0, 3.0, 2.0, 3.0, 3.0, 3.0, 2.0, 3.0, 2.0, 2.0)
    )
    val weights = Array(0.24, 0.166, 0.107, 0.034, 0.066, 0.023, 0.049, 0.028, 0.095, 0.057, 0.137)
    val directions = Array(Minimize, Minimize, Maximize, Maximize, Maximize, Minimize, Maximize, Minimize, Maximize, Minimize, Maximize)
    val result = multimoora(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(1.0, 5.0, 3.0, -3.0, -5.0, -1.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(3.0, 1.0, 2.0, 5.0, 6.0, 4.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ratioScores, Array(0.019344834878976716, 0.06950231422908451, 0.01951198933368667, -0.056346513245417784, -0.09422113223475696, -0.024244504597366046), 1e-10))
    A.assert(Matrix.elementwise_equal(result.referenceScores, Array(0.0320073343607694, 0.02795805555831383, 0.0320073343607694, 0.0320073343607694, 0.06401466872153878, 0.0320073343607694), 1e-10))
    A.assert(Matrix.elementwise_equal(result.multiplicativeScores, Array(1.0937593342915177, 1.2766968839248667, 1.1105265865258598, 0.9016676063955262, 0.8106910644145414, 0.9876155464968582), 1e-10))
    // Equal reference scores share the same rank
    A.assert(Matrix.elementwise_equal(result.rankMatrix.map(_(1)), Array(2.0, 1.0, 2.0, 2.0, 6.0, 2.0), 1e-10))
  }

  test("MULTIMOORA with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = multimoora(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(-4.0, 4.0, 0.0, 2.0, -2.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }

  test("MULTIMOORA with identical alternatives") {
    val result = multimoora(Array(Array(2.0, 3.0), Array(2.0, 3.0)), Array(0.5, 0.5), Array(Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.0, 0.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(1.0, 1.0), 1e-10))
  }
}
