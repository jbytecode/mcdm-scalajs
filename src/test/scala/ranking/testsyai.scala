import munit.Assertions as A

import org.expr.mcdm.syai
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestSyai extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0

  test("SYAI") {
    val decmat = Array(
      Array(200.0, 8.0, 4.0, 30.0),
      Array(250.0, 7.0, 5.0, 60.0),
      Array(300.0, 9.0, 6.0, 85.0)
    )
    val weights = Array(0.25, 0.25, 0.25, 0.25)
    val directions = Array(Minimize, Maximize, Minimize, Maximize)
    val result = syai(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.625, 0.3863636363636363, 0.5), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(1.0, 3.0, 2.0), 1e-10))
  }

  test("SYAI with beta = 0.1") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = syai(decmat, weights, directions, beta = 0.1)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.27272727272727276, 0.986111111111111, 0.8969594594594594, 0.9666979362101314, 0.8720014992503748), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }

  test("SYAI with identical alternatives and invalid beta") {
    val decmat = Array(Array(1.0, 2.0), Array(1.0, 2.0))
    val weights = Array(0.5, 0.5)
    val directions = Array(Maximize, Maximize)
    A.assert(Matrix.elementwise_equal(syai(decmat, weights, directions).scores, Array(0.0, 0.0), 1e-12))
    for beta <- Array(0.0, 1.0) do
      intercept[IllegalArgumentException] { syai(decmat, weights, directions, beta = beta) }
  }
}
