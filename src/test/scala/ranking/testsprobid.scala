import munit.Assertions as A

import org.expr.mcdm.sprobid
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestSprobid extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("sPROBID, reference values of scikit-criteria") {
    val decmat = Array(
      Array(250.0, 16.0, 12.0, 5.0),
      Array(200.0, 16.0, 8.0, 3.0),
      Array(300.0, 32.0, 16.0, 4.0),
      Array(275.0, 32.0, 8.0, 4.0),
      Array(225.0, 16.0, 16.0, 2.0),
      Array(350.0, 64.0, 16.0, 5.0),
      Array(180.0, 8.0, 8.0, 3.0),
      Array(320.0, 32.0, 12.0, 4.0)
    )
    val weights = Array(0.35, 0.25, 0.25, 0.15)
    val directions = Array(Minimize, Maximize, Maximize, Maximize)
    val result = sprobid(decmat, weights, directions)
    val published = Array(0.571394, 0.543419, 1.012967, 0.709372, 0.696257, 1.822072, 0.529301, 0.725774)
    A.assert(Matrix.elementwise_equal(result.scores, published, 1e-6))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.5713936140872833, 0.5434189577822112, 1.0129668351157308, 0.7093724674535714, 0.6962567073499203, 1.8220717636195793, 0.5293011906736849, 0.7257738324689855), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(6.0, 7.0, 2.0, 4.0, 5.0, 1.0, 8.0, 3.0), 1e-10))
  }

  test("sPROBID with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = sprobid(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.06036580585718199, 8.021069882795656, 1.4093519796290659, 3.3470891636442626, 0.7196709253150261), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }

  test("sPROBID with identical alternatives") {
    val result = sprobid(Array(Array(2.0, 3.0), Array(2.0, 3.0)), Array(0.5, 0.5), Array(Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.scores, Array(1.0, 1.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(1.0, 1.0), 1e-10))
  }
}
