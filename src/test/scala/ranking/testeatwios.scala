import munit.Assertions as A

import org.expr.mcdm.eatwios
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestEatwios extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("EATWIOS without satisficing levels") {
    val decmat = Array(
      Array(2149.0, 4.3, 16.0, 512.0, 11.0, 16.0),
      Array(2199.99, 4.5, 16.0, 512.0, 8.0, 15.6),
      Array(868.83, 4.74, 8.0, 512.0, 8.5, 15.6),
      Array(1149.99, 2.2, 16.0, 512.0, 18.5, 14.0),
      Array(1199.0, 1.7, 8.0, 256.0, 10.5, 12.3),
      Array(949.99, 2.5, 8.0, 512.0, 10.0, 13.3),
      Array(999.77, 4.54, 8.0, 1000.0, 6.0, 15.6),
      Array(488.0, 3.75, 8.0, 128.0, 5.0, 15.6),
      Array(899.99, 2.75, 8.0, 128.0, 8.0, 13.3)
    )
    val weights = Array(0.643, 0.357, 0.204, 0.545, 0.237, 0.014)
    val directions = Array(Minimize, Minimize, Maximize, Maximize, Maximize, Maximize)
    val result = eatwios(decmat, weights, directions)
    val published = Array(0.569, 0.546, 0.605, 0.737, 0.563, 0.648, 0.727, 0.507, 0.512)
    A.assert(Matrix.elementwise_equal(result.scores, published, 1.5e-3))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.569351995168845, 0.5460993343869982, 0.6051707295305578, 0.7372237824944039, 0.5629785958073742, 0.6484484460863357, 0.7269313417539951, 0.5067265439630133, 0.5117916531422307), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 7.0, 4.0, 1.0, 6.0, 3.0, 2.0, 9.0, 8.0), 1e-10))
  }

  test("EATWIOS with the levels of an input and an output") {
    val decmat = Array(
      Array(2149.0, 4.3, 16.0, 512.0, 11.0, 16.0),
      Array(2199.99, 4.5, 16.0, 512.0, 8.0, 15.6),
      Array(868.83, 4.74, 8.0, 512.0, 8.5, 15.6),
      Array(1149.99, 2.2, 16.0, 512.0, 18.5, 14.0),
      Array(1199.0, 1.7, 8.0, 256.0, 10.5, 12.3),
      Array(949.99, 2.5, 8.0, 512.0, 10.0, 13.3),
      Array(999.77, 4.54, 8.0, 1000.0, 6.0, 15.6),
      Array(488.0, 3.75, 8.0, 128.0, 5.0, 15.6),
      Array(899.99, 2.75, 8.0, 128.0, 8.0, 13.3)
    )
    val weights = Array(0.643, 0.357, 0.204, 0.545, 0.237, 0.014)
    val directions = Array(Minimize, Minimize, Maximize, Maximize, Maximize, Maximize)
    val result = eatwios(decmat, weights, directions, Some(Array(Some(1000.0), None, None, None, Some(10.0), None)))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.6557270302752063, 0.6111100792225492, 0.6770738606948487, 0.7963800686187452, 0.6688665356321639, 0.7596797159466179, 0.783666487798189, 0.49375166172407503, 0.5774887933080348), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(6.0, 7.0, 4.0, 1.0, 5.0, 3.0, 2.0, 9.0, 8.0), 1e-10))
  }

  test("EATWIOS rejects invalid problems") {
    val decmat = Array(Array(1.0, 2.0), Array(3.0, 4.0))
    val weights = Array(0.5, 0.5)
    intercept[IllegalArgumentException] { eatwios(decmat, weights, Array(Maximize, Maximize)) }
    intercept[IllegalArgumentException] { eatwios(decmat, weights, Array(Minimize, Minimize)) }
    intercept[IllegalArgumentException] { eatwios(decmat, weights, Array(Minimize, Maximize), Some(Array(Some(0.0), None))) }
  }
}
