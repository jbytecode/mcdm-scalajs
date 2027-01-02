import munit.Assertions as A

import org.expr.mcdm.probid
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestProbid extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("PROBID, example of Wang and Rangaiah (2025)") {
    val decmat = Array(
      Array(0.185, 2.33, 454.0),
      Array(0.317, 1.08, 298.0),
      Array(0.555, 6.45, 174.0),
      Array(0.731, 8.88, 849.0),
      Array(0.948, 7.39, 517.0)
    )
    val weights = Array(0.25, 0.4, 0.35)
    val directions = Array(Maximize, Minimize, Maximize)
    val result = probid(decmat, weights, directions)
    val published = Array(0.6933, 0.7401, 0.2431, 0.6377, 0.5244)
    A.assert(Matrix.elementwise_equal(result.scores, published, 1e-4))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.6933278433926625, 0.7401212515941227, 0.24309154236733949, 0.6376898773323403, 0.5244471223451656), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(2.0, 1.0, 5.0, 3.0, 4.0), 1e-10))
  }

  test("PROBID with an even number of alternatives") {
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
    val result = probid(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.28946858982301965, 0.29560925302715774, 0.5953732784878214, 0.39991116302332835, 0.41182848077542483, 0.854584137842401, 0.3095633311374154, 0.41890625532934805), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(8.0, 7.0, 2.0, 5.0, 4.0, 1.0, 6.0, 3.0), 1e-10))
  }

  test("PROBID with identical alternatives") {
    val result = probid(Array(Array(2.0, 3.0), Array(2.0, 3.0)), Array(0.5, 0.5), Array(Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.5, 0.5), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(1.0, 1.0), 1e-10))
  }
}
