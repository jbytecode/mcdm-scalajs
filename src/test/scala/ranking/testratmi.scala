import munit.Assertions as A

import org.expr.mcdm.ratmi
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestRatmi extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("RATMI, example of Abdulaal and Bafail (2022)") {
    val decmat = Array(
      Array(80.0, 80.0, 1.37, 1.0),
      Array(185.0, 222.0, 1.66, 1.5),
      Array(36.0, 53.0, 0.9, 1.6),
      Array(110.0, 150.0, 1.1, 2.3),
      Array(62.0, 132.0, 1.2, 2.0),
      Array(128.0, 143.0, 1.43, 2.8),
      Array(84.0, 63.0, 1.13, 1.5),
      Array(180.0, 205.0, 1.37, 2.1),
      Array(46.0, 85.0, 1.06, 1.3),
      Array(70.0, 96.0, 1.29, 1.8),
      Array(28.0, 44.0, 0.96, 1.1),
      Array(52.0, 121.0, 1.17, 1.6),
      Array(54.0, 71.0, 1.41, 1.1),
      Array(103.0, 78.0, 1.62, 1.6),
      Array(59.0, 86.0, 1.05, 1.3),
      Array(110.0, 135.0, 1.35, 1.8)
    )
    val weights = Array(0.5405, 0.1802, 0.0688, 0.2015)
    val directions = Array(Maximize, Maximize, Minimize, Minimize)
    val result = ratmi(decmat, weights, directions)
    val published = Array(0.3396, 1.0, 0.0059, 0.4581, 0.1681, 0.5532, 0.2876, 0.9359, 0.1066, 0.195, 0.038, 0.1303, 0.1691, 0.3995, 0.1755, 0.4621)
    A.assert(Matrix.elementwise_equal(result.scores, published, 3e-4))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.3395834046748124, 1.0, 0.005898912066768406, 0.45808727578228636, 0.1681141410012397, 0.5532324888396125, 0.28758600025245706, 0.9359090435051786, 0.10655392903797656, 0.19498868629461807, 0.03802650111820001, 0.13029345663103792, 0.16908583216799145, 0.3994619094197147, 0.17553819920343455, 0.46212594339929536), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(7.0, 1.0, 16.0, 5.0, 12.0, 3.0, 8.0, 2.0, 14.0, 9.0, 15.0, 13.0, 11.0, 6.0, 10.0, 4.0), 1e-10))
  }

  test("RATMI with v = 0.3") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = ratmi(decmat, weights, directions, v = 0.3)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.0, 1.0, 0.3086992366995578, 0.6660497979234649, 0.2670680401119042), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }

  test("RATMI with identical alternatives") {
    val result = ratmi(Array(Array(2.0, 3.0), Array(2.0, 3.0)), Array(0.5, 0.5), Array(Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.0, 0.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(1.0, 1.0), 1e-10))
  }

  test("RATMI rejects v greater than 1") {
    intercept[IllegalArgumentException] {
      ratmi(Array(Array(2.0, 3.0), Array(2.0, 3.0)), Array(0.5, 0.5), Array(Maximize, Minimize), v = 1.5)
    }
  }
}
