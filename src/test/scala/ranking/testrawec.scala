import munit.Assertions as A

import org.expr.mcdm.rawec
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix
import org.expr.mcdm.Normalization

class TestRawec extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0

  test("RAWEC, example of Puska et al. (2024)") {
    val decmat = Array(
      Array(5.8, 35.9, 2.6, 10.0, 3.2, 75.0, 35.0, 8.0, 6.6, 3.4),
      Array(6.6, 36.0, 2.6, 25.0, 3.0, 70.0, 25.0, 5.0, 6.4, 4.2),
      Array(3.6, 20.8, 4.8, 5.0, 4.8, 70.0, 35.0, 10.0, 3.4, 4.6),
      Array(5.4, 37.0, 4.6, 6.0, 4.0, 90.0, 35.0, 10.0, 3.2, 4.2),
      Array(5.8, 105.0, 4.4, 6.0, 3.6, 70.0, 40.0, 15.0, 5.8, 3.8),
      Array(4.6, 88.0, 4.2, 6.0, 3.8, 70.0, 30.0, 15.0, 4.4, 4.6),
      Array(7.2, 170.0, 2.6, 15.0, 2.6, 80.0, 40.0, 5.0, 7.0, 4.2),
      Array(7.4, 21.0, 1.6, 120.0, 2.4, 80.0, 20.0, 3.0, 7.4, 4.8),
      Array(6.0, 36.0, 3.6, 6.0, 3.4, 70.0, 40.0, 15.0, 6.0, 4.4),
      Array(5.0, 44.0, 4.6, 6.0, 4.0, 70.0, 25.0, 11.0, 3.4, 4.2)
    )
    val weights = Array(0.1121, 0.1027, 0.1121, 0.1048, 0.1106, 0.0425, 0.1026, 0.0893, 0.1102, 0.1121)
    val directions = Array(Maximize, Maximize, Minimize, Minimize, Minimize, Minimize, Minimize, Minimize, Maximize, Minimize)
    val result = rawec(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.1022627557044186, 0.14343756908445754, -0.4859868591031251, -0.25984911697428487, -0.005665218741100211, -0.1269049421177769, 0.32384748408121655, 0.24731376875620079, -0.09296840018653439, -0.15858356090086564), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(4.0, 3.0, 10.0, 9.0, 5.0, 7.0, 1.0, 2.0, 6.0, 8.0), 1e-10))
  }

  test("RAWEC with other normalizations") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = rawec(decmat, weights, directions, Normalization.MaxMinRangeNormalization, Normalization.InverseMaxMinRangeNormalization)
    A.assert(Matrix.elementwise_equal(result.scores, Array(-0.92, 0.7749999999999999, -0.01666666666666666, 0.5266666666666667, -0.1383333333333334), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }

  test("RAWEC with identical alternatives") {
    val result = rawec(Array(Array(2.0, 3.0), Array(2.0, 3.0)), Array(0.5, 0.5), Array(Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.0, 0.0), 1e-12))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(1.0, 1.0), 1e-12))
  }
}
