import munit.Assertions as A

import org.expr.mcdm.raps
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestRaps extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("RAPS, example of Urosevic et al. (2021)") {
    val decmat = Array(
      Array(0.4, 0.00235, 347.0, 101.5, 1500.0),
      Array(0.41, 0.00121, 348.0, 105.0, 1500.0),
      Array(0.29, 0.00235, 364.0, 97.5, 1500.0),
      Array(0.3, 0.00121, 385.0, 100.0, 1500.0),
      Array(0.43, 0.00235, 335.0, 125.0, 1600.0),
      Array(0.28, 0.00235, 365.0, 130.0, 1600.0),
      Array(0.45, 0.00121, 310.0, 140.0, 1700.0),
      Array(0.29, 0.00235, 320.0, 135.0, 1600.0),
      Array(0.4, 0.00062, 315.0, 175.0, 1700.0),
      Array(0.42, 0.00062, 325.0, 180.0, 1700.0),
      Array(0.28, 0.00121, 280.0, 165.0, 1700.0),
      Array(0.29, 0.00121, 220.0, 170.0, 1700.0)
    )
    val weights = Array(0.1197, 0.6482, 0.0597, 0.1627, 0.0098)
    val directions = Array(Minimize, Maximize, Minimize, Minimize, Minimize)
    val result = raps(decmat, weights, directions)
    val published = Array(0.9755, 0.5746, 0.9934, 0.595, 0.9533, 0.97, 0.5432, 0.9661, 0.3348, 0.3299, 0.5601, 0.5597)
    A.assert(Matrix.elementwise_equal(result.scores, published, 2e-3))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.9755047458410111, 0.5759027502693601, 0.993387631590009, 0.5962799370421986, 0.9533320222651791, 0.9700274129921148, 0.5445042879016022, 0.9660922559969234, 0.33540940291574534, 0.3305170683916845, 0.5614237445882415, 0.5610093409316211), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(2.0, 7.0, 1.0, 6.0, 5.0, 3.0, 10.0, 4.0, 11.0, 12.0, 8.0, 9.0), 1e-10))
  }

  test("RAPS with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = raps(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.3912253171262873, 0.9445708071543311, 0.5665533103237619, 0.773168052826482, 0.5424481613530041), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }

  test("RAPS with only minimized criteria") {
    val decmat = Array(
      Array(1.0, 2.0),
      Array(5.0, 4.0),
      Array(3.0, 3.0)
    )
    val weights = Array(0.5, 0.5)
    val directions = Array(Minimize, Minimize)
    val result = raps(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(1.0, 0.38078865529319544, 0.5270462766947298), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(1.0, 3.0, 2.0), 1e-10))
  }
}
