import munit.Assertions as A

import org.expr.mcdm.mcrat
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestMcrat extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("MCRAT, example of Urosevic et al. (2021)") {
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
    val result = mcrat(decmat, weights, directions)
    val published = Array(0.45847, 0.2528, 0.46299, 0.25725, 0.45271, 0.45707, 0.24568, 0.45605, 0.13803, 0.13704, 0.24956, 0.24947)
    A.assert(Matrix.elementwise_equal(result.scores, published, 1e-3))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.45836087694081173, 0.25342995473589475, 0.4628830289185193, 0.2578776633257883, 0.45260305317568394, 0.4569547156996125, 0.24629962289254004, 0.4559380612875535, 0.13835708777953187, 0.1373638742562137, 0.2501878568586571, 0.25009396224026914), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(2.0, 7.0, 1.0, 6.0, 5.0, 3.0, 10.0, 4.0, 11.0, 12.0, 8.0, 9.0), 1e-10))
  }

  test("MCRAT with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = mcrat(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.11003695201409992, 0.28514693182963213, 0.16661221280345223, 0.2259537996322866, 0.15969181750004005), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }
}
