import munit.Assertions as A

import org.expr.mcdm.rams
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestRams extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("RAMS, example of Abdulaal and Bafail (2022)") {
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
    val result = rams(decmat, weights, directions)
    val published = Array(0.5238, 0.9644, 0.301, 0.5904, 0.3929, 0.6584, 0.4762, 0.9235, 0.3686, 0.4118, 0.3514, 0.3727, 0.4149, 0.5499, 0.4097, 0.5926)
    A.assert(Matrix.elementwise_equal(result.scores, published, 2e-4))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.5237744758042219, 0.9643615624701947, 0.30095199921129034, 0.5903980620297049, 0.3928871011806804, 0.6584204183217824, 0.4762014410076968, 0.9234856724229353, 0.36858632757760784, 0.41179356350496576, 0.35140628820946895, 0.3727035427355187, 0.4149407374898086, 0.5499449644885149, 0.40967284159713024, 0.5926250690891063), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(7.0, 1.0, 16.0, 5.0, 12.0, 3.0, 8.0, 2.0, 14.0, 10.0, 15.0, 13.0, 9.0, 6.0, 11.0, 4.0), 1e-10))
  }

  test("RAMS with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = rams(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.3921244369764196, 0.9530652303663866, 0.5618282501043076, 0.7667207043874974, 0.5379681423859802), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }
}
