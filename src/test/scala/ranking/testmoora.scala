import munit.Assertions as A

import org.expr.mcdm.moora
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix
import org.expr.mcdm.MooraType

class TestMoora extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0

  test("MOORA Reference") {
    val decmat = Array(
      Array(100.0, 92.0, 10.0, 2.0, 80.0, 70.0, 95.0, 80.0),
      Array(80.0, 70.0, 8.0, 4.0, 100.0, 80.0, 80.0, 90.0),
      Array(90.0, 85.0, 5.0, 0.0, 75.0, 95.0, 70.0, 70.0),
      Array(70.0, 88.0, 20.0, 18.0, 60.0, 90.0, 95.0, 85.0)
    )
    val weights = Array(0.11, 0.035, 0.379, 0.384, 0.002, 0.002, 0.01, 0.077)
    val directions = Array(Maximize, Maximize, Maximize, Maximize, Maximize, Maximize, Maximize, Maximize)
    val result = moora(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.3315938731541169, 0.2901446390098523, 0.3730431072983815, 0.019265256092245782), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(3.0, 2.0, 4.0, 1.0), 1e-10))
  }

  test("MOORA Reference with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = moora(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.21130821751814977, 0.029769354074503013, 0.07043607250604993, 0.03696106354772865, 0.14087214501209983), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }

  test("MOORA Ratio, example of Kundakci (2016)") {
    val decmat = Array(
      Array(168000.0, 4.2, 35.0, 5.0, 5.0, 5.0, 5.0, 136.0, 109.0),
      Array(179697.0, 4.1, 34.5, 5.0, 4.0, 4.0, 5.0, 190.0, 107.0),
      Array(140600.0, 4.5, 33.0, 3.0, 3.0, 3.0, 3.0, 150.0, 119.0),
      Array(134950.0, 4.3, 28.0, 3.0, 2.0, 4.0, 4.0, 190.0, 112.0),
      Array(151980.0, 5.6, 35.0, 3.0, 4.0, 4.0, 3.0, 170.0, 147.0),
      Array(181632.0, 4.0, 35.0, 5.0, 3.0, 4.0, 5.0, 190.0, 106.0),
      Array(160620.0, 4.8, 33.0, 2.0, 3.0, 3.0, 2.0, 180.0, 125.0),
      Array(162900.0, 4.5, 35.4, 3.0, 4.0, 3.0, 2.0, 143.0, 119.0),
      Array(178000.0, 4.2, 32.0, 2.0, 3.0, 2.0, 3.0, 180.0, 110.0)
    )
    val weights = Array(0.2, 0.1684, 0.1579, 0.1474, 0.1158, 0.0842, 0.0737, 0.0421, 0.0105)
    val directions = Array(Minimize, Minimize, Maximize, Maximize, Maximize, Maximize, Maximize, Maximize, Minimize)
    val result = moora(decmat, weights, directions, mooraType = MooraType.Ratio)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.13489413914936565, 0.11647832078367353, 0.0627565796439602, 0.06656348556629459, 0.06687625630547807, 0.10685768975933238, 0.03301387703317765, 0.06114965130074492, 0.031152492476171283), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(1.0, 2.0, 6.0, 5.0, 4.0, 3.0, 8.0, 7.0, 9.0), 1e-10))
  }
}
