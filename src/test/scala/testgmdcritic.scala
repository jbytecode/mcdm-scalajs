import munit.Assertions as A

import org.expr.mcdm.gmdcritic
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestGmdcritic extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("GMDCRITIC, example of Krishnan et al. (2026)") {
    val decmat = Array(
      Array(75.0, 69.0, 73.0, 61.0, 44.0, 68.0, 18.0, 62.0, 14.5, 8.2),
      Array(74.0, 67.0, 72.0, 60.0, 42.0, 70.0, 17.0, 64.0, 14.0, 7.9),
      Array(72.0, 65.0, 70.0, 58.0, 40.0, 71.0, 18.0, 65.0, 13.8, 7.8),
      Array(77.0, 70.0, 75.0, 63.0, 46.0, 73.0, 16.0, 67.0, 13.5, 7.5),
      Array(79.0, 72.0, 76.0, 65.0, 48.0, 74.0, 16.0, 68.0, 13.2, 7.2),
      Array(80.0, 74.0, 78.0, 66.0, 50.0, 76.0, 15.0, 70.0, 13.0, 7.0),
      Array(82.0, 76.0, 80.0, 68.0, 52.0, 78.0, 15.0, 72.0, 12.8, 6.8),
      Array(84.0, 78.0, 82.0, 70.0, 55.0, 80.0, 14.0, 74.0, 12.5, 6.5),
      Array(85.0, 80.0, 83.0, 72.0, 57.0, 82.0, 14.0, 75.0, 12.2, 6.2),
      Array(87.0, 82.0, 85.0, 74.0, 60.0, 84.0, 13.0, 77.0, 12.0, 6.0),
      Array(88.0, 84.0, 87.0, 76.0, 63.0, 86.0, 13.0, 79.0, 11.8, 5.8),
      Array(90.0, 86.0, 88.0, 78.0, 66.0, 88.0, 12.0, 81.0, 11.5, 5.5),
      Array(91.0, 88.0, 90.0, 80.0, 69.0, 90.0, 12.0, 83.0, 11.2, 5.2),
      Array(93.0, 90.0, 92.0, 82.0, 72.0, 92.0, 11.0, 85.0, 11.0, 5.0),
      Array(99.0, 130.0, 98.0, 120.0, 150.0, 140.0, 5.0, 140.0, 25.0, 1.0)
    )
    val directions = Array(Maximize, Maximize, Maximize, Maximize, Maximize, Maximize, Minimize, Maximize, Minimize, Minimize)
    val published = Array(0.0949, 0.0611, 0.0958, 0.0612, 0.0628, 0.0618, 0.0663, 0.0624, 0.3716, 0.062)
    val result = gmdcritic(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 1e-4))
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.09489261891542695, 0.061133633955825696, 0.09581529181770901, 0.06121111688764136, 0.0628090791080958, 0.061838344504363436, 0.06635699168793165, 0.062382150190679324, 0.37154872441454156, 0.062012048517785225), 1e-10))
  }

  test("GMDCRITIC with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = gmdcritic(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.35514530777998543, 0.17685958632856544, 0.2842964083263383, 0.18369869756511095), 1e-10))
  }

  test("GMDCRITIC with constant criteria") {
    val decmat = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val directions = Array(Maximize, Maximize, Maximize)
    val result = gmdcritic(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.0, 0.5112781954887218, 0.48872180451127817), 1e-10))

    // The weights are equal if none of the criteria varies
    val same = gmdcritic(Array.fill(3, 3)(0.1), directions)
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }

  test("GMDCRITIC with perfectly correlated criteria") {
    val result = gmdcritic(Array(Array(1.0, 2.0), Array(2.0, 4.0), Array(4.0, 8.0)), Array(Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.5, 0.5), 1e-10))
  }
}
