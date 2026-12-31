import munit.Assertions as A

import org.expr.mcdm.logsta
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestLogsta extends munit.FunSuite {

  // Example of Stevic et al. (2025), https://doi.org/10.2507/IJSIMM24-4-738
  val decmat = Array(
    Array(368.0, 262.0, 495.0, 198.0, 618.0),
    Array(988.0, 336.0, 780.0, 31.0, 860.0),
    Array(38.0, 680.0, 716.0, 745.0, 806.0),
    Array(886.0, 137.0, 904.0, 501.0, 577.0),
    Array(914.0, 722.0, 891.0, 480.0, 183.0),
    Array(797.0, 107.0, 335.0, 905.0, 240.0),
    Array(99.0, 654.0, 699.0, 610.0, 887.0)
  )

  val directions = Array(Maximize, Maximize, Maximize, Maximize, Maximize)

  test("LOGSTA gives the published weights") {
    val published = Array(0.3064, 0.1909, 0.0781, 0.2799, 0.1447)
    val result = logsta(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 1e-4))
  }

  test("LOGSTA matches JMcDM") {
    val expected = Array(0.3064310235969955, 0.19091995905978792, 0.07806844578239451, 0.27985822390613563, 0.14472234765468656)
    val result = logsta(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("LOGSTA with mixed directions matches JMcDM") {
    val mixed = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val expected = Array(0.576388340105377, 0.06247060362629018, 0.20530110002871407, 0.1558399562396188)
    val result = logsta(mixed, Array(Maximize, Minimize, Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("LOGSTA with constant criteria") {
    val constant = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val expected = Array(0.0, 0.6586643196618194, 0.3413356803381806)
    val result = logsta(constant, Array(Maximize, Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))

    // The weights are equal if none of the criteria varies
    val same = logsta(Array.fill(3, 3)(0.1), Array(Maximize, Minimize, Maximize))
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }

  test("LOGSTA rejects values that are not positive") {
    intercept[IllegalArgumentException] {
      logsta(Array(Array(0.0, 1.0), Array(2.0, 3.0)), Array(Maximize, Maximize))
    }
  }
}
