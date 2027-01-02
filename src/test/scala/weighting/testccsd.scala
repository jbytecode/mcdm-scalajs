import munit.Assertions as A

import org.expr.mcdm.ccsd
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestCcsd extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("CCSD, example of Ulutas et al. (2020)") {
    val decmat = Array(
      Array(660.0, 1000.0, 1600.0, 18.0, 1200.0),
      Array(800.0, 1000.0, 1600.0, 24.0, 900.0),
      Array(980.0, 1000.0, 2500.0, 24.0, 900.0),
      Array(920.0, 1500.0, 1600.0, 24.0, 900.0),
      Array(1380.0, 1500.0, 1500.0, 24.0, 1150.0),
      Array(1230.0, 1000.0, 1600.0, 24.0, 1150.0),
      Array(680.0, 1500.0, 1600.0, 18.0, 1100.0),
      Array(960.0, 2000.0, 1600.0, 12.0, 1150.0)
    )
    val directions = Array(Minimize, Maximize, Maximize, Maximize, Maximize)
    val published = Array(0.1833, 0.1942, 0.1707, 0.2114, 0.2404)
    val result = ccsd(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 1e-4))
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.183277295252854, 0.194181478757167, 0.17071426971986076, 0.21135417709120913, 0.24047277917890914), 1e-10))
  }

  test("CCSD with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = ccsd(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.3620456937785686, 0.14070143776796676, 0.3510251292693613, 0.1462277391841033), 1e-10))
  }

  test("CCSD with constant criteria") {
    val decmat = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val directions = Array(Maximize, Maximize, Maximize)
    val result = ccsd(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.0, 0.5094866463747671, 0.4905133536252329), 1e-10))

    // The weights are equal if none of the criteria varies
    val same = ccsd(Array.fill(3, 3)(0.1), directions)
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }

  test("CCSD with perfectly correlated criteria") {
    val result = ccsd(Array(Array(1.0, 2.0), Array(2.0, 4.0), Array(4.0, 8.0)), Array(Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.5, 0.5), 1e-10))
  }

  test("CCSD converges for weights that oscillate without averaging") {
    val decmat = Array(
      Array(5.0, 1.0, 7.0, 2.0),
      Array(6.0, 2.0, 5.0, 3.0),
      Array(5.0, 2.0, 6.0, 6.0),
      Array(9.0, 1.0, 1.0, 1.0),
      Array(5.0, 9.0, 2.0, 8.0)
    )
    val directions = Array(Maximize, Maximize, Maximize, Maximize)
    val result = ccsd(decmat, directions)
    A.assert(result.converged)
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.29061488211125613, 0.282081481864851, 0.28589855629509026, 0.14140507972880273), 1e-9))
    A.assert(!ccsd(decmat, directions, maxiter = 1).converged)
  }
}
