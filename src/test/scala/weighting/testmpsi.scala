import munit.Assertions as A

import org.expr.mcdm.mpsi
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestMpsi extends munit.FunSuite {

  // Example of Gligoric et al. (2022), https://doi.org/10.3390/systems10060248
  val decmat = Array(
    Array(500.0, 300.0, 1.85, 70.0),
    Array(700.0, 750.0, 1.95, 120.0),
    Array(800.0, 200.0, 1.75, 80.0),
    Array(900.0, 600.0, 2.0, 60.0)
  )

  val directions = Array(Minimize, Maximize, Maximize, Minimize)

  test("MPSI gives the published weights") {
    val published = Array(0.1885, 0.5763, 0.0152, 0.22)
    val result = mpsi(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 1e-4))
  }

  test("MPSI matches JMcDM") {
    val expected = Array(0.18845652834301388, 0.5763470404531242, 0.015180569369077818, 0.22001586183478405)
    val result = mpsi(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("MPSI with mixed directions matches JMcDM") {
    val mixed = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val expected = Array(0.22913137338306233, 0.28768201341007965, 0.13088852560287043, 0.3522980876039877)
    val result = mpsi(mixed, Array(Maximize, Minimize, Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("MPSI with constant criteria") {
    val constant = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val expected = Array(0.0, 0.56343792633015, 0.43656207366984995)
    val result = mpsi(constant, Array(Maximize, Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))

    // The weights are equal if none of the criteria varies
    val same = mpsi(Array.fill(3, 3)(0.1), Array(Maximize, Minimize, Maximize))
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }
}
