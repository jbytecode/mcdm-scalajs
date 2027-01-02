import munit.Assertions as A

import org.expr.mcdm.wedba
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestWedba extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("WEDBA, example of Rao and Singh (2012)") {
    val decmat = Array(
      Array(102.0, 3000.0, 200.0, 94.0, 0.1364),
      Array(84.0, 1800.0, 140.0, 82.0, 0.6667),
      Array(123.0, 2200.0, 230.0, 56.0, 0.5),
      Array(224.0, 2500.0, 180.0, 98.0, 0.3333)
    )
    val weights = Array(0.1159, 0.2065, 0.2429, 0.3395, 0.0952)
    val directions = Array(Minimize, Maximize, Maximize, Maximize, Maximize)
    val result = wedba(decmat, weights, directions)
    val published = Array(0.7512, 0.4189, 0.4319, 0.6344)
    A.assert(Matrix.elementwise_equal(result.scores, published, 2e-4))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.7512572703018737, 0.4189675827273975, 0.4318702849885543, 0.6343932393022723), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(1.0, 4.0, 3.0, 2.0), 1e-10))
  }

  test("WEDBA with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = wedba(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.07155530670477815, 0.8182945602096944, 0.30828693972658766, 0.6104652348178221, 0.28833045347273056), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }

  test("WEDBA with a constant criterion") {
    val decmat = Array(
      Array(1.0, 7.0),
      Array(2.0, 7.0),
      Array(3.0, 7.0)
    )
    val weights = Array(0.5, 0.5)
    val directions = Array(Maximize, Maximize)
    val result = wedba(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.0, 0.5, 1.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(3.0, 2.0, 1.0), 1e-10))
  }

  test("WEDBA with identical alternatives") {
    val result = wedba(Array(Array(2.0, 3.0), Array(2.0, 3.0)), Array(0.5, 0.5), Array(Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.scores, Array(0.5, 0.5), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(1.0, 1.0), 1e-10))
  }
}
