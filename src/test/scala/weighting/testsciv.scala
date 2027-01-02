import munit.Assertions as A

import org.expr.mcdm.sciv
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestSciv extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("SCIV, example of Akogul (2026)") {
    val decmat = Array(
      Array(464.0, 73.6, 7.0, 6.4),
      Array(400.0, 89.4, 18.0, 5.1),
      Array(213.0, 65.1, 6.0, 6.5),
      Array(279.0, 78.2, 9.0, 6.5),
      Array(400.0, 55.2, 13.0, 6.0),
      Array(161.0, 82.7, 3.0, 5.3)
    )
    val directions = Array(Minimize, Maximize, Minimize, Maximize)
    val published = Array(0.0505, 0.224, 0.473, 0.2525)
    val result = sciv(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 1.5e-4))
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.050508747723628705, 0.22401884367585895, 0.4729286699823689, 0.2525437386181435), 1e-10))
  }

  test("SCIV with mixed directions") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = sciv(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.15, 0.35, 0.15, 0.35), 1e-10))
  }

  test("SCIV with constant criteria") {
    val decmat = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val directions = Array(Maximize, Maximize, Maximize)
    val result = sciv(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.0, 0.5, 0.5), 1e-10))

    // The weights are equal if none of the criteria varies
    val same = sciv(Array.fill(3, 3)(0.1), directions)
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }

  test("SCIV requires three alternatives and three criteria") {
    intercept[IllegalArgumentException] { sciv(Array(Array(1.0, 2.0), Array(2.0, 4.0), Array(4.0, 8.0)), Array(Maximize, Maximize)) }
    intercept[IllegalArgumentException] { sciv(Array.fill(2, 3)(1.0), Array(Maximize, Maximize, Maximize)) }
  }
}
