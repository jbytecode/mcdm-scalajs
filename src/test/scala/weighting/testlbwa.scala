import munit.Assertions as A

import org.expr.mcdm.Matrix
import org.expr.mcdm.lbwa

class TestLbwa extends munit.FunSuite {
  test("LBWA - reference example") {
    val levels = Array(1, 1, 1, 2, 1, 1, 1, 2)
    val values = Array(4.0, 0.0, 5.0, 2.0, 2.0, 4.0, 3.0, 1.0)

    val result = lbwa(levels, values)
    val expected = Array(0.121, 0.191, 0.111, 0.084,
      0.148, 0.121, 0.134, 0.089)

    A.assertEquals(result.elasticity, 7.0)
    A.assert(Matrix.elementwise_equal(result.w, expected, 6e-4))
    A.assert(Math.abs(result.w.sum - 1.0) < 1e-12)
  }

  test("LBWA - second reference example") {
    val levels = Array(1, 7, 2, 2, 1, 4, 7, 1, 1)
    val values = Array(4.0, 1.0, 1.0, 2.0, 0.0, 2.0, 3.0, 1.0, 2.0)

    val result = lbwa(levels, values)
    val expected = Array(0.124, 0.031, 0.102, 0.093, 0.224,
      0.051, 0.029, 0.186, 0.160)

    A.assertEquals(result.elasticity, 5.0)
    A.assert(Matrix.elementwise_equal(result.w, expected, 6e-4))
  }

  test("LBWA - custom elasticity") {
    val levels = Array(1, 1, 1, 3)
    val values = Array(2.0, 1.0, 0.0, 3.0)

    val defaultResult = lbwa(levels, values)
    val customResult = lbwa(levels, values, Some(4.0))
    val expected = Array(0.244, 0.293, 0.366, 0.097)

    A.assert(Matrix.elementwise_equal(defaultResult.w, expected, 1e-3))
    A.assert(Matrix.elementwise_equal(customResult.w, defaultResult.w, 1e-12))
  }

  test("LBWA - invalid inputs") {
    A.intercept[IllegalArgumentException](lbwa(Array(1, 1), Array(0.0, 1.0, 2.0)))
    A.intercept[IllegalArgumentException](lbwa(Array(0, 1), Array(0.0, 0.0)))
    A.intercept[IllegalArgumentException](lbwa(Array(1, 1), Array(0.0, -1.0)))
    A.intercept[IllegalArgumentException](lbwa(Array(1, 2), Array(1.0, 0.0)))
    A.intercept[IllegalArgumentException](lbwa(Array(1, 1), Array(0.0, 3.0)))
    A.intercept[IllegalArgumentException](lbwa(
      Array(1, 1, 1, 3),
      Array(2.0, 1.0, 0.0, 3.0),
      Some(3.0)
    ))
    A.intercept[IllegalArgumentException](lbwa(Array.empty, Array.empty))
  }
}
