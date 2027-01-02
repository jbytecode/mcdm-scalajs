import munit.Assertions as A

import org.expr.mcdm.Matrix
import org.expr.mcdm.fucom

class TestFucom extends munit.FunSuite {
  test("FUCOM - relative priorities") {
    val result = fucom(Array(2.1, 1.0, 3.0, 3.0, 7.0))

    val expected = Array(0.208, 0.437, 0.146, 0.146, 0.063)

    A.assert(Matrix.elementwise_equal(result.w, expected, 1e-3))
    A.assert(Math.abs(result.w.sum - 1.0) < 1e-12)
  }

  test("FUCOM - cumulative priorities") {
    val result = fucom(Array(1.0, 1.08, 1.08 * 1.25, 1.08 * 1.25 * 1.45))
    val expected = Array(0.315, 0.291, 0.233, 0.161)

    A.assert(Matrix.elementwise_equal(result.w, expected, 1e-3))
  }

  test("FUCOM - equal priorities") {
    val result = fucom(Array(1.0, 1.0, 1.0))

    A.assert(result.w.sameElements(Array(1.0 / 3.0, 1.0 / 3.0, 1.0 / 3.0)))
  }

  test("FUCOM - invalid priorities") {
    A.intercept[IllegalArgumentException](fucom(Array.empty))
    A.intercept[IllegalArgumentException](fucom(Array(2.0, 3.0, 4.0)))
    A.intercept[IllegalArgumentException](fucom(Array(1.0, 0.5, 4.0)))
  }
}
