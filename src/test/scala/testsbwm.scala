import munit.Assertions as A
import org.expr.mcdm.*

class TestSbwm extends munit.FunSuite {
  test("SBWM") {
    val result = sbwm(Array(1.0,4.0,5.0,9.0), Array(9.0,3.0,2.0,1.0))
    val expected = Array(0.620,0.180,0.131,0.068)
    A.assert(Matrix.elementwise_equal(result.w, expected, 1e-3))
  }

  test("SBWM rejects invalid preferences") {
    A.intercept[IllegalArgumentException](sbwm(Array(2.0,3.0), Array(3.0,1.0)))
  }
}
