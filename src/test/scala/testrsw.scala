import munit.Assertions as A
import org.expr.mcdm.*

class TestRsw extends munit.FunSuite {
  test("RSW") {
    val result = rsw(Array(1.0,2.0,3.0,4.0)).w
    val expected = Array(4.0,3.0,2.0,1.0).map(_ / 10.0)
    A.assert(Matrix.elementwise_equal(result, expected, 1e-12))
  }

  test("RSW rejects empty ranks") {
    A.intercept[IllegalArgumentException](rsw(Array.empty))
  }
}
