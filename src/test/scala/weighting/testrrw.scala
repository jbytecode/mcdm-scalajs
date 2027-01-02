import munit.Assertions as A
import org.expr.mcdm.*

class TestRrw extends munit.FunSuite {
  test("RRW") {
    val result = rrw(Array(1.0,2.0,3.0,4.0)).w
    val expected = Array(12.0,6.0,4.0,3.0).map(_ / 25.0)
    A.assert(Matrix.elementwise_equal(result, expected, 1e-12))
  }

  test("RRW rejects empty ranks") {
    A.intercept[IllegalArgumentException](rrw(Array.empty))
  }
}
