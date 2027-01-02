import munit.Assertions as A
import org.expr.mcdm.*

class TestSwara extends munit.FunSuite {
  test("SWARA") {
    val result = swara(Array(0.0, 0.0, 0.35, 0.2, 0.3, 0.0, 0.4))
    val expected = Array(0.215, 0.215, 0.159, 0.133, 0.102, 0.102, 0.073)
    A.assert(Matrix.elementwise_equal(result.w, expected, 6e-4))
  }

  test("SWARA rejects invalid inputs") {
    A.intercept[IllegalArgumentException](swara(Array(0.1, 0.2)))
  }
}
