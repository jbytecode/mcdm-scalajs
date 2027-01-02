import munit.Assertions as A
import org.expr.mcdm.*

class TestPiprecias extends munit.FunSuite {
  test("PIPRECIA-S") {
    val result = piprecias(Array(1.0, 0.9, 0.8, 0.65, 0.6))
    val expected = Array(0.24, 0.22, 0.20, 0.18, 0.17)
    A.assert(Matrix.elementwise_equal(result.w, expected, 6e-3))
  }

  test("PIPRECIA-S rejects invalid inputs") {
    A.intercept[IllegalArgumentException](piprecias(Array(0.9, 1.0)))
  }
}
