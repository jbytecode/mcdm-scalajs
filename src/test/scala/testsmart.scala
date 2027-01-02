import munit.Assertions as A
import org.expr.mcdm.*

class TestSmartWeights extends munit.FunSuite {
  test("SMART weights") {
    val result = smartweights(Array(8.0, 7.0, 4.0, 6.0, 5.0, 9.0))
    val expected = Array(0.237, 0.167, 0.059, 0.118, 0.084, 0.335)
    A.assert(Matrix.elementwise_equal(result, expected, 6e-4))
  }

  test("SMART weights rejects empty grades") {
    A.intercept[IllegalArgumentException](smartweights(Array.empty))
  }
}
