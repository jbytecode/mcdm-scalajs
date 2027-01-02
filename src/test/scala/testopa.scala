import munit.Assertions as A
import org.expr.mcdm.*

class TestOpa extends munit.FunSuite {
  test("OPA") {
    val result = opa(
      Array(1,2),
      Array(Array(1.0,2.0), Array(2.0,1.0)),
      Array(
        Array(Array(1.0,2.0),Array(3.0,1.0),Array(2.0,3.0)),
        Array(Array(1.0,3.0),Array(2.0,1.0),Array(3.0,2.0))
      )
    )
    val criteria = Array(0.555556,0.444444)
    val scores = Array(0.425926,0.351852,0.222222)
    A.assert(Matrix.elementwise_equal(result.w, criteria, 1e-6))
    A.assert(Matrix.elementwise_equal(result.scores, scores, 1e-6))
  }
}
