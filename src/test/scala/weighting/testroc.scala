import munit.Assertions as A
import org.expr.mcdm.*

class TestRoc extends munit.FunSuite {
  test("ROC") {
    val result = roc(Array(1.0,2.0,3.0,4.0)).w
    val expected = Array(25.0,13.0,7.0,3.0).map(_ / 48.0)
    A.assert(Matrix.elementwise_equal(result, expected, 1e-12))
  }

  test("ROC keeps tied criteria weights in the original positions") {
    val result = roc(Array(1.0,2.0,2.0,4.0)).w
    val expected = Array(25.0/48.0,(13.0/48.0+7.0/48.0)/2.0,
      (13.0/48.0+7.0/48.0)/2.0,3.0/48.0)
    A.assert(Matrix.elementwise_equal(result, expected, 1e-12))
  }

  test("ROC follows reordered criteria") {
    val base = roc(Array(1.0,2.0,3.0,4.0)).w
    val reordered = roc(Array(2.0,1.0,4.0,3.0)).w
    A.assert(Matrix.elementwise_equal(reordered,
      Array(base(1),base(0),base(3),base(2)),1e-12))
  }

  test("ROC sums to one for small ranks") {
    for m <- 1 to 10 do
      val result = roc(Array.tabulate(m)(i => (i + 1).toDouble))
      A.assert(Math.abs(result.w.sum - 1.0) < 1e-12)
  }

  test("ROC rejects invalid ranks") {
    A.intercept[IllegalArgumentException](roc(Array.empty))
    A.intercept[IllegalArgumentException](roc(Array(1.0,Double.NaN)))
  }
}
