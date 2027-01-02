import munit.Assertions as A
import org.expr.mcdm.*

class TestSiwec extends munit.FunSuite {
  test("SIWEC") {
    val ratings = Array(
      Array(8.0,10.0,7.0,9.0,9.0,5.0,7.0,9.0,7.0,4.0,4.0),
      Array(9.0,9.0,7.0,8.0,9.0,6.0,7.0,9.0,6.0,4.0,4.0),
      Array(9.0,8.0,7.0,9.0,9.0,5.0,7.0,10.0,5.0,4.0,4.0),
      Array(10.0,8.0,7.0,8.0,9.0,6.0,7.0,8.0,5.0,3.0,4.0),
      Array(9.0,9.0,9.0,8.0,9.0,7.0,7.0,8.0,5.0,5.0,4.0),
      Array(9.0,10.0,8.0,8.0,8.0,7.0,6.0,8.0,4.0,5.0,5.0),
      Array(9.0,10.0,7.0,8.0,9.0,7.0,8.0,8.0,5.0,5.0,3.0)
    )
    val expected = Array(0.116,0.117,0.095,0.107,0.114,0.078,0.090,0.110,0.068,0.055,0.051)
    A.assert(Matrix.elementwise_equal(siwec(ratings).w, expected, 6e-4))
  }

  test("SIWEC rejects zero ratings") {
    A.intercept[IllegalArgumentException](siwec(Array(Array(0.0, 0.0))))
  }
}
