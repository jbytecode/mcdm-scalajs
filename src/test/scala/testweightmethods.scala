import munit.Assertions as A

import org.expr.mcdm.*

class TestWeightMethods extends munit.FunSuite {
  test("SWARA") {
    val result = swara(Array(0.0, 0.0, 0.35, 0.2, 0.3, 0.0, 0.4))
    val expected = Array(0.215, 0.215, 0.159, 0.133, 0.102, 0.102, 0.073)
    A.assert(Matrix.elementwise_equal(result.w, expected, 6e-4))
  }

  test("PIPRECIA-S") {
    val result = piprecias(Array(1.0, 0.9, 0.8, 0.65, 0.6))
    val expected = Array(0.24, 0.22, 0.20, 0.18, 0.17)
    A.assert(Matrix.elementwise_equal(result.w, expected, 6e-3))
  }

  test("SMART weights") {
    val result = smartweights(Array(8.0, 7.0, 4.0, 6.0, 5.0, 9.0))
    val expected = Array(0.237, 0.167, 0.059, 0.118, 0.084, 0.335)
    A.assert(Matrix.elementwise_equal(result, expected, 6e-4))
  }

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

  test("SBWM") {
    val result = sbwm(Array(1.0,4.0,5.0,9.0), Array(9.0,3.0,2.0,1.0))
    val expected = Array(0.620,0.180,0.131,0.068)
    A.assert(Matrix.elementwise_equal(result.w, expected, 1e-3))
  }

  test("RANCOM") {
    val result = rancom(Array(1.0,2.0,4.0,3.0))
    val expected = Array(0.4375,0.3125,0.0625,0.1875)
    A.assert(result.w.sameElements(expected))
  }

  test("RRW and RSW") {
    A.assert(Matrix.elementwise_equal(rrw(Array(1.0,2.0,3.0,4.0)).w,
      Array(12.0,6.0,4.0,3.0).map(_ / 25.0), 1e-12))
    A.assert(Matrix.elementwise_equal(rsw(Array(1.0,2.0,3.0,4.0)).w,
      Array(4.0,3.0,2.0,1.0).map(_ / 10.0), 1e-12))
  }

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

  test("invalid weight method inputs") {
    A.intercept[IllegalArgumentException](swara(Array(0.1,0.2)))
    A.intercept[IllegalArgumentException](piprecias(Array(0.9,1.0)))
    A.intercept[IllegalArgumentException](smartweights(Array.empty))
    A.intercept[IllegalArgumentException](siwec(Array(Array(0.0,0.0))))
    A.intercept[IllegalArgumentException](sbwm(Array(2.0,3.0),Array(3.0,1.0)))
    A.intercept[IllegalArgumentException](rancom(Array(Array(0.5,0.7),Array(0.3,0.5))))
    A.intercept[IllegalArgumentException](rrw(Array.empty))
    A.intercept[IllegalArgumentException](rsw(Array.empty))
  }
}
