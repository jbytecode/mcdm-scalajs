import munit.Assertions as A
import org.expr.mcdm.*

class TestWings extends munit.FunSuite {
  test("WINGS weights") {
    val result = wings(Array(
      Array(3.0,2.0,0.0),
      Array(0.0,2.0,1.0),
      Array(1.0,0.0,1.0)
    ))
    val expected = Array(0.463,0.342,0.195)

    A.assert(Math.abs(result.w.sum - 1.0) < 1e-12)
    A.assert(Matrix.elementwise_equal(result.w, expected, 1e-3))
  }

  test("WINGS negative influences") {
    val matrix = Array(
      Array(3.0,0.0,3.0,0.0,0.0,8.0),
      Array(0.0,4.0,0.0,0.0,0.0,-3.0),
      Array(0.0,5.0,5.0,0.0,0.0,0.0),
      Array(0.0,0.0,-4.0,7.0,4.0,6.0),
      Array(0.0,0.0,0.0,-3.0,2.0,-5.0),
      Array(0.0,0.0,0.0,0.0,0.0,0.0)
    )
    val result = wings(matrix)
    val largest = (result.impact ++ result.receptivity).map(math.abs).max
    val impact = result.impact.map(_ / largest)
    val receptivity = result.receptivity.map(_ / largest)

    val expectedImpact = Array(1.0,0.0700,0.7185,0.8747,-0.4498,0.0)
    val expectedReceptivity = Array(0.2065,0.6539,0.2767,0.2722,0.4242,0.3801)
    A.assert(Matrix.elementwise_equal(impact, expectedImpact, 1.01e-4))
    A.assert(Matrix.elementwise_equal(receptivity, expectedReceptivity, 1.01e-4))
  }

  test("WINGS scale does not change weights") {
    val matrix = Array(
      Array(3.0,2.0,0.0),
      Array(0.0,2.0,1.0),
      Array(1.0,0.0,1.0)
    )
    A.assert(Matrix.elementwise_equal(
      wings(matrix).w,
      wings(matrix.map(_.map(_ * 2.0))).w,
      1e-12
    ))
  }

  test("WINGS independent criteria") {
    val result = wings(Array(Array(3.0,0.0),Array(0.0,1.0)))
    val expected = Array(3.0,1.0/3.0).map(v => v / (3.0 + 1.0/3.0))
    A.assert(Matrix.elementwise_equal(result.w, expected, 1e-12))
  }

  test("WINGS rejects invalid matrices") {
    A.intercept[IllegalArgumentException](wings(Array(Array(1.0,2.0,3.0),Array(4.0,5.0,6.0))))
    A.intercept[IllegalArgumentException](wings(Array(Array(-1.0,2.0),Array(3.0,4.0))))
    A.intercept[IllegalArgumentException](wings(Array(Array(1.0,Double.NaN),Array(2.0,3.0))))
  }
}
