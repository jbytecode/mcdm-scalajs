import munit.Assertions as A
import org.expr.mcdm.*

class TestRancom extends munit.FunSuite {
  test("RANCOM") {
    val result = rancom(Array(1.0,2.0,4.0,3.0))
    val expected = Array(0.4375,0.3125,0.0625,0.1875)
    A.assert(result.w.sameElements(expected))
  }

  test("RANCOM rejects invalid comparison matrices") {
    A.intercept[IllegalArgumentException](
      rancom(Array(Array(0.5,0.7),Array(0.3,0.5)))
    )
  }
}
