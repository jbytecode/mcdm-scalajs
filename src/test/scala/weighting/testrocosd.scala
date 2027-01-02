import munit.Assertions as A
import org.expr.mcdm.*
import org.expr.mcdm.Direction.{Maximize,Minimize}

class TestRocosd extends munit.FunSuite:
  test("ROCOSD constant and equal criteria"):
    val result = rocosd(
      Array(
        Array(1.0,1.0),
        Array(2.0,2.0),
        Array(4.0,4.0)
      ),
      Array(Maximize,Maximize)
    )
    A.assert(result.w.sameElements(Array(0.5,0.5)))

  test("ROCOSD constant criterion"):
    val varying = Array(
      Array(21.0,5.0,3.0),
      Array(14.0,9.0,8.0),
      Array(17.0,2.0,5.0),
      Array(30.0,4.0,6.0)
    )
    val result = rocosd(
      varying,
      Array(Maximize,Minimize,Maximize)
    )
    A.assert(result.w.length == 3)
    A.assert(Math.abs(result.w.sum-1.0) < 1e-6)

  test("ROCOSD rejects invalid constraint indices"):
    A.intercept[IllegalArgumentException](rocosd(
      Array(Array(1.0,2.0),Array(2.0,1.0)),
      Array(Maximize,Maximize),
      constraints = Array((1,3))
    ))
