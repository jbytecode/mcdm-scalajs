import munit.Assertions as A

import org.expr.mcdm.*
import org.expr.mcdm.Direction.{Maximize, Minimize}

class TestMacbeth extends munit.FunSuite {
  test("MACBETH paper example") {
    val decmat = Array(
      Array(102.0,3000.0,200.0,94.0,1.0),
      Array(84.0,1800.0,140.0,82.0,4.0),
      Array(123.0,2200.0,230.0,56.0,3.0),
      Array(224.0,2500.0,180.0,98.0,2.0)
    )
    val result = macbeth(
      decmat,
      Array(0.1159,0.2065,0.2429,0.3395,0.0952),
      Array(Minimize,Maximize,Maximize,Maximize,Maximize),
      Some(Array(84.0,3000.0,230.0,98.0,6.0)),
      Some(Array(246.4,1620.0,126.0,50.4,0.0))
    )

    A.assertEquals(result.ranking.toSeq,Seq(1,4,3,2))
    A.assertEquals(result.bestIndex,1)
  }

  test("MACBETH default reference levels") {
    val decmat = Array(
      Array(102.0,3000.0,200.0,94.0,1.0),
      Array(84.0,1800.0,140.0,82.0,4.0),
      Array(123.0,2200.0,230.0,56.0,3.0),
      Array(224.0,2500.0,180.0,98.0,2.0)
    )
    val result = macbeth(
      decmat,
      Array(0.1159,0.2065,0.2429,0.3395,0.0952),
      Array(Minimize,Maximize,Maximize,Maximize,Maximize)
    )
    A.assert(result.good.sameElements(Array(84.0,3000.0,230.0,98.0,4.0)))
    A.assert(result.neutral.sameElements(Array(224.0,1800.0,140.0,56.0,1.0)))
  }

  test("MACBETH constant criterion") {
    val result = macbeth(
      Array(Array(1.0,5.0),Array(2.0,5.0),Array(3.0,5.0)),
      Array(0.5,0.5),
      Array(Maximize,Minimize)
    )
    A.assert(Matrix.elementwise_equal(
      result.scores,
      Array(0.0,25.0,50.0),
      1e-12
    ))
  }

  test("MACBETH values outside reference levels") {
    val result = macbeth(
      Array(Array(0.0,0.0),Array(10.0,10.0),Array(30.0,30.0)),
      Array(0.5,0.5),
      Array(Maximize,Minimize),
      Some(Array(20.0,10.0)),
      Some(Array(10.0,20.0))
    )
    A.assert(Matrix.elementwise_equal(
      result.scaledDecisionMatrix,
      Array(Array(-100.0,200.0),Array(0.0,100.0),Array(200.0,-100.0)),
      1e-12
    ))
  }

  test("MACBETH rejects invalid reference levels") {
    val decmat = Array(Array(102.0,3000.0),Array(84.0,1800.0))
    A.intercept[IllegalArgumentException](macbeth(
      decmat,
      Array(0.5,0.5),
      Array(Maximize,Maximize),
      Some(Array(84.0,3000.0)),
      Some(Array(224.0,1800.0))
    ))
  }
}
