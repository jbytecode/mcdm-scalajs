import munit.Assertions as A
import org.expr.mcdm.*
import org.expr.mcdm.Direction.{Maximize,Minimize}

class TestSmartRanking extends munit.FunSuite:
  test("SMART grades and best alternative"):
    val decmat = Array(
      Array(20300.0,95.0),
      Array(25000.0,98.75),
      Array(40000.0,100.0)
    )
    val result = smart(
      decmat,
      Array(0.5,0.5),
      Array(Minimize,Maximize),
      Array(20000.0,95.0),
      Array(40000.0,100.0)
    )
    val expectedGrades = Array(
      Array(10.0,4.0),
      Array(6.0,6.0),
      Array(4.0,10.0)
    )
    A.assert(Matrix.elementwise_equal(result.grades,expectedGrades,1e-12))
    A.assertEquals(result.bestIndex,1)

  test("SMART grade levels"):
    val prices = Array.tabulate(7)(i =>
      20000.0 + 20000.0 / 64.0 * math.pow(2.0,i)
    )
    val reliabilities = Array.tabulate(7)(i =>
      100.0 - 5.0 / 64.0 * math.pow(2.0,i)
    )
    val decmat = prices.zip(reliabilities).map((price,reliability) =>
      Array(price,reliability)
    )
    val result = smart(
      decmat,
      Array(0.5,0.5),
      Array(Minimize,Maximize),
      Array(20000.0,95.0),
      Array(40000.0,100.0)
    )
    A.assert(Matrix.elementwise_equal(
      result.grades,
      Array.tabulate(7)(i => Array((10-i).toDouble,(10-i).toDouble)),
      1e-12
    ))

  test("SMART rejects invalid bounds"):
    A.intercept[IllegalArgumentException](smart(
      Array(Array(1.0,2.0)),
      Array(0.5,0.5),
      Array(Maximize,Maximize),
      Array(4.0,0.0),
      Array(0.0,4.0)
    ))
