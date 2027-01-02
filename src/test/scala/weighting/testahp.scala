import munit.Assertions as A
import org.expr.mcdm.*

class TestAhp extends munit.FunSuite {
  test("AHP random index") {
    A.assertEquals(ahpRI(1),0.0)
    A.assertEquals(ahpRI(2),0.0)
    A.assertEquals(ahpRI(3),0.58)
    A.assertEquals(ahpRI(16),1.59)
  }

  test("AHP consistency") {
    val matrix = Array(
      Array(1.0,7.0,1.0/5.0,1.0/8.0,1.0/2.0,1.0/3.0,1.0/5.0,1.0),
      Array(1.0/7.0,1.0,1.0/8.0,1.0/9.0,1.0/4.0,1.0/5.0,1.0/9.0,1.0/8.0),
      Array(5.0,8.0,1.0,1.0/3.0,4.0,2.0,1.0,1.0),
      Array(8.0,9.0,3.0,1.0,7.0,5.0,3.0,3.0),
      Array(2.0,4.0,1.0/4.0,1.0/7.0,1.0,1.0/2.0,1.0/5.0,1.0/5.0),
      Array(3.0,5.0,1.0/2.0,1.0/5.0,2.0,1.0,1.0/3.0,1.0/3.0),
      Array(5.0,9.0,1.0,1.0/3.0,5.0,3.0,1.0,1.0),
      Array(1.0,8.0,1.0,1.0/3.0,5.0,3.0,1.0,1.0)
    )
    val result = ahpConsistency(matrix)

    A.assert(result.isConsistent)
    A.assert(Math.abs(result.lambdaMax-8.72642777111301) < 1e-5)
    A.assert(Math.abs(result.ci-0.10377539587328702) < 1e-5)
    A.assert(Math.abs(result.cr-0.07359957154133831) < 1e-5)
  }

  test("AHP scores and best alternative") {
    val criteria = Array(
      Array(1.0,7.0,1.0/5.0,1.0/8.0,1.0/2.0,1.0/3.0,1.0/5.0,1.0),
      Array(1.0/7.0,1.0,1.0/8.0,1.0/9.0,1.0/4.0,1.0/5.0,1.0/9.0,1.0/8.0),
      Array(5.0,8.0,1.0,1.0/3.0,4.0,2.0,1.0,1.0),
      Array(8.0,9.0,3.0,1.0,7.0,5.0,3.0,3.0),
      Array(2.0,4.0,1.0/4.0,1.0/7.0,1.0,1.0/2.0,1.0/5.0,1.0/5.0),
      Array(3.0,5.0,1.0/2.0,1.0/5.0,2.0,1.0,1.0/3.0,1.0/3.0),
      Array(5.0,9.0,1.0,1.0/3.0,5.0,3.0,1.0,1.0),
      Array(1.0,8.0,1.0,1.0/3.0,5.0,3.0,1.0,1.0)
    )
    val alternatives = Array(
      Array(Array(1.0,3.0,1.0/5.0,2.0),Array(1.0/3.0,1.0,1.0/7.0,1.0/3.0),Array(5.0,7.0,1.0,4.0),Array(1.0/2.0,3.0,1.0/4.0,1.0)),
      Array(Array(1.0,1.0/2.0,4.0,5.0),Array(2.0,1.0,6.0,7.0),Array(1.0/4.0,1.0/6.0,1.0,3.0),Array(1.0/5.0,1.0/7.0,1.0/3.0,1.0)),
      Array(Array(1.0,1.0/2.0,1.0/6.0,3.0),Array(2.0,1.0,1.0/4.0,5.0),Array(6.0,4.0,1.0,9.0),Array(1.0/3.0,1.0/5.0,1.0/9.0,1.0)),
      Array(Array(1.0,7.0,1.0/4.0,2.0),Array(1.0/7.0,1.0,1.0/9.0,1.0/5.0),Array(4.0,9.0,1.0,5.0),Array(1.0/2.0,5.0,1.0/5.0,1.0)),
      Array(Array(1.0,6.0,2.0,3.0),Array(1.0/6.0,1.0,1.0/4.0,1.0/3.0),Array(1.0/2.0,4.0,1.0,2.0),Array(1.0/3.0,3.0,1.0/2.0,1.0)),
      Array(Array(1.0,1.0/4.0,1.0/2.0,1.0/7.0),Array(4.0,1.0,2.0,1.0/3.0),Array(2.0,1.0/2.0,1.0,1.0/5.0),Array(7.0,3.0,5.0,1.0)),
      Array(Array(1.0,3.0,7.0,1.0),Array(1.0/3.0,1.0,4.0,1.0/3.0),Array(1.0/7.0,1.0/4.0,1.0,1.0/7.0),Array(1.0,3.0,7.0,1.0)),
      Array(Array(1.0,2.0,5.0,8.0),Array(1.0/2.0,1.0,3.0,6.0),Array(1.0/5.0,1.0/3.0,1.0,3.0),Array(1.0/8.0,1.0/6.0,1.0/3.0,1.0))
    )
    val asByCriterion = Array.tabulate(8)(j =>
      Array.tabulate(4,4)((i,k) =>
        alternatives(j)(i)(k)
      )
    )
    val result = ahp(asByCriterion,criteria)
    val expected = Array(0.2801050,0.1482273,0.3813036,0.1903641)
    A.assert(Matrix.elementwise_equal(result.scores,expected,1e-5))
    A.assertEquals(result.bestIndex,3)
  }

  test("AHP rejects invalid matrices") {
    A.intercept[IllegalArgumentException](ahp(
      Array(Array(Array(1.0))),
      Array(Array(1.0,2.0),Array(0.5,1.0))
    ))
  }
}
