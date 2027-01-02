import munit.Assertions as A

import org.expr.mcdm.*
import org.expr.mcdm.Direction.{Maximize, Minimize}

class TestRafsi extends munit.FunSuite {
  test("RAFSI paper example") {
    val decmat = Array(
      Array(180.0,10.5,15.5,160.0,3.7),
      Array(165.0,9.2,16.5,131.0,5.0),
      Array(160.0,8.8,14.0,125.0,4.5),
      Array(170.0,9.5,16.0,135.0,3.4),
      Array(185.0,10.0,14.5,143.0,4.3),
      Array(167.0,8.9,15.1,140.0,4.1)
    )
    val weights = Array(0.35,0.25,0.15,0.15,0.1)
    val directions = Array(Maximize,Maximize,Minimize,Minimize,Maximize)
    val result = rafsi(
      decmat,
      weights,
      directions,
      Some(Array(200.0,12.0,10.0,100.0,8.0)),
      Some(Array(120.0,6.0,20.0,200.0,2.0))
    )
    val expected = Array(0.5081,0.4522,0.4381,0.4560,0.5299,0.4373)

    A.assert(Matrix.elementwise_equal(result.scores, expected, 1e-4))
    A.assertEquals(result.ranking.toSeq, Seq(5,1,4,2,3,6))
    A.assertEquals(result.bestIndex, 5)
  }

  test("RAFSI rank reversal") {
    val decmat = Array(
      Array(180.0,10.5,15.5,160.0,3.7),
      Array(165.0,9.2,16.5,131.0,5.0),
      Array(160.0,8.8,14.0,125.0,4.5),
      Array(170.0,9.5,16.0,135.0,3.4),
      Array(185.0,10.0,14.5,143.0,4.3),
      Array(167.0,8.9,15.1,140.0,4.1)
    )
    val weights = Array(0.35,0.25,0.15,0.15,0.1)
    val directions = Array(Maximize,Maximize,Minimize,Minimize,Maximize)
    val ideal = Some(Array(200.0,12.0,10.0,100.0,8.0))
    val antiIdeal = Some(Array(120.0,6.0,20.0,200.0,2.0))
    val full = rafsi(decmat, weights, directions, ideal, antiIdeal)
    val reduced = rafsi(decmat.take(5), weights, directions, ideal, antiIdeal)

    A.assert(Matrix.elementwise_equal(reduced.scores, full.scores.take(5), 1e-12))
  }

  test("RAFSI common interval bounds") {
    val decmat = Array(
      Array(200.0,100.0),
      Array(120.0,200.0)
    )
    val result = rafsi(
      decmat,
      Array(0.5,0.5),
      Array(Maximize,Minimize),
      Some(Array(200.0,100.0)),
      Some(Array(120.0,200.0))
    )
    A.assert(Matrix.elementwise_equal(
      result.standardizedDecisionMatrix,
      Array(Array(6.0,1.0),Array(1.0,6.0)),
      1e-12
    ))
  }

  test("RAFSI values better than ideal are clipped") {
    val expected = rafsi(
      Array(Array(200.0,100.0),Array(120.0,200.0)),
      Array(0.5,0.5),
      Array(Maximize,Minimize),
      Some(Array(200.0,100.0)),
      Some(Array(120.0,200.0))
    )
    val clipped = rafsi(
      Array(Array(250.0,50.0),Array(120.0,200.0)),
      Array(0.5,0.5),
      Array(Maximize,Minimize),
      Some(Array(200.0,100.0)),
      Some(Array(120.0,200.0))
    )

    A.assert(Matrix.elementwise_equal(clipped.scores, expected.scores, 1e-12))
  }

  test("RAFSI default ideals") {
    val result = rafsi(
      Array(Array(1.0,1.0),Array(2.0,2.0),Array(3.0,3.0)),
      Array(0.5,0.5),
      Array(Maximize,Minimize)
    )
    A.assert(result.ideal.sameElements(Array(6.0,0.5)))
    A.assert(result.antiIdeal.sameElements(Array(0.5,6.0)))
  }

  test("RAFSI rejects invalid inputs") {
    val decmat = Array(Array(180.0,10.5),Array(165.0,9.2))
    val weights = Array(0.5,0.5)
    val directions = Array(Maximize,Maximize)

    A.intercept[IllegalArgumentException](rafsi(
      decmat,weights,directions,
      Some(Array(200.0,12.0)),
      Some(Array(120.0,6.0)),
      n1 = 6.0,nk = 1.0
    ))
    A.intercept[IllegalArgumentException](rafsi(
      Array(Array(0.0,1.0),Array(1.0,2.0)),
      weights,
      Array(Maximize,Maximize)
    ))
    A.intercept[IllegalArgumentException](rafsi(
      decmat,
      weights,
      directions,
      Some(Array(1.0,12.0)),
      Some(Array(120.0,6.0))
    ))
  }
}
