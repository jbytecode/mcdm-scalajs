import munit.Assertions as A

import org.expr.mcdm.*
import org.expr.mcdm.Direction.{Maximize, Minimize}

class TestMaut extends munit.FunSuite {
  test("MAUT utility functions") {
    val utilities = Array[MarginalUtility](
      mautLinear,
      mautExp,
      mautLog,
      mautLn,
      mautStep(4)
    )
    utilities.foreach(u =>
      A.assert(Math.abs(u(0.0)) < 1e-12)
      A.assert(Math.abs(u(1.0) - 1.0) < 1e-12)
    )
    A.assert(Math.abs(mautExp(0.5) - (math.exp(0.25)-1.0)/(math.E-1.0)) < 1e-12)
    A.assert(Math.abs(mautLog(0.5)-math.log10(5.5)) < 1e-12)
    A.assert(Math.abs(mautLn(0.5)-math.log((math.E-1.0)*0.5+1.0)) < 1e-12)
    A.assert(Matrix.elementwise_equal(
      Array(0.0,0.25,0.5,1.0).map(mautQuadratic),
      Array(1.0,0.25,0.0,1.0),
      1e-12
    ))
    A.assert(Matrix.elementwise_equal(
      Array(0.0,0.1,0.25,0.3,0.75,1.0).map(mautStep(4)),
      Array(0.0,0.25,0.25,0.5,0.75,1.0),
      1e-12
    ))
  }

  test("MAUT exponential and logarithmic utilities") {
    val decmat = Array(
      Array(10.0,200.0),
      Array(15.0,300.0),
      Array(20.0,400.0)
    )
    val result = maut(
      decmat,
      Array(0.6,0.4),
      Array(Maximize,Minimize),
      Some(Array[MarginalUtility](mautExp,mautLog))
    )
    val expectedNormalized = Array(
      Array(0.0,1.0),
      Array(0.5,0.5),
      Array(1.0,0.0)
    )
    val expectedScores = Array(
      0.4,
      0.6*mautExp(0.5)+0.4*mautLog(0.5),
      0.6
    )
    A.assert(Matrix.elementwise_equal(
      result.normalizedDecisionMatrix,
      expectedNormalized,
      1e-12
    ))
    A.assert(Matrix.elementwise_equal(result.scores,expectedScores,1e-12))
    A.assertEquals(result.ranking.toSeq,Seq(3,1,2))
  }

  test("MAUT default utilities match weighted normalized values") {
    val decmat = Array(
      Array(10.0,200.0),
      Array(15.0,300.0),
      Array(20.0,400.0)
    )
    val result = maut(
      decmat,
      Array(0.6,0.4),
      Array(Maximize,Minimize)
    )
    val expected = Array(0.4,0.5,0.6)
    A.assert(Matrix.elementwise_equal(result.scores,expected,1e-12))
  }

  test("MAUT constant criterion and custom utility") {
    val decmat = Array(
      Array(1.0,5.0),
      Array(2.0,5.0),
      Array(3.0,5.0)
    )
    val custom = maut(
      decmat,
      Array(0.5,0.5),
      Array(Maximize,Minimize),
      Some(Array[MarginalUtility](x => x*x,math.sqrt))
    )
    A.assert(Matrix.elementwise_equal(custom.scores,Array(0.0,0.125,0.5),1e-12))
  }

  test("MAUT rejects invalid utility vectors") {
    A.intercept[IllegalArgumentException](mautStep(0))
    A.intercept[IllegalArgumentException](maut(
      Array(Array(10.0,200.0),Array(15.0,300.0)),
      Array(0.5,0.5),
      Array(Maximize,Minimize),
      Some(Array[MarginalUtility](mautLinear))
    ))
  }
}
