import munit.Assertions as A

import org.expr.mcdm.*
import org.expr.mcdm.Direction.{Maximize, Minimize}

class TestRegime extends munit.FunSuite {
  test("REGIME example") {
    val decmat = Array(
      Array(3.0,2.0,1.0,1.0),
      Array(2.0,1.0,2.0,3.0),
      Array(1.0,3.0,3.0,2.0)
    )
    val weights = Array(0.4,0.3,0.2,0.1)
    val directions = Array(Maximize,Maximize,Maximize,Maximize)
    val result = regime(decmat,weights,directions)

    A.assert(result.regimes(0)(1).sameElements(Array(1,1,-1,-1)))
    A.assert(result.regimes(0)(2).sameElements(Array(1,-1,-1,-1)))
    A.assert(result.regimes(1)(2).sameElements(Array(1,-1,-1,1)))
    A.assert(Matrix.elementwise_equal(
      result.guideIndices,
      Array(Array(0.0,0.4,-0.2),Array(-0.4,0.0,0.0),Array(0.2,0.0,0.0)),
      1e-10
    ))
    A.assert(Matrix.elementwise_equal(
      result.dominanceMatrix,
      Array(Array(0.0,1.0,0.0),Array(0.0,0.0,0.5),Array(1.0,0.5,0.0)),
      1e-12
    ))
    A.assert(Matrix.elementwise_equal(result.scores,Array(0.5,0.25,0.75),1e-12))
    A.assertEquals(result.ranking.toSeq,Seq(3,1,2))
    A.assertEquals(result.bestIndex,3)
  }

  test("REGIME ties") {
    val tied = Array(
      Array(2.0,2.0,1.0,1.0),
      Array(2.0,1.0,2.0,3.0),
      Array(1.0,3.0,3.0,2.0)
    )
    val result = regime(tied,Array(0.4,0.3,0.2,0.1),
      Array(Maximize,Maximize,Maximize,Maximize))
    A.assert(result.regimes(0)(1).sameElements(Array(0,1,-1,-1)))

    val equal = regime(
      Array(Array(1.0,2.0),Array(1.0,2.0),Array(1.0,2.0)),
      Array(0.5,0.5),
      Array(Maximize,Minimize)
    )
    A.assert(Matrix.elementwise_equal(equal.scores,Array(0.5,0.5,0.5),1e-12))
  }

  test("REGIME directions and order of values") {
    val decmat = Array(
      Array(3.0,2.0,1.0,1.0),
      Array(2.0,1.0,2.0,3.0),
      Array(1.0,3.0,3.0,2.0)
    )
    val weights = Array(0.4,0.3,0.2,0.1)
    val directions = Array(Minimize,Maximize,Minimize,Maximize)
    val base = regime(
      Array(Array(-3.0,2.0,-1.0,1.0),
        Array(-2.0,1.0,-2.0,3.0),
        Array(-1.0,3.0,-3.0,2.0)),
      weights,
      Array(Maximize,Maximize,Maximize,Maximize)
    )
    val result = regime(decmat,weights,directions)

    A.assert(Matrix.elementwise_equal(result.scores,base.scores,1e-12))
  }

  test("REGIME rejects invalid problems") {
    A.intercept[IllegalArgumentException](regime(
      Array(Array(1.0,2.0)),
      Array(0.5,0.5),
      Array(Maximize,Maximize)
    ))
    A.intercept[IllegalArgumentException](regime(
      Array(Array(1.0,2.0),Array(2.0,1.0)),
      Array(0.5),
      Array(Maximize,Maximize)
    ))
  }
}
