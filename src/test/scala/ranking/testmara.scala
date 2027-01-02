import munit.Assertions as A

import org.expr.mcdm.*
import org.expr.mcdm.Direction.{Maximize, Minimize}

class TestMara extends munit.FunSuite {
  test("MARA paper example") {
    val decmat = Array(
      Array(500.0,300.0,1.85,70.0),
      Array(700.0,750.0,1.95,120.0),
      Array(800.0,200.0,1.75,80.0),
      Array(900.0,600.0,2.0,60.0)
    )
    val weights = Array(0.1885,0.5763,0.0152,0.22)
    val directions = Array(Minimize,Maximize,Maximize,Minimize)
    val result = mara(decmat,weights,directions)

    A.assert(Matrix.elementwise_equal(result.optimalAlternative,weights,1e-10))
    A.assert(Math.abs(result.optimalArea - 0.5) < 1e-10)
    A.assert(Matrix.elementwise_equal(
      result.areas,
      Array(0.3108,0.4179,0.2249,0.4005),
      1e-4
    ))
    A.assert(Matrix.elementwise_equal(
      result.scores,
      Array(0.1892,0.0821,0.2751,0.0995),
      1e-4
    ))
    A.assertEquals(result.ranking.toSeq,Seq(2,4,1,3))
    A.assertEquals(result.bestIndex,2)
  }

  test("MARA ranking matches SAW") {
    val decmat = Array(
      Array(500.0,300.0,1.85,70.0),
      Array(700.0,750.0,1.95,120.0),
      Array(800.0,200.0,1.75,80.0),
      Array(900.0,600.0,2.0,60.0)
    )
    val weights = Array(0.1885,0.5763,0.0152,0.22)
    val directions = Array(Minimize,Maximize,Maximize,Minimize)
    val maraResult = mara(decmat,weights,directions)
    val sawResult = saw(decmat,weights,directions)
    A.assertEquals(maraResult.ranking.toSeq,sawResult.ranks
      .zipWithIndex.sortBy((rank, _) => rank)
      .map((_, index) => index + 1).toSeq)
  }

  test("MARA custom normalization") {
    val decmat = Array(
      Array(500.0,300.0,1.85,70.0),
      Array(700.0,750.0,1.95,120.0),
      Array(800.0,200.0,1.75,80.0),
      Array(900.0,600.0,2.0,60.0)
    )
    val result = mara(
      decmat,
      Array(0.1885,0.5763,0.0152,0.22),
      Array(Minimize,Maximize,Maximize,Minimize),
      Normalization.MaxMinRangeNormalization
    )
    val normalized = Normalization.MaxMinRangeNormalization(
      decmat,
      Array(0.1885,0.5763,0.0152,0.22),
      Array(Minimize,Maximize,Maximize,Minimize)
    )
    A.assert(Matrix.elementwise_equal(
      result.normalizedDecisionMatrix,
      normalized,
      1e-12
    ))
  }

  test("MARA single directions") {
    val maximize = mara(
      Array(Array(1.0,2.0),Array(2.0,4.0)),
      Array(0.5,0.5),
      Array(Maximize,Maximize)
    )
    A.assert(Matrix.elementwise_equal(maximize.scores,Array(0.25,0.0),1e-12))

    val minimize = mara(
      Array(Array(1.0,2.0),Array(2.0,4.0)),
      Array(0.5,0.5),
      Array(Minimize,Minimize)
    )
    A.assert(Matrix.elementwise_equal(minimize.scores,Array(0.0,0.25),1e-12))
  }
}
