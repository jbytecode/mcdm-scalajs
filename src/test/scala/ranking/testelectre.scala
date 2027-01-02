import munit.Assertions as A
import org.expr.mcdm.*
import org.expr.mcdm.Direction.{Maximize, Minimize}

class TestElectreGeneral extends munit.FunSuite:
  test("General ELECTRE example"):
    val decmat = Array(
      Array(100.0,92.0,10.0,2.0,80.0,70.0,95.0,80.0),
      Array(80.0,70.0,8.0,4.0,100.0,80.0,80.0,90.0),
      Array(90.0,85.0,5.0,0.0,75.0,95.0,70.0,70.0),
      Array(70.0,88.0,20.0,18.0,60.0,90.0,95.0,85.0)
    )
    val weights = Array(0.110,0.035,0.379,0.384,0.002,0.002,0.010,0.077)
    val directions = Array.fill(8)(Maximize)
    val result = electre(decmat,weights,directions)

    A.assertEquals(result.bestIndex.toSeq,Seq(4))
    A.assert(Matrix.elementwise_equal(
      result.c,
      Array(0.3693693693693696,0.01501501501501501,
        -2.473473473473473,2.0890890890890894),
      1e-6
    ))
    A.assert(Matrix.elementwise_equal(
      result.d,
      Array(0.1914244325928971,-0.19039293350192432,
        2.884307608766315,-2.885339107857288),
      1e-6
    ))

  test("General ELECTRE two-candidate tie"):
    val decmat = Array(
      Array(4.0,2.0,1.0,4.0),
      Array(2.0,4.0,3.0,2.0),
      Array(1.0,3.0,4.0,1.0),
      Array(4.0,1.0,2.0,3.0)
    )
    val result = electre(
      decmat,
      Array(0.25,0.25,0.25,0.25),
      Array(Maximize,Maximize,Maximize,Maximize)
    )
    A.assert(result.bestIndex.length >= 1)

  test("General ELECTRE custom normalization"):
    val decmat = Array(
      Array(1.0,9.0),
      Array(2.0,6.0),
      Array(3.0,3.0)
    )
    val result = electre(
      decmat,
      Array(0.5,0.5),
      Array(Maximize,Minimize),
      Normalization.MaxMinRangeNormalization
    )
    A.assert(result.bestIndex.nonEmpty)
