import munit.Assertions as A
import org.expr.mcdm.*
import org.expr.mcdm.Direction.Maximize

class TestElectre123 extends munit.FunSuite {
  test("ELECTRE I kernel and circuit") {
    val decmat = Array(
      Array(3.0,1.0,2.0),
      Array(2.0,3.0,1.0),
      Array(1.0,2.0,3.0),
      Array(0.0,0.0,0.0)
    )
    val result = electre1(
      decmat,
      Array(1.0/3.0,1.0/3.0,1.0/3.0),
      Array(Maximize,Maximize,Maximize),
      c = 0.6,
      d = 0.7
    )
    A.assertEquals(result.circuits.toSeq.flatten.map(_ + 1).toSet,Set(1,2,3))
  }

  test("ELECTRE I concordance and outranking") {
    val decmat = Array(
      Array(1.0,2.0),
      Array(3.0,5.0)
    )
    val result = electre1(
      decmat,
      Array(0.5,0.5),
      Array(Maximize,Maximize),
      c = 0.5,
      d = 1.0
    )
    A.assert(result.outranking(1)(0))
  }

  test("ELECTRE II strong and weak relations") {
    val decmat = Array(
      Array(1.0,2.0,1.0),
      Array(3.0,5.0,3.0),
      Array(3.0,5.0,3.0)
    )
    val result = electre2(
      decmat,
      Array(1.0/3.0,1.0/3.0,1.0/3.0),
      Array(Maximize,Maximize,Maximize)
    )
    A.assert(result.ranking.nonEmpty)
  }

  test("ELECTRE III credibility veto") {
    val decmat = Array(Array(10.0,0.0),Array(0.0,6.0))
    val noVeto = electre3(
      decmat,
      Array(0.6,0.4),
      Array(Maximize,Maximize),
      Array(1.0,1.0),
      Array(2.0,2.0),
      None
    )
    val veto = electre3(
      decmat,
      Array(0.6,0.4),
      Array(Maximize,Maximize),
      Array(1.0,1.0),
      Array(2.0,2.0),
      Some(Array(Double.PositiveInfinity,6.0))
    )
    A.assert(noVeto.credibility(0)(1) > 0.0)
    A.assertEquals(veto.credibility(0)(1),0.0)
  }

  test("ELECTRE thresholds are validated") {
    val decmat = Array(Array(1.0,2.0),Array(2.0,1.0))
    A.intercept[IllegalArgumentException](electre1(
      decmat,
      Array(0.5,0.5),
      Array(Maximize,Maximize),
      c = 1.2
    ))
    A.intercept[IllegalArgumentException](electre2(
      decmat,
      Array(0.5,0.5),
      Array(Maximize,Maximize),
      c = (0.9,0.8,0.7)
    ))
  }
}
