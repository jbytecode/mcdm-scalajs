import munit.Assertions as A

import org.expr.mcdm.oreste
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix
import org.expr.mcdm.OresteRelation

class TestOreste extends munit.FunSuite {

  // The expected values are generated with JMcDM 0.9.0 unless they are given as published

  test("ORESTE, example of Adali and Isik (2017)") {
    val decmat = Array(
      Array(7.0, 2.0, 3.0, 1.0, 1.0, 4.0, 3.0),
      Array(1.0, 7.0, 5.0, 1.0, 3.0, 1.0, 5.0),
      Array(2.0, 3.0, 3.0, 2.0, 2.0, 4.0, 1.0),
      Array(2.0, 4.0, 4.0, 1.0, 2.0, 3.0, 4.0),
      Array(6.0, 1.0, 1.0, 3.0, 4.0, 5.0, 2.0),
      Array(4.0, 6.0, 2.0, 3.0, 2.0, 2.0, 2.0),
      Array(5.0, 4.0, 1.0, 2.0, 2.0, 5.0, 3.0)
    )
    val weights = Array(0.2, 0.25, 0.12, 0.17, 0.12, 0.06, 0.08)
    val directions = Array(Minimize, Minimize, Minimize, Minimize, Minimize, Minimize, Minimize)
    val result = oreste(decmat, weights, directions, beta = Some(0.02), gamma = Some(2.5), cstar = Some(0.05))
    val published = Array(169.5, 190.5, 147.5, 172.0, 197.0, 173.5, 175.0)
    A.assert(Matrix.elementwise_equal(result.scores, published, 1e-10))
    A.assert(Matrix.elementwise_equal(result.scores, Array(169.5, 190.5, 147.5, 172.0, 197.0, 173.5, 175.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(2.0, 6.0, 1.0, 3.0, 7.0, 4.0, 5.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.preferenceIntensities(0), Array(0.0, 0.23639455782312926, 0.0935374149659864, 0.12244897959183673, 0.22108843537414966, 0.19047619047619047, 0.13435374149659865), 1e-10))
    val symbols = result.relations.map(_.map {
      case OresteRelation.Preferred    => '>'
      case OresteRelation.NotPreferred => '<'
      case OresteRelation.Indifferent  => 'I'
      case OresteRelation.Incomparable => 'R'
    }.mkString)
    assertEquals(symbols.toSeq, Seq("I><R>RR", "<I<<RRR", ">>I>>>>", "R><I>RR", "<R<<I<<", "RR<R>IR", "RR<R>RI"))
  }

  test("ORESTE with mixed directions and the default thresholds") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = oreste(decmat, weights, directions)
    A.assert(Matrix.elementwise_equal(result.scores, Array(65.5, 19.5, 45.5, 37.5, 42.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 4.0, 2.0, 3.0), 1e-10))
    val symbols = result.relations.map(_.map {
      case OresteRelation.Preferred    => '>'
      case OresteRelation.NotPreferred => '<'
      case OresteRelation.Indifferent  => 'I'
      case OresteRelation.Incomparable => 'R'
    }.mkString)
    assertEquals(symbols.toSeq, Seq("I<<<<", ">I>>>", "><I<R", "><>IR", "><RRI"))
  }

  test("ORESTE with r = 2") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = oreste(decmat, weights, directions, r = 2.0, alpha = 0.3)
    A.assert(Matrix.elementwise_equal(result.scores, Array(70.0, 16.5, 44.0, 36.0, 43.5), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 4.0, 2.0, 3.0), 1e-10))
  }

  test("ORESTE with r = -1") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = oreste(decmat, weights, directions, r = -1.0, alpha = 0.3)
    A.assert(Matrix.elementwise_equal(result.scores, Array(63.0, 15.0, 50.0, 40.0, 42.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 4.0, 2.0, 3.0), 1e-10))
  }

  test("ORESTE with r = Inf") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = oreste(decmat, weights, directions, r = Double.PositiveInfinity, alpha = 0.3)
    A.assert(Matrix.elementwise_equal(result.scores, Array(68.5, 24.0, 40.0, 31.5, 46.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 3.0, 2.0, 4.0), 1e-10))
  }

  test("ORESTE with r = -Inf") {
    val decmat = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val weights = Array(0.30000000000000004, 0.6000000000000001, 0.8999999999999999, 1.2000000000000002)
    val directions = Array(Maximize, Minimize, Maximize, Minimize)
    val result = oreste(decmat, weights, directions, r = Double.NegativeInfinity, alpha = 0.3)
    A.assert(Matrix.elementwise_equal(result.scores, Array(52.0, 25.0, 49.0, 45.0, 39.0), 1e-10))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(5.0, 1.0, 4.0, 3.0, 2.0), 1e-10))
  }
}
