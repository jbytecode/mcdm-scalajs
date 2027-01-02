import munit.Assertions as A

import org.expr.mcdm.*
import org.expr.mcdm.Direction.{Maximize, Minimize}

class TestPromethee extends munit.FunSuite {
  test("PROMETHEE preference functions") {
    A.assertEquals(prometUShape(0.0, 1.0, 1.0), 0.0)
    A.assertEquals(prometUShape(1.0, 1.0, 1.0), 1.0)
    A.assertEquals(prometQuasi(0.0, 0.5, 1.0), 0.0)
    A.assertEquals(prometQuasi(0.6, 0.5, 1.0), 1.0)
    A.assertEquals(prometLevel(0.0, 0.5, 1.0), 0.0)
    A.assertEquals(prometLevel(0.6, 0.5, 0.9), 0.5)
    A.assertEquals(prometLevel(1.0, 0.5, 0.9), 1.0)
  }

  test("PROMETHEE example") {
    val decmat = Array(
      Array(42.0,35.0,43.0,51.0),
      Array(89.0,72.0,92.0,85.0),
      Array(14.0,85.0,17.0,40.0),
      Array(57.0,60.0,45.0,80.0),
      Array(48.0,32.0,43.0,40.0),
      Array(71.0,45.0,60.0,85.0),
      Array(69.0,40.0,72.0,55.0),
      Array(64.0,35.0,70.0,60.0)
    )
    val weights = Array(0.25,0.35,0.22,0.18)
    val directions = Array(Maximize,Maximize,Maximize,Maximize)
    val preferences = Array[PrometheePreference](
      prometLinear, prometVShape, prometLinear, prometLinear
    )
    val qs = Array(49.0,0.0,45.0,30.0)
    val ps = Array(100.0,98.0,95.0,80.0)
    val result = promethee(decmat, weights, directions, preferences, qs, ps)
    val expected = Array(-0.07,0.15,0.06,0.05,-0.10,0.0,-0.03,-0.06)

    A.assert(Matrix.elementwise_equal(result.scores, expected, 0.005))
    A.assertEquals(result.bestIndex, 2)
  }

  test("PROMETHEE all criteria minimized") {
    val decmat = Array(
      Array(42.0,35.0,43.0,51.0),
      Array(89.0,72.0,92.0,85.0),
      Array(14.0,85.0,17.0,40.0),
      Array(57.0,60.0,45.0,80.0),
      Array(48.0,32.0,43.0,40.0),
      Array(71.0,45.0,60.0,85.0),
      Array(69.0,40.0,72.0,55.0),
      Array(64.0,35.0,70.0,60.0)
    )
    val weights = Array(0.25,0.35,0.22,0.18)
    val directions = Array(Minimize,Minimize,Minimize,Minimize)
    val preferences = Array[PrometheePreference](
      prometLinear, prometVShape, prometLinear, prometLinear
    )
    val result = promethee(
      decmat,
      weights,
      directions,
      preferences,
      Array(49.0,0.0,45.0,30.0),
      Array(100.0,98.0,95.0,80.0)
    )
    val expected = Array(0.07,-0.15,-0.06,-0.05,0.10,0.0,0.03,0.06)

    A.assert(Matrix.elementwise_equal(result.scores, expected, 0.005))
    A.assertEquals(result.bestIndex, 5)
  }

  test("PROMETHEE U-shape preferences") {
    val decmat = Array(
      Array(1.0,9.0,4.0),
      Array(2.0,6.0,5.0),
      Array(3.0,3.0,8.0)
    )
    val directions = Array(Maximize,Minimize,Maximize)
    val preferences = Array[PrometheePreference](
      prometUShape, prometUShape, prometUShape
    )
    val result = promethee(
      decmat,
      Array(0.4,0.3,0.3),
      directions,
      preferences,
      Array.fill(3)(0.0),
      Array.fill(3)(0.0)
    )

    A.assert(Matrix.elementwise_equal(result.scores, Array(-1.0,0.0,1.0), 1e-10))
    A.assertEquals(result.bestIndex, 3)
  }

  test("PROMETHEE relations") {
    val positive = Array(0.5,0.5,0.4,0.6,0.3,0.3)
    val negative = Array(0.2,0.3,0.3,0.3,0.5,0.5)
    val result = partialRelations(positive, negative)

    A.assertEquals(result(0).toSeq, Seq(
      PrometheeRelation.Indifferent,
      PrometheeRelation.Preferred,
      PrometheeRelation.Preferred,
      PrometheeRelation.Incomparable,
      PrometheeRelation.Preferred,
      PrometheeRelation.Preferred
    ))
  }

  test("PROMETHEE normalizes weights") {
    val decmat = Array(
      Array(1.0,9.0,4.0),
      Array(2.0,6.0,5.0),
      Array(3.0,3.0,8.0)
    )
    val directions = Array(Maximize,Minimize,Maximize)
    val preferences = Array[PrometheePreference](
      prometVShape, prometVShape, prometVShape
    )
    val ps = Array(2.0,6.0,4.0)
    val normalized = promethee(
      decmat,
      Array(0.4,0.3,0.3),
      directions,
      preferences,
      Array.fill(3)(0.0),
      ps
    )
    val unnormalized = promethee(
      decmat,
      Array(4.0,3.0,3.0),
      directions,
      preferences,
      Array.fill(3)(0.0),
      ps
    )

    A.assert(Matrix.elementwise_equal(normalized.scores, unnormalized.scores, 1e-12))
    A.assert(Matrix.elementwise_equal(unnormalized.weights, Array(0.4,0.3,0.3), 1e-12))
  }
}
