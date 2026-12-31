package org.expr.mcdm

case class TodimResult(
    ratings: Mat,
    normalizedMatrix: Mat,
    dominanceMatrix: Mat,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
TODIM as implemented in JMcDM. The values of a criterion are rated from 0 to 10 by the
percentage of the alternatives that they are not worse than. The score is the rescaled
sum of the weighted differences of the normalized ratings, between 0 and 1.

A greater rating is better for all of the criteria, so the ratings are normalized as
maximized criteria. JMcDM 0.9.0 normalizes them with the original directions, which
reverses the order of the minimized criteria.

Gomes, L. F. A. M. and Lima, M. M. P. P. (1991), Foundations of Computing and Decision
Sciences 16(3-4), 1-16.
 */
def todim(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.MaxMinRangeNormalization
): TodimResult =

  val n = decmat.length
  val w = weights.map(_ / weights.sum)

  val ratings = decmat.transpose
    .zip(directions)
    .map((col, direction) =>
      col.map { x =>
        val count = direction match
          case Direction.Maximize => col.count(_ <= x)
          case Direction.Minimize => col.count(_ >= x)
        math.rint(count.toDouble / n * 10.0)
      }
    )
    .transpose

  val normalizedMatrix = normalization(ratings, w, directions.map(_ => Direction.Maximize))

  val dominanceMatrix = normalizedMatrix.map(a =>
    normalizedMatrix.map(b => Matrix.sumproduct(Matrix.subtract(a, b), w))
  )

  val dominances = Matrix.rowsums(dominanceMatrix)

  val scores =
    dominances.map(d => (d - dominances.min) / (dominances.max - dominances.min))

  TodimResult(ratings, normalizedMatrix, dominanceMatrix, scores, ranksfromscores(scores))
