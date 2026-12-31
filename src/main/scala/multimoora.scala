package org.expr.mcdm

case class MultimooraResult(
    ratioScores: Vec,
    referenceScores: Vec,
    multiplicativeScores: Vec,
    rankMatrix: Mat,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
MULTIMOORA. The alternatives are ranked by the ratio system, the reference point
approach, and the full multiplicative form. The score is the number of the alternatives
dominated by an alternative minus the number of the alternatives that dominate it, where
an alternative dominates another one if it is better in the majority of the three
rankings. Equal scores are ordered by the sum of the three ranks.

Brauers, W. K. M. and Zavadskas, E. K. (2010), https://doi.org/10.3846/tede.2010.01
 */
def multimoora(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.VectorNormNormalization
): MultimooraResult =

  val w = weights.map(_ / weights.sum)

  val ratio = moora(decmat, w, directions, normalization, MooraType.Ratio)
  val reference = moora(decmat, w, directions, normalization, MooraType.Reference)

  val exponents =
    w.zip(directions).map((x, direction) => if direction == Direction.Maximize then x else -x)

  val multiplicativeScores =
    ratio.normalizedMatrix.map(row => row.zip(exponents).map(math.pow(_, _)).product)

  val rankMatrix =
    Array(ratio.ranks, reference.ranks, ranksfromscores(multiplicativeScores)).transpose

  def dominance(a: Vec, b: Vec): Double = Matrix.subtract(b, a).map(_.sign).sum.sign

  val scores = rankMatrix.map(a => rankMatrix.map(b => dominance(a, b)).sum)

  val ranksums = Matrix.rowsums(rankMatrix)

  val ranks = Array.tabulate(scores.length)(i =>
    1.0 + scores.indices.count(k =>
      scores(k) > scores(i) || (scores(k) == scores(i) && ranksums(k) < ranksums(i))
    )
  )

  MultimooraResult(
    ratio.scores,
    reference.scores,
    multiplicativeScores,
    rankMatrix,
    scores,
    ranks
  )
