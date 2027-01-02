package org.expr.mcdm

case class SyaiResult(
    normalizedMatrix: Mat,
    weightedNormalizedMatrix: Mat,
    distanceToIdeal: Vec,
    distanceToAntiIdeal: Vec,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
SYAI (Simplified Yielded Aggregation Index). beta is the weight of the distance to the
ideal solution, between 0 and 1. Higher scores are better.

Wan Abdul Rahman, W. S. I. et al. (2025), European Journal of Pure and Applied
Mathematics 18.4, 6560.
 */
def syai(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.TargetRangeNormalization,
    beta: Double = 0.5
): SyaiResult =

  require(beta > 0.0 && beta < 1.0, "beta must be between 0 and 1")

  val w = weights.map(_ / weights.sum)

  val normalizedMatrix = normalization(decmat, w, directions)

  val weightedNormalizedMatrix = Matrix.weightizeColumns(normalizedMatrix, w)

  def distancesTo(point: Vec): Vec =
    weightedNormalizedMatrix.map(row => Matrix.subtract(row, point).map(math.abs).sum)

  val distanceToIdeal = distancesTo(Matrix.colmaxs(weightedNormalizedMatrix))
  val distanceToAntiIdeal = distancesTo(Matrix.colmins(weightedNormalizedMatrix))

  val scores = distanceToIdeal.zip(distanceToAntiIdeal).map { (dplus, dminus) =>
    val denominator = beta * dplus + (1.0 - beta) * dminus
    // Both distances are zero if all of the alternatives are identical
    if denominator == 0.0 then 0.0 else (1.0 - beta) * dminus / denominator
  }

  val ranks = ranksfromscores(scores)

  SyaiResult(
    normalizedMatrix,
    weightedNormalizedMatrix,
    distanceToIdeal,
    distanceToAntiIdeal,
    scores,
    ranks
  )
