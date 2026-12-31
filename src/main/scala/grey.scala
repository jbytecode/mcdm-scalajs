package org.expr.mcdm

case class GreyResult(
    normalizedMatrix: Mat,
    distanceMatrix: Mat,
    greyMatrix: Mat,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
Grey relational analysis. zeta is the distinguishing coefficient. The normalized values
must have the best value 1, as in the max-min range normalization.
 */
def grey(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.MaxMinRangeNormalization,
    zeta: Double = 0.5
): GreyResult =

  val w = weights.map(_ / weights.sum)

  val normalizedMatrix = normalization(decmat, w, directions)

  // Distances to the normalized reference alternative, which is 1 for all of the criteria
  val distanceMatrix = normalizedMatrix.map(_.map(x => math.abs(1.0 - x)))

  val deltamin = distanceMatrix.map(_.min).min
  val deltamax = distanceMatrix.map(_.max).max

  val greyMatrix =
    distanceMatrix.map(_.map(d => (deltamin + zeta * deltamax) / (d + zeta * deltamax)))

  val scores = greyMatrix.map(Matrix.sumproduct(_, w))

  GreyResult(normalizedMatrix, distanceMatrix, greyMatrix, scores, ranksfromscores(scores))
