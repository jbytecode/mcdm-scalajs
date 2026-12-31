package org.expr.mcdm

case class WedbaResult(
    normalizedMatrix: Mat,
    standardizedMatrix: Mat,
    distanceToIdeal: Vec,
    distanceToAntiIdeal: Vec,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
WEDBA (Weighted Euclidean Distance Based Approach).

Rao, R. V. and Singh, D. (2012), International Journal of Industrial Engineering
Computations 3.3, 365-382.
 */
def wedba(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnMaxMinNormalization
): WedbaResult =

  val w = weights.map(_ / weights.sum)

  val normalizedMatrix = normalization(decmat, w, directions)

  val standardizedMatrix =
    Normalization.StandardizationNormalization(normalizedMatrix, w, directions)

  def distancesTo(point: Vec): Vec =
    standardizedMatrix.map(row =>
      Matrix.norm(Matrix.elementwiseMultiply(w, Matrix.subtract(row, point)))
    )

  val distanceToIdeal = distancesTo(Matrix.colmaxs(standardizedMatrix))
  val distanceToAntiIdeal = distancesTo(Matrix.colmins(standardizedMatrix))

  val scores = distanceToIdeal.zip(distanceToAntiIdeal).map((ideal, anti) =>
    // Both distances are zero if all of the alternatives are identical
    if ideal + anti == 0.0 then 0.5 else anti / (ideal + anti)
  )

  WedbaResult(
    normalizedMatrix,
    standardizedMatrix,
    distanceToIdeal,
    distanceToAntiIdeal,
    scores,
    ranksfromscores(scores)
  )
