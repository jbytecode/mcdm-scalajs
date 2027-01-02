package org.expr.mcdm

case class RawecResult(
    normalizedMatrix: Mat,
    inverseNormalizedMatrix: Mat,
    deviations: Vec,
    inverseDeviations: Vec,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
RAWEC (Ranking of Alternatives with Weights of Criterion). The scores are between -1
and 1, higher is better.

Puska, A. et al. (2024), MethodsX 12, 102628.
 */
def rawec(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnMaxMinNormalization,
    inverseNormalization: NormalizationFunction = (mat, w, dirs) =>
      Normalization.InverseDivideByColumnMaxMinNormalization(mat, w, dirs)
): RawecResult =

  val w = weights.map(_ / weights.sum)

  def weightedDeviations(mat: Mat): Vec =
    mat.map(row => Matrix.sumproduct(row.map(1.0 - _), w))

  val normalizedMatrix = normalization(decmat, w, directions)
  val inverseNormalizedMatrix = inverseNormalization(decmat, w, directions)

  val deviations = weightedDeviations(normalizedMatrix)
  val inverseDeviations = weightedDeviations(inverseNormalizedMatrix)

  val scores = deviations.zip(inverseDeviations).map((d, inv) =>
    // Both deviations are zero if all of the alternatives are identical
    if d + inv == 0.0 then 0.0 else (inv - d) / (inv + d)
  )

  val ranks = ranksfromscores(scores)

  RawecResult(
    normalizedMatrix,
    inverseNormalizedMatrix,
    deviations,
    inverseDeviations,
    scores,
    ranks
  )
