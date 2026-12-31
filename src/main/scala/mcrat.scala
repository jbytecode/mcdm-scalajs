package org.expr.mcdm

case class McratResult(
    normalizedMatrix: Mat,
    weightedNormalizedMatrix: Mat,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
MCRAT (Multiple Criteria Ranking by Alternative Trace). It uses the components of RAPS.

Urosevic, K. et al. (2021), Mathematics 9.16, 1980.
 */
def mcrat(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnMaxMinNormalization
): McratResult =

  val r = raps(decmat, weights, directions, normalization)

  val scores = r.maxComponents
    .zip(r.minComponents)
    .map((a, b) => r.optimalMaxComponent * a + r.optimalMinComponent * b)

  McratResult(r.normalizedMatrix, r.weightedNormalizedMatrix, scores, ranksfromscores(scores))
