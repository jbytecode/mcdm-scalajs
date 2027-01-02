package org.expr.mcdm

case class RatmiResult(
    mcratScores: Vec,
    ramsScores: Vec,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
RATMI (Ranking the Alternatives based on the Trace to Median Index). It combines the
scores of MCRAT and RAMS. v is the weight of MCRAT, between 0 and 1.

Abdulaal, R. M. S. and Bafail, O. A. (2022), Journal of Mathematics 2022, 6725318.
 */
def ratmi(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnMaxMinNormalization,
    v: Double = 0.5
): RatmiResult =

  require(v >= 0.0 && v <= 1.0, "v must be between 0 and 1")

  val mcratScores = mcrat(decmat, weights, directions, normalization).scores
  val ramsScores = rams(decmat, weights, directions, normalization).scores

  def rescale(x: Vec): Vec =
    val low = x.min
    val high = x.max
    if high == low then Matrix.zeros(x.length) else x.map(s => (s - low) / (high - low))

  val scores = rescale(mcratScores).zip(rescale(ramsScores)).map((a, b) => v * a + (1.0 - v) * b)

  RatmiResult(mcratScores, ramsScores, scores, ranksfromscores(scores))
