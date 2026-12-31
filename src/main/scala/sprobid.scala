package org.expr.mcdm

case class SprobidResult(
    positiveIdealDistances: Vec,
    negativeIdealDistances: Vec,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
sPROBID (Simplified PROBID). It uses only the first and the last quarters of the ideal
solutions. The score of an alternative that coincides with the ideal solutions of the
first quarter is infinite.

Wang, Z. et al. (2021), Industrial & Engineering Chemistry Research 60.30, 11216-11230.
 */
def sprobid(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.VectorNormNormalization
): SprobidResult =

  val distances = probid(decmat, weights, directions, normalization).idealDistances
  val n = decmat.length
  val q = math.max(1, n / 4)

  val positive = distances.map(d => (1 to q).map(k => d(k - 1) / k).sum)
  val negative = distances.map(d => (n - q + 1 to n).map(k => d(k - 1) / (n - k + 1)).sum)

  val scores = positive.zip(negative).map((p, ng) =>
    // Both distances are zero if all of the alternatives are identical
    if p == 0.0 && ng == 0.0 then 1.0 else ng / p
  )

  SprobidResult(positive, negative, scores, ranksfromscores(scores))
