package org.expr.mcdm

case class RamsResult(
    normalizedMatrix: Mat,
    weightedNormalizedMatrix: Mat,
    optimalMedian: Double,
    medians: Vec,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
RAMS (Ranking the Alternatives based on Median Similarity). It uses the components of
RAPS.

Abdulaal, R. M. S. and Bafail, O. A. (2022), Journal of Mathematics 2022, 6725318.
 */
def rams(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnMaxMinNormalization
): RamsResult =

  val r = raps(decmat, weights, directions, normalization)

  def median(a: Double, b: Double): Double = math.sqrt(a * a + b * b) / 2.0

  val optimalMedian = median(r.optimalMaxComponent, r.optimalMinComponent)
  val medians = r.maxComponents.zip(r.minComponents).map(median(_, _))
  val scores = medians.map(_ / optimalMedian)

  RamsResult(
    r.normalizedMatrix,
    r.weightedNormalizedMatrix,
    optimalMedian,
    medians,
    scores,
    ranksfromscores(scores)
  )
