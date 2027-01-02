package org.expr.mcdm

case class ProbidResult(
    normalizedMatrix: Mat,
    weightedNormalizedMatrix: Mat,
    idealSolutions: Mat,
    averageSolution: Vec,
    idealDistances: Mat,
    averageDistances: Vec,
    positiveIdealDistances: Vec,
    negativeIdealDistances: Vec,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
PROBID (Preference Ranking On the Basis of Ideal-average Distance). The rows of
idealSolutions are the ideal solutions from the most positive to the most negative one.
idealDistances has the distances of the alternatives (rows) to them (columns).

Wang, Z. et al. (2021), Industrial & Engineering Chemistry Research 60.30, 11216-11230.
 */
def probid(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.VectorNormNormalization
): ProbidResult =

  val n = decmat.length
  val w = weights.map(_ / weights.sum)

  val normalizedMatrix = normalization(decmat, w, directions)

  val weightedNormalizedMatrix = Matrix.weightizeColumns(normalizedMatrix, w)

  val idealSolutions = weightedNormalizedMatrix.transpose
    .zip(directions)
    .map((col, direction) =>
      if direction == Direction.Maximize then col.sorted.reverse else col.sorted
    )
    .transpose

  val averageSolution = Matrix.applyFunctionToColumns(weightedNormalizedMatrix, Statistics.mean)

  val idealDistances = weightedNormalizedMatrix.map(row =>
    idealSolutions.map(Statistics.euclideanDistance(row, _))
  )

  val averageDistances =
    weightedNormalizedMatrix.map(Statistics.euclideanDistance(_, averageSolution))

  // The middle ideal solution is in both of the sums if the number of alternatives is odd
  val positiveIdealDistances =
    idealDistances.map(d => (1 to (n + 1) / 2).map(k => d(k - 1) / k).sum)
  val negativeIdealDistances =
    idealDistances.map(d => (n / 2 + 1 to n).map(k => d(k - 1) / (n - k + 1)).sum)

  val closeness = positiveIdealDistances.zip(negativeIdealDistances).map { (positive, negative) =>
    val denominator = positive * positive + negative * negative
    // Both distances are zero if all of the alternatives are identical
    if denominator == 0.0 then 0.5 else negative * negative / denominator
  }

  val scores = Matrix.elementwiseAdd(closeness, averageDistances)

  ProbidResult(
    normalizedMatrix,
    weightedNormalizedMatrix,
    idealSolutions,
    averageSolution,
    idealDistances,
    averageDistances,
    positiveIdealDistances,
    negativeIdealDistances,
    scores,
    ranksfromscores(scores)
  )
