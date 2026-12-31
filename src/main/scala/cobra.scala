package org.expr.mcdm

case class CobraResult(
    normalizedMatrix: Mat,
    weightedNormalizedMatrix: Mat,
    positiveIdealDistances: Vec,
    negativeIdealDistances: Vec,
    positiveAverageDistances: Vec,
    negativeAverageDistances: Vec,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
COBRA (COmprehensive distance Based RAnking). Lower scores are better.

Krstic, M. et al. (2022), Sustainability 14.9, 5632.
 */
def cobra(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnMaxNormalization
): CobraResult =

  val w = weights.map(_ / weights.sum)

  val normalizedMatrix = normalization(decmat, w, directions)

  val weightedNormalizedMatrix = Matrix.weightizeColumns(normalizedMatrix, w)

  // Euclidean distances to a solution, corrected by the taxicab distances. Only the values
  // that satisfy the condition (value, value of the solution) are in the distances.
  def distancesTo(solution: Vec, condition: (Double, Double) => Boolean = (_, _) => true): Vec =
    val differences = weightedNormalizedMatrix.map(row =>
      row.zip(solution).map((x, s) => if condition(x, s) then s - x else 0.0)
    )
    val euclidean = differences.map(Matrix.norm)
    val taxicab = differences.map(_.map(math.abs).sum)
    val sigma = euclidean.max - euclidean.min
    euclidean.zip(taxicab).map((e, t) => e + sigma * e * t)

  val averageSolution = Matrix.applyFunctionToColumns(weightedNormalizedMatrix, Statistics.mean)

  val positiveIdeal = distancesTo(Matrix.colminmax(weightedNormalizedMatrix, directions))
  val negativeIdeal =
    distancesTo(Matrix.colminmax(weightedNormalizedMatrix, Matrix.inversedirections(directions)))
  val positiveAverage = distancesTo(averageSolution, _ > _)
  val negativeAverage = distancesTo(averageSolution, _ < _)

  val scores = Array.tabulate(decmat.length)(i =>
    (positiveIdeal(i) - negativeIdeal(i) - positiveAverage(i) + negativeAverage(i)) / 4.0
  )

  CobraResult(
    normalizedMatrix,
    weightedNormalizedMatrix,
    positiveIdeal,
    negativeIdeal,
    positiveAverage,
    negativeAverage,
    scores,
    ranksfromscores(scores, reverse = false)
  )
