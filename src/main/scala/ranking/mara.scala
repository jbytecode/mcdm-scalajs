package org.expr.mcdm

case class MaraResult(
    decisionMatrix: Mat,
    normalizedDecisionMatrix: Mat,
    weightedNormalizedDecisionMatrix: Mat,
    weights: Vec,
    optimalAlternative: Vec,
    optimalArea: Double,
    areas: Vec,
    scores: Vec,
    ranking: Array[Int],
    bestIndex: Int
) extends MCDMResult

def mara(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnMaxMinNormalization
): MaraResult =
  val (n, m) = Matrix.size(decmat)
  require(n > 0 && m > 0, "the decision matrix must not be empty")
  require(weights.length == m, "weights must match the number of criteria")
  require(directions.length == m,
    "directions must match the number of criteria")

  val normalized = normalization(decmat, weights, directions)
  val normalizedWeights = Statistics.scoresToWeights(weights)
  val weighted = Array.tabulate(n, m)((i, j) =>
    normalized(i)(j) * normalizedWeights(j)
  )

  val optimal = Array.tabulate(m)(j =>
    (0 until n).map(i => weighted(i)(j)).max
  )
  val maximized = directions.indices.filter(j =>
    directions(j) == Direction.Maximize
  ).toArray
  val others = directions.indices.filter(j =>
    directions(j) == Direction.Minimize
  ).toArray

  def area(values: Vec): Double =
    val maximizedTotal = maximized.map(j => values(j)).sum
    val otherTotal = others.map(j => values(j)).sum
    (otherTotal - maximizedTotal) / 2.0 + maximizedTotal

  val optimalArea = area(optimal)
  val areas = weighted.map(area)
  val scores = areas.map(optimalArea - _)
  val ranking = scores.indices
    .sortBy(i => scores(i))
    .map(_ + 1)
    .toArray

  MaraResult(
    decmat,
    normalized,
    weighted,
    normalizedWeights,
    optimal,
    optimalArea,
    areas,
    scores,
    ranking,
    ranking.head
  )
