package org.expr.mcdm

case class RafsiResult(
    decisionMatrix: Mat,
    weights: Vec,
    ideal: Vec,
    antiIdeal: Vec,
    standardizedDecisionMatrix: Mat,
    normalizedDecisionMatrix: Mat,
    scores: Vec,
    ranking: Array[Int],
    bestIndex: Int
) extends MCDMResult

def rafsi(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    ideal: Option[Vec] = None,
    antiIdeal: Option[Vec] = None,
    n1: Double = 1.0,
    nk: Double = 6.0
): RafsiResult =
  val (n, m) = Matrix.size(decmat)
  require(n > 0 && m > 0, "the decision matrix must not be empty")
  require(directions.length == m, "directions must match the number of criteria")
  require(weights.length == m, "weights must match the number of criteria")
  require(n1 > 0.0 && n1 < nk,
    "n1 must be positive and smaller than nk")
  require(
    decmat.forall(row => row.forall(value =>
      value.isFinite && !value.isNaN)),
    "decision matrix values must be finite"
  )

  val normalizedWeights = Statistics.scoresToWeights(weights)
  val colMax = Matrix.colmaxs(decmat)
  val colMin = Matrix.colmins(decmat)

  val defaultIdeal = Array.tabulate(m)(j =>
    if directions(j) == Direction.Maximize then 2.0 * colMax(j)
    else colMin(j) / 2.0
  )
  val defaultAntiIdeal = Array.tabulate(m)(j =>
    if directions(j) == Direction.Maximize then colMin(j) / 2.0
    else 2.0 * colMax(j)
  )
  val idealValues = ideal.getOrElse(defaultIdeal)
  val antiIdealValues = antiIdeal.getOrElse(defaultAntiIdeal)

  require(
    ideal.isDefined == antiIdeal.isDefined,
    "ideal and antiIdeal must be provided together"
  )
  require(idealValues.length == m && antiIdealValues.length == m,
    "ideal and antiIdeal must have an element for each criterion")
  require(
    ideal.isDefined || decmat.flatten.forall(_ > 0.0),
    "ideal and antiIdeal are required if the decision matrix has nonpositive values"
  )

  for j <- 0 until m do
    val valid = if directions(j) == Direction.Maximize
      then idealValues(j) > antiIdealValues(j)
      else idealValues(j) < antiIdealValues(j)
    require(valid,
      "the ideal values must be better than the anti-ideal values")

  val arithmeticMean = (n1 + nk) / 2.0
  val harmonicMean = 2.0 / (1.0 / n1 + 1.0 / nk)

  val standardized = Array.tabulate(n, m)((i, j) =>
    val lower = math.min(idealValues(j), antiIdealValues(j))
    val upper = math.max(idealValues(j), antiIdealValues(j))
    require(upper > lower,
      "ideal and anti-ideal values must define a nonzero range")
    val clipped = if directions(j) == Direction.Maximize
      then math.min(decmat(i)(j), idealValues(j))
      else math.max(decmat(i)(j), idealValues(j))
    n1 + (nk - n1) * (clipped - lower) / (upper - lower)
  )

  val normalized = Array.tabulate(n, m)((i, j) =>
    val standardizedValue = standardized(i)(j)
    if directions(j) == Direction.Maximize
      then standardizedValue / (2.0 * arithmeticMean)
      else harmonicMean / (2.0 * standardizedValue)
  )

  val scores = Array.tabulate(n)(i =>
    normalized(i).zip(normalizedWeights).map((value, weight) =>
      value * weight
    ).sum
  )
  val ranking = scores.indices
    .sortBy(i => -scores(i))
    .map(_ + 1)
    .toArray

  RafsiResult(
    decmat,
    normalizedWeights,
    idealValues,
    antiIdealValues,
    standardized,
    normalized,
    scores,
    ranking,
    ranking.head
  )
