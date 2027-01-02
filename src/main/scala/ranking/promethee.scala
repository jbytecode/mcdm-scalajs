package org.expr.mcdm

type PrometheePreference = (Double, Double, Double) => Double

enum PrometheeRelation:
  case Preferred, NotPreferred, Indifferent, Incomparable

case class PrometheeResult(
    decisionMatrix: Mat,
    weights: Vec,
    scores: Vec,
    ranking: Array[Int],
    bestIndex: Int,
    positiveFlows: Vec,
    negativeFlows: Vec,
    relations: Array[Array[PrometheeRelation]]
) extends MCDMResult

def prometLinear(d: Double, q: Double, p: Double): Double =
  if d <= q then 0.0
  else if d <= p then (d - q) / (p - q)
  else 1.0

def prometVShape(d: Double, q: Double, p: Double): Double =
  if d <= 0.0 then 0.0
  else if d <= p then d / p
  else 1.0

def prometUShape(d: Double, q: Double, p: Double): Double =
  if d <= 0.0 then 0.0 else 1.0

def prometQuasi(d: Double, q: Double, p: Double): Double =
  if d <= q then 0.0 else 1.0

def prometLevel(d: Double, q: Double, p: Double): Double =
  if d <= q then 0.0
  else if d <= p then 0.5
  else 1.0

def preferenceDegrees(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    preferences: Array[PrometheePreference],
    qs: Vec,
    ps: Vec
): Mat =
  val (n, m) = Matrix.size(decmat)
  require(weights.length == m, "weights must match the number of criteria")
  require(directions.length == m, "directions must match the number of criteria")
  require(preferences.length == m, "preferences must match the number of criteria")
  require(qs.length == m, "q parameters must match the number of criteria")
  require(ps.length == m, "p parameters must match the number of criteria")

  val normalized = Statistics.scoresToWeights(weights)
  val degrees = Matrix.zeros(n, n)
  for c <- 0 until m do
    val direction = if directions(c) == Direction.Maximize then 1.0 else -1.0
    for i <- 0 until n do
      for j <- 0 until n do
        val difference = direction * (decmat(i)(c) - decmat(j)(c))
        degrees(i)(j) += normalized(c) *
          preferences(c)(difference, qs(c), ps(c))
  degrees

def prometheeFlows(degrees: Mat): (Vec, Vec) =
  val n = degrees.length
  require(n > 1, "PROMETHEE requires at least two alternatives")
  val positive = Array.tabulate(n)(i =>
    degrees(i).zipWithIndex
      .filter((_, j) => j != i)
      .map((value, _) => value)
      .sum / (n - 1.0)
  )
  val negative = Array.tabulate(n)(i =>
    degrees.indices
      .filter(j => j != i)
      .map(j => degrees(j)(i))
      .sum / (n - 1.0)
  )
  (positive, negative)

def partialRelations(
    positiveFlows: Vec,
    negativeFlows: Vec
): Array[Array[PrometheeRelation]] =
  require(positiveFlows.length == negativeFlows.length,
    "positive and negative flows must have the same length")

  def compare(x: Double, y: Double): Int =
    if math.abs(x - y) < 1e-10 then 0
    else if x > y then 1
    else -1

  Array.tabulate(positiveFlows.length, positiveFlows.length)((i, j) =>
    val positiveComparison = compare(positiveFlows(i), positiveFlows(j))
    val negativeComparison = compare(negativeFlows(j), negativeFlows(i))
    if positiveComparison == 0 && negativeComparison == 0 then
      PrometheeRelation.Indifferent
    else if positiveComparison >= 0 && negativeComparison >= 0 then
      PrometheeRelation.Preferred
    else if positiveComparison <= 0 && negativeComparison <= 0 then
      PrometheeRelation.NotPreferred
    else
      PrometheeRelation.Incomparable
  )

def promethee(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    preferences: Array[PrometheePreference],
    qs: Vec,
    ps: Vec
): PrometheeResult =
  require(decmat.nonEmpty && decmat.forall(_.nonEmpty),
    "the decision matrix must not be empty")
  val (n, _) = Matrix.size(decmat)
  require(n > 1, "PROMETHEE requires at least two alternatives")

  val normalized = Statistics.scoresToWeights(weights)
  val degrees = preferenceDegrees(
    decmat,
    normalized,
    directions,
    preferences,
    qs,
    ps
  )
  val (positiveFlows, negativeFlows) = prometheeFlows(degrees)
  val scores = positiveFlows.zip(negativeFlows).map((positive, negative) =>
    positive - negative
  )
  val ranking = scores.indices
    .sortBy(i => scores(i))
    .map(_ + 1)
    .toArray
  val relations = partialRelations(positiveFlows, negativeFlows)

  PrometheeResult(
    decmat,
    normalized,
    scores,
    ranking,
    ranking.last,
    positiveFlows,
    negativeFlows,
    relations
  )
