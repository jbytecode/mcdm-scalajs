package org.expr.mcdm

case class SmartResult(
    decisionMatrix: Mat,
    weights: Vec,
    grades: Mat,
    scores: Vec,
    ranking: Array[Int],
    bestIndex: Int
) extends MCDMResult

def smart(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    lowerBounds: Vec,
    upperBounds: Vec
): SmartResult =
  val (n, m) = Matrix.size(decmat)
  require(n > 0 && m > 0, "the decision matrix must not be empty")
  require(weights.length == m, "weights must match the number of criteria")
  require(directions.length == m,
    "directions must match the number of criteria")
  require(lowerBounds.length == m && upperBounds.length == m,
    "The bounds must have an element for each criterion")
  require(lowerBounds.zip(upperBounds).forall((lower,upper) =>
    lower < upper),
    "The lower bounds must be smaller than the upper bounds")

  val normalizedWeights = Statistics.scoresToWeights(weights)
  val grades = Array.tabulate(n,m)((i,j) =>
    val distance =
      if directions(j) == Direction.Maximize
        then upperBounds(j) - decmat(i)(j)
      else decmat(i)(j) - lowerBounds(j)
    val relative = distance / (upperBounds(j) - lowerBounds(j))
    10.0 - (math.log10(math.max(64.0 * relative,1.0)) / math.log10(2.0))
  )
  val scores = Array.tabulate(n)(i =>
    grades(i).zip(normalizedWeights).map((grade,weight) =>
      grade * weight
    ).sum
  )
  val ranking = scores.indices
    .sortBy(i => -scores(i))
    .map(_ + 1)
    .toArray

  SmartResult(
    decmat,
    normalizedWeights,
    grades,
    scores,
    ranking,
    ranking.head
  )
