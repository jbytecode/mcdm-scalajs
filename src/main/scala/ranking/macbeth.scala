package org.expr.mcdm

case class MacbethResult(
    decisionMatrix: Mat,
    weights: Vec,
    good: Vec,
    neutral: Vec,
    scaledDecisionMatrix: Mat,
    scores: Vec,
    ranking: Array[Int],
    bestIndex: Int
) extends MCDMResult

def macbeth(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    good: Option[Vec] = None,
    neutral: Option[Vec] = None
): MacbethResult =
  val (n, m) = Matrix.size(decmat)
  require(n > 0 && m > 0, "the decision matrix must not be empty")
  require(weights.length == m, "weights must match the number of criteria")
  require(directions.length == m,
    "directions must match the number of criteria")

  val normalizedWeights = Statistics.scoresToWeights(weights)
  val colMax = Array.tabulate(m)(j => Matrix.getcolat(decmat, j).max)
  val colMin = Array.tabulate(m)(j => Matrix.getcolat(decmat, j).min)

  val upper = good.getOrElse(Array.tabulate(m)(j =>
    if directions(j) == Direction.Maximize then colMax(j) else colMin(j)
  ))
  val lower = neutral.getOrElse(Array.tabulate(m)(j =>
    if directions(j) == Direction.Maximize then colMin(j) else colMax(j)
  ))

  require(upper.length == m && lower.length == m,
    "good and neutral must have an element for each criterion")
  if good.isDefined || neutral.isDefined then
    require(good.isDefined && neutral.isDefined,
      "good and neutral must be provided together")
    for j <- 0 until m do
      val valid = if directions(j) == Direction.Maximize
        then upper(j) > lower(j)
        else upper(j) < lower(j)
      require(valid,
        "The good levels must be better than the neutral levels")

  val scaled = Array.tabulate(n, m)((i, j) =>
    if upper(j) == lower(j) then 0.0
    else
      val value =
        if directions(j) == Direction.Maximize
          then decmat(i)(j)
          else decmat(i)(j)
      100.0 * (value - lower(j)) / (upper(j) - lower(j))
  )

  val scores = Array.tabulate(n)(i =>
    scaled(i).zip(normalizedWeights).map((value, weight) =>
      value * weight
    ).sum
  )
  val ranking = scores.indices
    .sortBy(i => -scores(i))
    .map(_ + 1)
    .toArray

  MacbethResult(
    decmat,
    normalizedWeights,
    upper,
    lower,
    scaled,
    scores,
    ranking,
    ranking.head
  )
