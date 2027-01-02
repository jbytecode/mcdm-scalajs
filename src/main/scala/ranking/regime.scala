package org.expr.mcdm

case class RegimeResult(
    decisionMatrix: Mat,
    weights: Vec,
    regimes: Array[Array[Array[Int]]],
    guideIndices: Mat,
    dominanceMatrix: Mat,
    scores: Vec,
    ranking: Array[Int],
    bestIndex: Int
) extends MCDMResult

def regime(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction]
): RegimeResult =
  val (n, m) = Matrix.size(decmat)
  require(n > 1, "REGIME requires at least two alternatives")
  require(weights.length == m, "weights must match the number of criteria")
  require(directions.length == m,
    "directions must match the number of criteria")

  val normalized = Statistics.scoresToWeights(weights)
  val regimes = Array.tabulate(n, n, m)((i, k, j) =>
    val direction = if directions(j) == Direction.Maximize then 1 else -1
    val comparison =
      if decmat(i)(j) > decmat(k)(j) then 1
      else if decmat(i)(j) < decmat(k)(j) then -1
      else 0
    direction * comparison
  )

  val guideIndices = Array.tabulate(n, n)((i, k) =>
    (0 until m).map(j =>
      regimes(i)(k)(j).toDouble * normalized(j)
    ).sum
  )

  val dominance = Array.tabulate(n, n)((i, k) =>
    if i == k then 0.0
    else
      val guide = guideIndices(i)(k)
      if math.abs(guide) < 1e-10 then 0.5
      else if guide > 0.0 then 1.0
      else 0.0
  )

  val scores = Array.tabulate(n)(i =>
    dominance(i).sum / (n - 1.0)
  )
  val ranking = scores.indices
    .sortBy(i => -scores(i))
    .map(_ + 1)
    .toArray

  RegimeResult(
    decmat,
    normalized,
    regimes,
    guideIndices,
    dominance,
    scores,
    ranking,
    ranking.head
  )
