package org.expr.mcdm

type MarginalUtility = Double => Double

case class MautResult(
    decisionMatrix: Mat,
    weights: Vec,
    normalizedDecisionMatrix: Mat,
    utilityMatrix: Mat,
    scores: Vec,
    ranking: Array[Int],
    bestIndex: Int
) extends MCDMResult

def mautLinear(x: Double): Double = x

def mautExp(x: Double): Double =
  (math.exp(x * x) - 1.0) / (math.E - 1.0)

def mautLog(x: Double): Double =
  math.log10(9.0 * x + 1.0)

def mautLn(x: Double): Double =
  math.log((math.E - 1.0) * x + 1.0)

def mautQuadratic(x: Double): Double =
  (2.0 * x - 1.0) * (2.0 * x - 1.0)

def mautStep(n: Int): MarginalUtility =
  require(n > 0, "The number of steps must be positive")
  x => math.max(math.ceil(n * x - 1e-10), 0.0) / n

def maut(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    utilities: Option[Array[MarginalUtility]] = None
): MautResult =
  val (n, m) = Matrix.size(decmat)
  require(n > 0 && m > 0, "the decision matrix must not be empty")
  require(weights.length == m, "weights must match the number of criteria")
  require(directions.length == m,
    "directions must match the number of criteria")
  require(
    utilities.isEmpty || utilities.get.length == m,
    "utilities must have an element for each criterion"
  )

  val normalized = Array.tabulate(n, m)((i, j) =>
    val column = Matrix.getcolat(decmat, j)
    val lower = column.min
    val upper = column.max
    if lower == upper then 0.0
    else
      val worst =
        if directions(j) == Direction.Maximize then lower else upper
      val best =
        if directions(j) == Direction.Maximize then upper else lower
      (decmat(i)(j) - worst) / (best - worst)
  )

  val utilityMatrix = Array.tabulate(n, m)((i, j) =>
    utilities match
      case None => normalized(i)(j)
      case Some(functions) => functions(j)(normalized(i)(j))
  )

  val normalizedWeights = Statistics.scoresToWeights(weights)
  val scores = Array.tabulate(n)(i =>
    utilityMatrix(i).zip(normalizedWeights)
      .map((utility, weight) => utility * weight)
      .sum
  )
  val ranking = scores.indices
    .sortBy(i => -scores(i))
    .map(_ + 1)
    .toArray

  MautResult(
    decmat,
    normalizedWeights,
    normalized,
    utilityMatrix,
    scores,
    ranking,
    ranking.head
  )
