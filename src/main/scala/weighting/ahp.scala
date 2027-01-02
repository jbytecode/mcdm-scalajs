package org.expr.mcdm

case class AhpConsistencyResult(
    comparisonMatrix: Mat,
    normalizedComparisonMatrix: Mat,
    consistencyVector: Vec,
    priority: Vec,
    pc: Vec,
    lambdaMax: Double,
    ci: Double,
    ri: Double,
    cr: Double,
    isConsistent: Boolean
) extends MCDMResult

case class AhpResult(
    comparisonMatrixList: Array[Mat],
    criteriaComparisonMatrix: Mat,
    criteriaConsistency: AhpConsistencyResult,
    decisionMatrix: Mat,
    scores: Vec,
    weights: Vec,
    bestIndex: Int
) extends MCDMResult

def ahpRI(n: Int): Double =
  if n < 3 then 0.0
  else
    val ris = Array(0.58,0.90,1.12,1.24,1.32,1.41,1.45,1.49,1.51,1.53,1.56,1.57,1.59)
    if n <= 15 then ris(n - 3) else ris.last

def ahpConsistency(comparisonMatrix: Mat): AhpConsistencyResult =
  val (n, m) = Matrix.size(comparisonMatrix)
  require(n == m, "the comparison matrix must be square")
  require(n > 0, "the comparison matrix must not be empty")
  require(comparisonMatrix.flatten.forall(v => v.isFinite && v > 0.0),
    "comparison matrix values must be positive")

  val columnSums = Array.tabulate(m)(j =>
    (0 until n).map(i => comparisonMatrix(i)(j)).sum
  )
  val normalized = Array.tabulate(n, m)((i, j) =>
    comparisonMatrix(i)(j) / columnSums(j)
  )
  val priority = Array.tabulate(n)(i =>
    normalized(i).sum / n
  )
  val consistencyVector = Array.tabulate(n)(i =>
    (0 until n).map(j =>
      comparisonMatrix(i)(j) * priority(j)
    ).sum
  )
  val pc = consistencyVector.zip(priority).map((value, weight) =>
    value / weight
  )
  val lambdaMax = pc.sum / n
  val ci = (lambdaMax - n) / (n - 1)
  val ri = ahpRI(n)
  val cr = if ri == 0.0 then 0.0 else ci / ri

  AhpConsistencyResult(
    comparisonMatrix,
    normalized,
    consistencyVector,
    priority,
    pc,
    lambdaMax,
    ci,
    ri,
    cr,
    cr < 0.1
  )

def ahp(
    comparisonMatrixList: Array[Mat],
    criteriaComparisonMatrix: Mat
): AhpResult =
  require(comparisonMatrixList.nonEmpty,
    "the alternative comparison matrix list must not be empty")
  val candidateCount = comparisonMatrixList.head.length
  require(comparisonMatrixList.forall(matrix =>
    matrix.length == candidateCount &&
      matrix.forall(_.length == candidateCount
    )),
    "alternative comparison matrices must be square and have the same size"
  )
  val criteriaCount = criteriaComparisonMatrix.length
  require(
    criteriaCount == comparisonMatrixList.length &&
      criteriaCount == criteriaComparisonMatrix.head.length,
    "the criteria matrix must match the comparison matrix list"
  )

  val alternativeConsistency = comparisonMatrixList.map(ahpConsistency)
  val decisionMatrix = Array.tabulate(candidateCount, criteriaCount)((i, j) =>
    alternativeConsistency(j).priority(i)
  )
  val criteriaConsistency = ahpConsistency(criteriaComparisonMatrix)
  val scores = Array.tabulate(candidateCount)(i =>
    decisionMatrix(i).zip(criteriaConsistency.priority).map((a,b) =>
      a * b
    ).sum
  )
  val ranking = scores.indices.sortBy(i => -scores(i)).map(_ + 1).toArray

  AhpResult(
    comparisonMatrixList,
    criteriaComparisonMatrix,
    criteriaConsistency,
    decisionMatrix,
    scores,
    criteriaConsistency.priority,
    ranking.head
  )
