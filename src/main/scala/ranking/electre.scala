package org.expr.mcdm

case class ElectreResult(
    decisionMatrix: Mat,
    weights: Vec,
    weightedDecisionMatrix: Mat,
    fitnessTable: Array[(Int,Int,Array[Int])],
    nonfitnessTable: Array[(Int,Int,Array[Int])],
    fitnessMatrix: Mat,
    nonfitnessMatrix: Mat,
    c: Vec,
    d: Vec,
    bestIndex: Array[Int]
) extends MCDMResult

def electre(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.VectorNormNormalization
): ElectreResult =
  val (n, m) = Matrix.size(decmat)
  require(n > 0 && m > 0, "the decision matrix must not be empty")
  require(weights.length == m, "weights must match the number of criteria")
  require(directions.length == m,
    "directions must match the number of criteria")

  val normalizedWeights = Statistics.scoresToWeights(weights)
  val normalized = normalization(decmat, normalizedWeights, directions)
  val weighted = Array.tabulate(n,m)((i,j) =>
    normalized(i)(j) * normalizedWeights(j)
  )

  val fitnessTable = scala.collection.mutable.ArrayBuffer[(Int,Int,Array[Int])]()
  val nonfitnessTable = scala.collection.mutable.ArrayBuffer[(Int,Int,Array[Int])]()
  val fitnessMatrix = Array.tabulate(n,n)((_,_) => 0.0)
  val nonfitnessMatrix = Array.tabulate(n,n)((_,_) => 0.0)

  for i <- 0 until n do
    for j <- 0 until n if i != j do
      val better = scala.collection.mutable.ArrayBuffer[Int]()
      val worse = scala.collection.mutable.ArrayBuffer[Int]()
      for h <- 0 until m do
        val isBetter =
          if directions(h) == Direction.Maximize
            then weighted(i)(h) >= weighted(j)(h)
          else weighted(i)(h) <= weighted(j)(h)
        if isBetter then better += h else worse += h
      fitnessTable += ((i,j,better.toArray))
      nonfitnessTable += ((i,j,worse.toArray))
      fitnessMatrix(i)(j) =
        better.map(h => normalizedWeights(h)).sum

      if worse.nonEmpty then
        val differences = worse.map(h =>
          math.abs(weighted(i)(h) - weighted(j)(h))
        )
        val fullDifferences = Array.tabulate(m)(h =>
          math.abs(weighted(i)(h) - weighted(j)(h))
        )
        val denominator = fullDifferences.max
        if denominator != 0.0 then
          nonfitnessMatrix(i)(j) =
            differences.max / denominator
      else
        nonfitnessMatrix(i)(j) = 0.0

  val c = Array.tabulate(n)(i =>
    fitnessMatrix(i).sum - (0 until n).map(j => fitnessMatrix(j)(i)).sum
  )
  val d = Array.tabulate(n)(i =>
    nonfitnessMatrix(i).sum - (0 until n).map(j => nonfitnessMatrix(j)(i)).sum
  )
  val bestC = c.indices.maxBy(i => c(i))
  val bestD = d.indices.minBy(i => d(i))
  val bestIndex =
    if bestC == bestD then Array(bestC + 1)
    else Array(bestC + 1,bestD + 1)

  ElectreResult(
    decmat,
    normalizedWeights,
    weighted,
    fitnessTable.toArray,
    nonfitnessTable.toArray,
    fitnessMatrix,
    nonfitnessMatrix,
    c,
    d,
    bestIndex
  )
