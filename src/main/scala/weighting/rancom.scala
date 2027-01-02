package org.expr.mcdm

case class RancomResult(comparisonMatrix: Mat, w: Vec) extends MCDMResult

def rancom(ranks: Array[Double]): RancomResult =
  require(ranks.nonEmpty, "the ranks must not be empty")
  val matrix = Array.tabulate(ranks.length, ranks.length)((a, b) =>
    if ranks(a) < ranks(b) then 1.0
    else if ranks(a) == ranks(b) then 0.5
    else 0.0
  )
  rancom(matrix)

def rancom(comparisonMatrix: Mat): RancomResult =
  require(comparisonMatrix.nonEmpty &&
    comparisonMatrix.forall(_.length == comparisonMatrix.length),
    "the comparison matrix must be square")
  require(comparisonMatrix.flatten.forall(v => v == 0.0 || v == 0.5 || v == 1.0),
    "the comparisons must be 0, 0.5, or 1")
  require(comparisonMatrix.indices.forall(i =>
    comparisonMatrix.indices.forall(j =>
      comparisonMatrix(i)(j) + comparisonMatrix(j)(i) == 1.0)),
    "the sum of the two comparisons of the same criteria must be 1")
  val scores = comparisonMatrix.map(_.sum)
  RancomResult(comparisonMatrix, Statistics.scoresToWeights(scores))
