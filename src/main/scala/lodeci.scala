package org.expr.mcdm

case class LodeciResult(
    weights: Vec
) extends MCDMResult

/*
LODECI (LOgarithmic DEcomposition of Criteria Importance). The score of a criterion
is log(1 + d), where d is the mean of the largest distances of its normalized values
to the ends of their range.

Pala, O. (2024), https://doi.org/10.1016/j.eswa.2023.121846
 */
def lodeci(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnMaxMinNormalization
): LodeciResult =

  val normalizedMat = normalization(decmat, Array.emptyDoubleArray, directions)

  val scores = Matrix.applyFunctionToColumns(
    normalizedMat,
    col =>
      val lower = col.min
      val upper = col.max
      math.log(1.0 + Statistics.mean(col.map(x => math.max(x - lower, upper - x))))
  )

  LodeciResult(Statistics.scoresToWeights(scores))
