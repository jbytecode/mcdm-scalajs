package org.expr.mcdm

case class MaxcResult(
    weights: Vec
) extends MCDMResult

/*
MAXC (MAXimum of Criterion). The score of a criterion is the mean distance of its
normalized values to their maximum. MAXC2 is the same method with
Normalization.VectorNormNormalization.

Gligoric, Z. et al. (2024), https://doi.org/10.1016/j.jksuci.2024.102079
 */
def maxc(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnsSumNormalization
): MaxcResult =

  val normalizedMat = normalization(decmat, Array.emptyDoubleArray, directions)

  val scores = Matrix.applyFunctionToColumns(
    normalizedMat,
    col => Statistics.mean(col.map(col.max - _))
  )

  MaxcResult(Statistics.scoresToWeights(scores))
