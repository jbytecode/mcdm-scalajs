package org.expr.mcdm

case class SpcResult(
    weights: Vec
) extends MCDMResult

/*
SPC (Symmetry Point of Criterion). The score of a criterion is the mean of the ratios
of the mean absolute distance from the middle of its range to its values. All values
must be positive.

Gligoric, Z. et al. (2023), https://doi.org/10.32604/cmes.2023.025021
 */
def spc(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.NullNormalization
): SpcResult =

  val normalizedMat = normalization(decmat, Array.emptyDoubleArray, directions)

  require(normalizedMat.forall(_.forall(_ > 0.0)), "the values of the criteria must be positive")

  val scores = Matrix.applyFunctionToColumns(
    normalizedMat,
    col =>
      val lower = col.min
      val upper = col.max
      val distances = col.map(x => math.abs((x - lower) - (upper - x)) / 2.0)
      Statistics.mean(distances) * Statistics.mean(col.map(1.0 / _))
  )

  SpcResult(Statistics.scoresToWeights(scores))
