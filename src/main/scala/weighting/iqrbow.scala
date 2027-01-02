package org.expr.mcdm

case class IqrbowResult(
    normalizedMatrix: Mat,
    iqr: Vec,
    weights: Vec
) extends MCDMResult

/*
IQRBOW (InterQuartile Range-Based Objective Weighting). The weight of a criterion is
proportional to the interquartile range of its normalized values.

Fidan, U. (2025), https://doi.org/10.1142/S0219622024500093
 */
def iqrbow(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.ReverseDivideByColumnMaxNormalization
): IqrbowResult =

  val normalizedMat =
    Matrix.zeroConstantColumns(normalization(decmat, Array.emptyDoubleArray, directions))

  require(
    normalizedMat.forall(_.forall(x => !x.isNaN && !x.isInfinite)),
    "the normalized values must be finite"
  )

  val iqr = Matrix.applyFunctionToColumns(
    normalizedMat,
    col => Statistics.quantile(col, 0.75) - Statistics.quantile(col, 0.25)
  )

  IqrbowResult(normalizedMat, iqr, Statistics.scoresToWeights(iqr))
