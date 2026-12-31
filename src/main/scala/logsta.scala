package org.expr.mcdm

case class LogstaResult(
    weights: Vec
) extends MCDMResult

/*
LOGSTA (LOGarithmic normalization and STAndard deviation). The score of a criterion is
the standard deviation of its normalized values over the absolute sum of their
logarithms. The decision matrix and the normalized values must be positive.

Stevic, Z. et al. (2025), https://doi.org/10.2507/IJSIMM24-4-738
 */
def logsta(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.LogarithmicNormalization
): LogstaResult =

  val normalizedMat = normalization(decmat, Array.emptyDoubleArray, directions)

  require(
    normalizedMat.forall(_.forall(_ > 0.0)),
    "the normalized values of the criteria must be positive"
  )

  val stds =
    Matrix.applyFunctionToColumns(Matrix.zeroConstantColumns(normalizedMat), Statistics.std)

  val logsums =
    Matrix.applyFunctionToColumns(normalizedMat, col => math.abs(col.map(math.log).sum))

  val scores = Matrix.elementwiseDivide(stds, logsums)

  LogstaResult(Statistics.scoresToWeights(scores))
