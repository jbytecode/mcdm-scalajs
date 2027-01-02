package org.expr.mcdm

case class CrisusResult(
    weights: Vec
) extends MCDMResult

/*
CRISUS (CRiterion Importance based on SUm of Squares). The score of a criterion is the
standard deviation of its normalized values times the sum of their squared shares.

Adalar, I. and Isik, O. (2025), https://doi.org/10.24818/18423264/59.2.25.13
 */
def crisus(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.ComplementVectorNormNormalization
): CrisusResult =

  val normalizedMat = normalization(decmat, Array.emptyDoubleArray, directions)

  val shares =
    Normalization.DivideByColumnsSumNormalization(normalizedMat, Array.emptyDoubleArray, directions)

  val stds =
    Matrix.applyFunctionToColumns(Matrix.zeroConstantColumns(normalizedMat), Statistics.std)

  val sumsOfSquares = Matrix.applyFunctionToColumns(shares, col => col.map(x => x * x).sum)

  val scores = Matrix.elementwiseMultiply(stds, sumsOfSquares)

  CrisusResult(Statistics.scoresToWeights(scores))
