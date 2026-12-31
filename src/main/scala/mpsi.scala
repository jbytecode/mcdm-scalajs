package org.expr.mcdm

case class MpsiResult(
    weights: Vec
) extends MCDMResult

/*
MPSI (Modified Preference Selection Index). The score of a criterion is the sum of
the squared deviations of its normalized values from their mean.

Gligoric, M. et al. (2022), https://doi.org/10.3390/systems10060248
 */
def mpsi(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnMaxMinNormalization
): MpsiResult =

  val normalizedMat = normalization(decmat, Array.emptyDoubleArray, directions)

  val scores = Matrix.applyFunctionToColumns(
    Matrix.zeroConstantColumns(normalizedMat),
    col =>
      val mu = Statistics.mean(col)
      col.map(x => (x - mu) * (x - mu)).sum
  )

  MpsiResult(Statistics.scoresToWeights(scores))
