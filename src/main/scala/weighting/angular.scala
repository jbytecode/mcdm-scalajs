package org.expr.mcdm

case class AngularResult(
    weights: Vec
) extends MCDMResult

/*
Angular (Angle) method. The score of a criterion is the angle between its normalized
values and a constant vector.

Shuai, D. et al. (2012), https://doi.org/10.1109/CCDC.2012.6244621
 */
def angular(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnsSumNormalization
): AngularResult =

  val normalizedMat = normalization(decmat, Array.emptyDoubleArray, directions)

  // The tangent of the angle is the population standard deviation over the mean
  val scores = Matrix.applyFunctionToColumns(
    Matrix.zeroConstantColumns(normalizedMat),
    col =>
      val mu = Statistics.mean(col)
      math.atan2(math.sqrt(Statistics.mean(col.map(x => (x - mu) * (x - mu)))), mu)
  )

  AngularResult(Statistics.scoresToWeights(scores))
