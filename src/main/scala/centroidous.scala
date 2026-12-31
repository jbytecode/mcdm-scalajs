package org.expr.mcdm

case class CentroidousResult(
    weights: Vec
) extends MCDMResult

/*
Centroidous method. The criteria closer to the center of the criteria have greater
weights. The criteria that coincide with the center share the whole weight.

Vinogradova-Zinkevic, I. (2024), https://doi.org/10.3390/math12142269
 */
def centroidous(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnsSumNormalization
): CentroidousResult =

  val normalizedMat = normalization(decmat, Array.emptyDoubleArray, directions)

  val center = normalizedMat.map(Statistics.mean)

  val distances =
    Matrix.applyFunctionToColumns(normalizedMat, Statistics.euclideanDistance(_, center))

  val atCenter = distances.map(_ < 1e-12)

  val scores =
    if atCenter.contains(true) then atCenter.map(if _ then 1.0 else 0.0)
    else distances.map(distances.min / _)

  CentroidousResult(Statistics.scoresToWeights(scores))
