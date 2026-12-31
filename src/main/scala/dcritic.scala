package org.expr.mcdm

case class DcriticResult(
    weights: Vec
) extends MCDMResult

private def centeredDistances(x: Vec): Mat =
  val distances = x.map(a => x.map(b => math.abs(a - b)))
  val means = distances.map(Statistics.mean)
  val grandMean = Statistics.mean(means)
  Array.tabulate(x.length, x.length)((i, j) => distances(i)(j) - means(i) - means(j) + grandMean)

private def distanceCorrelation(a: Mat, b: Mat): Double =
  val variances =
    Matrix.globalSum(Matrix.elementwiseMultiply(a, a)) *
      Matrix.globalSum(Matrix.elementwiseMultiply(b, b))
  if variances == 0.0 then 0.0
  else
    val covariance = Matrix.globalSum(Matrix.elementwiseMultiply(a, b))
    math.sqrt(math.max(covariance, 0.0) / math.sqrt(variances))

/*
D-CRITIC (Distance Correlation-based CRITIC). CRITIC with the distance correlation in
place of the Pearson correlation.

Krishnan, A. R. et al. (2021), https://doi.org/10.3390/sym13060973
 */
def dcritic(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.MaxMinRangeNormalization
): DcriticResult =

  val columns = Matrix
    .zeroConstantColumns(normalization(decmat, Array.emptyDoubleArray, directions))
    .transpose

  val centered = columns.map(centeredDistances)
  val sds = columns.map(Statistics.std)

  val scores = Array.tabulate(columns.length) { j =>
    val conflict = columns.indices
      .filter(k => sds(k) != 0.0)
      .map { k =>
        val distance = 1.0 - distanceCorrelation(centered(j), centered(k))
        // Perfectly correlated criteria have no conflict
        if distance < 1e-12 then 0.0 else distance
      }
      .sum
    sds(j) * conflict
  }

  DcriticResult(Statistics.scoresToWeights(scores, sds))
