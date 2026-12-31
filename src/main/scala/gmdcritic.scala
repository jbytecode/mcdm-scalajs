package org.expr.mcdm

case class GmdcriticResult(
    normalizedMatrix: Mat,
    gmd: Vec,
    conflicts: Vec,
    scores: Vec,
    weights: Vec
) extends MCDMResult

/*
GMD-CRITIC. CRITIC with Gini's mean difference in place of the standard deviation.

Krishnan, A. R. et al. (2026), https://doi.org/10.17576/jqma.2204.2026.02
 */
def gmdcritic(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.MaxMinRangeNormalization
): GmdcriticResult =

  val normalizedMat =
    Matrix.zeroConstantColumns(normalization(decmat, Array.emptyDoubleArray, directions))

  val columns = normalizedMat.transpose
  val n = decmat.length

  val gmd = columns.map(col =>
    col.map(x => col.map(y => math.abs(x - y)).sum).sum / math.max(n * (n - 1), 1)
  )

  val varying = columns.indices.filter(j => columns(j).exists(_ != 0.0))

  val conflicts = Array.tabulate(columns.length)(j =>
    if !varying.contains(j) then 0.0
    else
      varying
        .filter(_ != j)
        .map(k => 1.0 - Statistics.correlation(columns(j), columns(k)))
        .sum
  )

  val scores = Matrix.elementwiseMultiply(gmd, conflicts)

  GmdcriticResult(
    normalizedMat,
    gmd,
    conflicts,
    scores,
    Statistics.scoresToWeights(scores, gmd)
  )
