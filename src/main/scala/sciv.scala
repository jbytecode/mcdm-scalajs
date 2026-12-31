package org.expr.mcdm

case class ScivResult(
    weights: Vec
) extends MCDMResult

/*
SCIV-Weight (Spearman Correlation and Importance Vector-based Weighting). The score of a
criterion is the absolute rank correlation between its normalized values and the means
of the other criteria. At least three alternatives and three criteria are required.

Akogul, S. (2026), https://doi.org/10.3390/math14224281
 */
def sciv(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.MaxMinRangeNormalization
): ScivResult =

  val (n, m) = Matrix.size(decmat)

  require(n >= 3 && m >= 3, "SCIV-Weight requires at least three alternatives and three criteria")

  val normalizedMat =
    Matrix.zeroConstantColumns(normalization(decmat, Array.emptyDoubleArray, directions))

  // The values are rounded so that rounding errors do not break the ties
  def ranks(x: Vec): Vec = Statistics.averageRanks(x.map(v => math.rint(v * 1e12) / 1e12))

  val scores = Array.tabulate(m) { j =>
    val importance = normalizedMat.map(row =>
      row.indices.filter(_ != j).map(row(_)).sum / (m - 1)
    )
    math.abs(
      Statistics.correlationZeroIfConstant(
        ranks(Matrix.getcolat(normalizedMat, j)),
        ranks(importance)
      )
    )
  }

  ScivResult(Statistics.scoresToWeights(scores))
