package org.expr.mcdm

case class ItaraResult(
    weights: Vec
) extends MCDMResult

/*
ITARA (Indifference Threshold-based Attribute Ratio Analysis). The score of a criterion
is the p-norm of the parts of its consecutive sorted differences that exceed the
indifference threshold. The thresholds are in the units of the criteria and they are
zero by default. The weights do not depend on the directions.

Hatefi, M. A. (2019), https://doi.org/10.1016/j.asoc.2018.10.050
 */
def itara(
    decmat: Mat,
    directions: Array[Direction],
    thresholds: Option[Vec] = None,
    p: Double = 2.0
): ItaraResult =

  val (_, m) = Matrix.size(decmat)
  val limits = thresholds.getOrElse(Matrix.zeros(m))

  require(limits.length == m, "Length of thresholds must be equal to number of criteria")
  require(limits.forall(_ >= 0.0), "thresholds must not be negative")

  val scores = decmat.transpose.zip(limits).map { (col, limit) =>
    val sorted = col.sorted
    // The differences are compared with the threshold before they are scaled. Otherwise
    // a difference equal to the threshold could exceed it because of rounding.
    val exceeding = sorted.tail
      .zip(sorted)
      .map((next, current) => math.max(next - current - limit, 0.0) / math.abs(col.sum))
    math.pow(exceeding.map(math.pow(_, p)).sum, 1.0 / p)
  }

  ItaraResult(Statistics.scoresToWeights(scores))
