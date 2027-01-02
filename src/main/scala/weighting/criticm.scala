package org.expr.mcdm

case class CriticmResult(
    normalizedMatrix: Mat,
    scores: Vec,
    weights: Vec
) extends MCDMResult

/*
CRITIC-M (Modified CRITIC). The normalized values must be between 0 and 1. The conflicts
between the criteria are ignored if correlation is false.

Zizovic, M. et al. (2020), https://doi.org/10.31181/dmame2003149z
 */
def criticm(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.ReverseDivideByColumnMaxNormalization,
    correlation: Boolean = true
): CriticmResult =

  val normalizedMat =
    Matrix.zeroConstantColumns(normalization(decmat, Array.emptyDoubleArray, directions))

  require(
    normalizedMat.forall(_.forall(x => x >= 0.0 && x <= 1.0)),
    "the normalized values must be between 0 and 1"
  )

  val columns = normalizedMat.transpose
  val means = columns.map(Statistics.mean)
  val sds = columns.map(Statistics.std)

  val information = Array.tabulate(columns.length)(j =>
    if sds(j) == 0.0 || !correlation then sds(j)
    else
      val conflicts = columns.indices
        .filter(k => k != j && sds(k) != 0.0)
        .map(k => 1.0 - Statistics.correlation(columns(j), columns(k)))
      sds(j) * conflicts.sum
  )

  val scores = means.zip(information).map((mu, info) => mu / (1.0 - mu) * info)

  CriticmResult(normalizedMat, scores, Statistics.scoresToWeights(scores, sds))
