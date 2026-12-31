package org.expr.mcdm

case class WensloResult(
    weights: Vec
) extends MCDMResult

/*
WENSLO (Weights by ENvelope and SLOpe). The score of a criterion is the ratio of its
envelope, the length of the line through its normalized values, to its slope. The
weights depend on the order of the alternatives.

Pamucar, D. et al. (2024), https://doi.org/10.1109/TEM.2023.3321697
 */
def wenslo(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnsSumNormalization
): WensloResult =

  val normalizedMat = normalization(decmat, Array.emptyDoubleArray, directions)

  val n = normalizedMat.length

  val scores = Matrix.applyFunctionToColumns(
    normalizedMat,
    col =>
      // Sturges' rule
      val interval = (col.max - col.min) / (1.0 + 3.322 * math.log10(n))
      val differences = col.tail.zip(col).map((next, current) => next - current)
      val envelope = differences.map(d => math.sqrt(d * d + interval * interval)).sum
      envelope * (n - 1.0) * interval / col.sum
  )

  WensloResult(Statistics.scoresToWeights(scores))
