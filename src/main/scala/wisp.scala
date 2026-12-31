package org.expr.mcdm

case class WispResult(
    normalizedMatrix: Mat,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
WISP (Integrated Simple Weighted Sum Product). The score is the mean of four utilities:
the differences and the ratios of the weighted sums and the weighted products of the
maximized and the minimized criteria.

Stanujkic, D. et al. (2023), IEEE Transactions on Engineering Management 70.5, 1933-1944.
 */
def wisp(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnMaxNormalization
): WispResult =

  val w = weights.map(_ / weights.sum)

  val normalizedMatrix = normalization(decmat, w, directions)

  val weighted = Matrix.weightizeColumns(normalizedMatrix, w)

  def select(row: Vec, direction: Direction): Vec =
    row.zip(directions).filter(_._2 == direction).map(_._1)

  val sumMax = weighted.map(select(_, Direction.Maximize).sum)
  val sumMin = weighted.map(select(_, Direction.Minimize).sum)
  val productMax = weighted.map(select(_, Direction.Maximize).product)
  val productMin = weighted.map(select(_, Direction.Minimize).product)

  def ratio(a: Vec, b: Vec): Vec =
    if !directions.contains(Direction.Minimize) then a
    else if !directions.contains(Direction.Maximize) then b.map(1.0 / _)
    else Matrix.elementwiseDivide(a, b)

  def rescale(u: Vec): Vec =
    val largest = u.max
    u.map(x => (1.0 + x) / (1.0 + largest))

  val utilities = Array(
    Matrix.subtract(sumMax, sumMin),
    Matrix.subtract(productMax, productMin),
    ratio(sumMax, sumMin),
    ratio(productMax, productMin)
  ).map(rescale)

  val scores = utilities.transpose.map(Statistics.mean)

  WispResult(normalizedMatrix, scores, ranksfromscores(scores))
