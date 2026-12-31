package org.expr.mcdm

case class RapsResult(
    normalizedMatrix: Mat,
    weightedNormalizedMatrix: Mat,
    optimalMaxComponent: Double,
    optimalMinComponent: Double,
    maxComponents: Vec,
    minComponents: Vec,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
RAPS (Ranking Alternatives by Perimeter Similarity). The components are the norms of the
weighted normalized values of the maximized and the minimized criteria.

Urosevic, K. et al. (2021), Mathematics 9.16, 1980.
 */
def raps(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.DivideByColumnMaxMinNormalization
): RapsResult =

  val w = weights.map(_ / weights.sum)

  val normalizedMatrix = normalization(decmat, w, directions)

  val weightedNormalizedMatrix = Matrix.weightizeColumns(normalizedMatrix, w)

  def component(row: Vec, direction: Direction): Double =
    Matrix.norm(row.zip(directions).filter(_._2 == direction).map(_._1))

  def perimeter(a: Double, b: Double): Double = a + b + math.sqrt(a * a + b * b)

  val optimal = Matrix.colmaxs(weightedNormalizedMatrix)
  val optimalMax = component(optimal, Direction.Maximize)
  val optimalMin = component(optimal, Direction.Minimize)

  val maxComponents = weightedNormalizedMatrix.map(component(_, Direction.Maximize))
  val minComponents = weightedNormalizedMatrix.map(component(_, Direction.Minimize))

  val scores =
    maxComponents.zip(minComponents).map(perimeter(_, _) / perimeter(optimalMax, optimalMin))

  RapsResult(
    normalizedMatrix,
    weightedNormalizedMatrix,
    optimalMax,
    optimalMin,
    maxComponents,
    minComponents,
    scores,
    ranksfromscores(scores)
  )
