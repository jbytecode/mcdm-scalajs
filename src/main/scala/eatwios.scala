package org.expr.mcdm

case class EatwiosResult(
    normalizedMatrix: Mat,
    distances: Mat,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
EATWIOS (Efficiency Analysis Technique With Input and Output Satisficing). The minimized
criteria are the inputs and the maximized criteria are the outputs. At least one input
and one output are required. The satisficing levels are optional for each criterion. The
method is EATWOS if only the outputs have levels.

Peters, M. L. et al. (2012), Pioneering Supply Chain Design, Eul Verlag, 303-318.
 */
def eatwios(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    satisficing: Option[Array[Option[Double]]] = None
): EatwiosResult =

  val (_, m) = Matrix.size(decmat)
  val levels: Array[Option[Double]] = satisficing.getOrElse(Array.fill(m)(None))

  require(levels.length == m, "Length of satisficing must be equal to number of criteria")
  require(levels.flatten.forall(_ > 0.0), "the satisficing levels must be positive")
  require(decmat.forall(_.forall(_ >= 0.0)), "the values of the criteria must not be negative")
  require(directions.contains(Direction.Minimize), "at least one minimized criterion is required")
  require(directions.contains(Direction.Maximize), "at least one maximized criterion is required")

  val normalizedMatrix =
    Normalization.SatisficingNormalization(levels)(decmat, weights, directions)

  val best = Matrix.colminmax(normalizedMatrix, directions)

  // 1 + (x - min) for the inputs and 1 - (max - x) for the outputs
  val distances = normalizedMatrix.map(row => Matrix.subtract(row, best).map(1.0 + _))

  def weightedSum(row: Vec, direction: Direction): Double =
    (0 until m).filter(directions(_) == direction).map(j => row(j) * weights(j)).sum

  val scores = distances.map(row =>
    weightedSum(row, Direction.Maximize) / weightedSum(row, Direction.Minimize)
  )

  EatwiosResult(normalizedMatrix, distances, scores, ranksfromscores(scores))
