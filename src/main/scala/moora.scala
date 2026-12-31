package org.expr.mcdm

enum MooraType:
  case Reference, Ratio

case class MooraResult(
    normalizedMatrix: Mat,
    weightedNormalizedMatrix: Mat,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
MOORA (Multi-Objective Optimization on the basis of Ratio Analysis).

Reference: the score is the largest distance to the reference point, lower is better.
Ratio: the score is the sum of the maximized minus the sum of the minimized criteria,
higher is better.
 */
def moora(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.VectorNormNormalization,
    mooraType: MooraType = MooraType.Reference
): MooraResult =

  val w = weights.map(_ / weights.sum)

  val normalizedMatrix = normalization(decmat, w, directions)

  val weightedNormalizedMatrix = Matrix.weightizeColumns(normalizedMatrix, w)

  val scores = mooraType match
    case MooraType.Reference =>
      val reference = Matrix.colminmax(weightedNormalizedMatrix, directions)
      weightedNormalizedMatrix.map(row => Matrix.subtract(row, reference).map(math.abs).max)
    case MooraType.Ratio =>
      weightedNormalizedMatrix.map(row =>
        row
          .zip(directions)
          .map((x, direction) => if direction == Direction.Maximize then x else -x)
          .sum
      )

  val ranks = ranksfromscores(scores, reverse = mooraType == MooraType.Ratio)

  MooraResult(normalizedMatrix, weightedNormalizedMatrix, scores, ranks)
