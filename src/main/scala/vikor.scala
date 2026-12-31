package org.expr.mcdm

case class VikorResult(
    weightedNormalizedMatrix: Mat,
    s: Vec,
    r: Vec,
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
VIKOR. s is the group utility, r is the individual regret, and v is the weight of the
group utility in the scores. Lower scores are better.
 */
def vikor(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.InverseMaxMinRangeNormalization,
    v: Double = 0.5
): VikorResult =

  val w = weights.map(_ / weights.sum)

  val weightedNormalizedMatrix =
    Matrix.weightizeColumns(normalization(decmat, w, directions), w)

  val s = Matrix.rowsums(weightedNormalizedMatrix)
  val r = Matrix.rowmaxs(weightedNormalizedMatrix)

  val scores = s.zip(r).map((si, ri) =>
    v * (si - s.min) / (s.max - s.min) + (1.0 - v) * (ri - r.min) / (r.max - r.min)
  )

  val ranks = ranksfromscores(scores, reverse = false)

  VikorResult(weightedNormalizedMatrix, s, r, scores, ranks)
