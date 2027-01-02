package org.expr.mcdm

case class SiwecResult(
    ratings: Mat,
    normalizedRatings: Mat,
    deviations: Vec,
    w: Vec
) extends MCDMResult

def siwec(ratings: Mat): SiwecResult =
  require(ratings.nonEmpty && ratings.forall(_.nonEmpty),
    "the ratings are empty")
  require(ratings.flatten.forall(_ >= 0.0),
    "the ratings must not be negative")
  require(ratings.flatten.exists(_ > 0.0),
    "at least one rating must be positive")

  val maximum = ratings.flatten.max
  val normalized = ratings.map(row => row.map(_ / maximum))
  val deviations = normalized.map(row =>
    if row.forall(_ == row.head) then 0.0
    else Statistics.std(row)
  )
  val m = normalized.head.length
  val scores = Array.tabulate(m)(j =>
    normalized.indices.map(i => normalized(i)(j) * deviations(i)).sum
  )
  SiwecResult(ratings, normalized, deviations,
    Statistics.scoresToWeights(scores))
