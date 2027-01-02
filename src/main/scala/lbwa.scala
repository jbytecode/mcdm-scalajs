package org.expr.mcdm

case class LbwaResult(
    levels: Array[Int],
    values: Vec,
    elasticity: Double,
    w: Vec
) extends MCDMResult

def lbwa(
    levels: Array[Int],
    values: Vec,
    elasticity: Option[Double] = None
): LbwaResult =
  require(levels.nonEmpty, "the levels are empty")
  require(
    levels.length == values.length,
    "the lengths of the levels and the values must be equal"
  )
  require(levels.forall(_ >= 1), "the levels must be positive")
  require(
    values.forall(v => v >= 0.0 && !v.isNaN && !v.isInfinite),
    "the values must not be negative"
  )
  require(
    levels.zip(values).exists((level, value) => level == 1 && value == 0.0),
    "the most important criterion must have the level 1 and the value 0"
  )

  val r = levels.groupBy(identity).values.map(_.length).max
  val r0 = elasticity.getOrElse(r.toDouble + 1.0)

  require(
    r0 > r,
    s"the elasticity coefficient must be greater than $r, the number of criteria in the largest level"
  )
  require(
    values.forall(_ < r0),
    s"the values must be smaller than the elasticity coefficient, $r0"
  )

  val influences =
    levels.zip(values).map((level, value) => r0 / (level.toDouble * r0 + value))
  val weights = Statistics.scoresToWeights(influences)

  LbwaResult(levels, values, r0, weights)
