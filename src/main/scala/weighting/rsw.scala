package org.expr.mcdm

case class RswResult(ranks: Vec, w: Vec) extends MCDMResult

def rsw(ranks: Vec): RswResult =
  require(ranks.nonEmpty, "the ranks are empty")
  require(ranks.forall(v => !v.isNaN && !v.isInfinite),
    "the ranks must not be NaN")
  val m = ranks.length
  val positionWeights = Array.tabulate(m)(i =>
    2.0 * (m - i) / (m.toDouble * (m + 1))
  )
  RswResult(ranks, rankWeights(ranks, positionWeights))
