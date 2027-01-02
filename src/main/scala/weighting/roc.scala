package org.expr.mcdm

case class RocResult(ranks: Vec, w: Vec) extends MCDMResult

def roc(ranks: Vec): RocResult =
  require(ranks.nonEmpty, "the ranks are empty")
  require(ranks.forall(v => !v.isNaN && !v.isInfinite),
    "the ranks must not be NaN")

  val m = ranks.length
  val positionWeights = Array.tabulate(m)(i =>
    (i + 1 to m).map(j => 1.0 / j).sum / m
  )

  RocResult(ranks, rankWeights(ranks, positionWeights))
