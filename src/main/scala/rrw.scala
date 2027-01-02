package org.expr.mcdm

case class RrwResult(ranks: Vec, w: Vec) extends MCDMResult

def rrw(ranks: Vec): RrwResult =
  require(ranks.nonEmpty, "the ranks are empty")
  require(ranks.forall(v => !v.isNaN && !v.isInfinite),
    "the ranks must not be NaN")
  val positionWeights = Statistics.scoresToWeights(
    Array.tabulate(ranks.length)(i => 1.0 / (i + 1.0))
  )
  RrwResult(ranks, rankWeights(ranks, positionWeights))

def rankWeights(ranks: Vec, positionWeights: Vec): Vec =
  val sorted = ranks.zipWithIndex.sortBy((rank, _) => rank)
  val result = Array.fill(ranks.length)(0.0)
  sorted.groupBy((rank, _) => rank).values.foreach(group =>
    val sortedPositions = group.map(_._2).map(originalIndex =>
      sorted.indexWhere((_, index) => index == originalIndex)
    )
    val weight = sortedPositions.map(positionWeights.apply).sum / group.length
    group.foreach((_, originalIndex) => result(originalIndex) = weight)
  )
  result
