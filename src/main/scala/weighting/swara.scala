package org.expr.mcdm

case class SwaraResult(s: Vec, order: Array[Int], w: Vec) extends MCDMResult

def swara(s: Vec, order: Option[Array[Int]] = None): SwaraResult =
  require(s.nonEmpty, "the comparative importance vector is empty")
  require(s.head == 0.0, "the first element of s must be 0")
  require(s.forall(v => v >= 0.0 && !v.isNaN && !v.isInfinite),
    "the elements of s must not be negative")
  val permutation = order.getOrElse(Array.tabulate(s.length)(i => i + 1))
  require(permutation.sorted.sameElements(Array.tabulate(s.length)(i => i + 1)),
    s"order must be a permutation of 1:${s.length}")

  val cumulative = s.scanLeft(1.0)((product, value) => product * (1.0 + value)).tail
  val sortedWeights = Statistics.scoresToWeights(cumulative.map(v => 1.0 / v))
  val weights = Array.ofDim[Double](s.length)
  permutation.zipWithIndex.foreach((criterion, position) =>
    weights(criterion - 1) = sortedWeights(position)
  )
  SwaraResult(s, permutation, weights)
