package org.expr.mcdm

case class PipreciasResult(s: Vec, w: Vec) extends MCDMResult

def piprecias(s: Vec): PipreciasResult =
  require(s.nonEmpty, "the relative importance vector is empty")
  require(s.head == 1.0, "the first element of s must be 1")
  require(s.forall(v => v >= 0.1 && v <= 1.9),
    "the elements of s must be between 0.1 and 1.9")
  PipreciasResult(s, Statistics.scoresToWeights(s.map(v => 1.0 / (2.0 - v))))
