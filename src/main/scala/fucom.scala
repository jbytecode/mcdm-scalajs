package org.expr.mcdm

case class FucomResult(
    priorities: Vec,
    w: Vec
) extends MCDMResult

def fucom(priorities: Vec): FucomResult =
  require(priorities.nonEmpty, "the priorities are empty")
  require(
    priorities.forall(p => p >= 1.0 && !p.isNaN && !p.isInfinite),
    "the priority of the most important criterion must be 1 and the others must not be smaller"
  )
  require(
    priorities.contains(1.0),
    "the priority of the most important criterion must be 1"
  )

  val scores = priorities.map(p => 1.0 / p)
  val weights = Statistics.scoresToWeights(scores)

  FucomResult(priorities, weights)
