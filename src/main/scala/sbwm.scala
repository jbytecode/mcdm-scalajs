package org.expr.mcdm

case class SbwmResult(
    weightsToBest: Vec,
    weightsToWorst: Vec,
    alpha: Double,
    consistency: Double,
    w: Vec
) extends MCDMResult

def sbwm(prefToBest: Vec, prefToWorst: Vec, alpha: Double = 0.5): SbwmResult =
  require(prefToBest.length == prefToWorst.length,
    "the lengths of the preference vectors are not equal")
  require(prefToBest.nonEmpty, "the preferences are empty")
  require(prefToBest.min == 1.0,
    "the preference of the best criterion over itself must be 1")
  require(prefToWorst.min == 1.0,
    "the preference of the worst criterion over itself must be 1")
  require(alpha >= 0.0 && alpha <= 1.0,
    "alpha must be between 0 and 1")
  val toBest = Statistics.scoresToWeights(prefToBest.map(v => 1.0 / v))
  val toWorst = Statistics.scoresToWeights(prefToWorst)
  val consistency = toBest.zip(toWorst).map((a, b) => math.abs(a - b)).sum
  val weights = toBest.zip(toWorst).map((a, b) =>
    alpha * a + (1.0 - alpha) * b
  )
  SbwmResult(toBest, toWorst, alpha, consistency, weights)
