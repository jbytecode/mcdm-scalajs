package org.expr.mcdm

case class Electre1Result(
    decisionMatrix: Mat,
    weights: Vec,
    concordance: Mat,
    discordance: Mat,
    outranking: Array[Array[Boolean]],
    circuits: Array[Array[Int]],
    kernel: Array[Int],
    bestIndex: Array[Int]
) extends MCDMResult

def findElectreKernel(graph: Array[Array[Boolean]],
    groups: Array[Array[Int]]): Array[Int] =
  val sources = groups.filter(group =>
    !groups.exists(other =>
      other != group && other.exists(a =>
        group.exists(b => graph(a)(b))
      )
    )
  )
  sources.flatten.distinct.sorted

def electre1(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    c: Double = 0.75,
    d: Double = 0.5,
    scales: Option[Vec] = None
): Electre1Result =
  require(c >= 0.0 && c <= 1.0 && d >= 0.0 && d <= 1.0,
    "The thresholds must be between 0 and 1")
  val benefits = Outranking.benefitMatrix(decmat, directions)
  val normalized = Statistics.scoresToWeights(weights)
  val concordance = Outranking.concordance(benefits, normalized)
  val discordance = Outranking.discordance(
    benefits,
    Outranking.criterionScales(benefits, scales)
  )
  val n = decmat.length
  val outranking = Array.tabulate(n, n)((i, j) =>
    i != j &&
      concordance(i)(j) >= c - Outranking.tolerance &&
      discordance(i)(j) <= d + Outranking.tolerance
  )
  val groups = Outranking.circuitGroups(outranking)
  val kernel = findElectreKernel(outranking, groups)
  val circuits = groups.filter(_.length > 1)

  Electre1Result(
    decmat,
    normalized,
    concordance,
    discordance,
    outranking,
    circuits,
    kernel,
    kernel.map(_ + 1)
  )
