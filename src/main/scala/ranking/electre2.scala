package org.expr.mcdm

case class Electre2Result(
    decisionMatrix: Mat,
    weights: Vec,
    concordance: Mat,
    discordance: Mat,
    strong: Array[Array[Boolean]],
    weak: Array[Array[Boolean]],
    descending: VecInt,
    ascending: VecInt,
    relations: Array[Array[Symbol]],
    scores: Vec,
    ranking: Array[Int],
    bestIndex: Int
) extends MCDMResult

def electre2(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    c: (Double, Double, Double) = (0.65,0.75,0.85),
    d: (Double, Double) = (0.25,0.5),
    scales: Option[Vec] = None
): Electre2Result =
  require(
    0 <= c._1 && c._1 <= c._2 && c._2 <= c._3 && c._3 <= 1 &&
      0 <= d._1 && d._1 <= d._2 && d._2 <= 1,
    "The thresholds must be between 0 and 1 in increasing order"
  )
  val benefits = Outranking.benefitMatrix(decmat, directions)
  val normalized = Statistics.scoresToWeights(weights)
  val concordance = Outranking.concordance(benefits, normalized)
  val discordance = Outranking.discordance(
    benefits,
    Outranking.criterionScales(benefits, scales)
  )
  val n = decmat.length
  def passes(climit: Double, dlimit: Double): Array[Array[Boolean]] =
    Array.tabulate(n, n)((i, j) =>
      concordance(i)(j) >= climit - Outranking.tolerance &&
        discordance(i)(j) <= dlimit + Outranking.tolerance
    )
  val strong = Array.tabulate(n, n)((i, j) =>
    i != j &&
      concordance(i)(j) >= concordance(j)(i) - Outranking.tolerance &&
      (passes(c._3,d._2)(i)(j) || passes(c._2,d._1)(i)(j))
  )
  val weak = Array.tabulate(n, n)((i, j) =>
    i != j &&
      concordance(i)(j) >= concordance(j)(i) - Outranking.tolerance &&
      (passes(c._2,d._2)(i)(j) || passes(c._1,d._1)(i)(j))
  )

  def classes(strongGraph: Array[Array[Boolean]],
      weakGraph: Array[Array[Boolean]]): Array[Array[Int]] =
    val result = collection.mutable.ArrayBuffer[Array[Int]]()
    var remaining = (0 until n).toArray
    while remaining.nonEmpty do
      val strongCandidates = Outranking.undominated(strongGraph, remaining)
      val classNodes = Outranking.undominated(
        weakGraph,
        strongCandidates
      )
      result += classNodes
      val set = classNodes.toSet
      remaining = remaining.filterNot(set.contains)
    result.toArray

  val descending = Outranking.classRanks(classes(strong,weak),n)
  val reverseStrong = strong.transpose
  val reverseWeak = weak.transpose
  val ascending = Outranking.classRanks(
    classes(reverseStrong,reverseWeak).reverse,n
  )
  val scores = descending.zip(ascending).map((a,b) => (a+b).toDouble)
  val ranking = scores.indices.sortBy(i => scores(i)).map(_+1).toArray
  val relations = Outranking.intersection(descending,ascending)

  Electre2Result(
    decmat,normalized,concordance,discordance,strong,weak,
    descending,ascending,relations,scores,ranking,ranking.head
  )
