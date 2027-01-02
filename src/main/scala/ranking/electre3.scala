package org.expr.mcdm

type ElectreThreshold = Double => Double

case class Electre3Result(
    decisionMatrix: Mat,
    weights: Vec,
    concordance: Mat,
    credibility: Mat,
    descending: VecInt,
    ascending: VecInt,
    relations: Array[Array[Symbol]],
    scores: Vec,
    ranking: Array[Int],
    bestIndex: Int
) extends MCDMResult

def electre3(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    qs: Vec,
    ps: Vec,
    vetoes: Option[Vec] = None,
    discrimination: Double => Double =
      x => 0.3 - 0.15 * x
): Electre3Result =
  val (n, m) = Matrix.size(decmat)
  require(qs.length == m && ps.length == m,
    "The thresholds must have an element for each criterion")
  require(vetoes.isEmpty || vetoes.get.length == m,
    "The veto thresholds must have an element for each criterion")

  val benefits = Outranking.benefitMatrix(decmat, directions)
  val normalized = Statistics.scoresToWeights(weights)
  val concordance = Array.tabulate(n, n)((i, j) =>
    if i == j then 1.0
    else
      (0 until m).map(k =>
        val difference = benefits(j)(k) - benefits(i)(k)
        val partial =
          if difference <= qs(k) then 1.0
          else if difference >= ps(k) then 0.0
          else if ps(k) == qs(k) then 0.0
          else (ps(k) - difference) / (ps(k) - qs(k))
        normalized(k) * partial
      ).sum
  )

  val credibility = Array.tabulate(n, n)((i, j) =>
    if i == j then 1.0
    else
      var value = concordance(i)(j)
      for k <- 0 until m do
        val difference = benefits(j)(k) - benefits(i)(k)
        val veto = vetoes.map(_(k)).getOrElse(Double.PositiveInfinity)
        val vetoDiscordance =
          if difference <= ps(k) then 0.0
          else if difference >= veto then 1.0
          else if veto.isInfinite then 0.0
          else (difference - ps(k)) / (veto - ps(k))
        if vetoDiscordance > concordance(i)(j) && concordance(i)(j) < 1.0
        then
          value *= (1.0 - vetoDiscordance) / (1.0 - concordance(i)(j))
      value
  )

  def outranks(a: Int, b: Int, level: Double): Boolean =
    a != b &&
      credibility(a)(b) > level + Outranking.tolerance &&
      credibility(a)(b) >
        credibility(b)(a) + discrimination(credibility(a)(b)) +
          Outranking.tolerance

  def distill(subset: Array[Int], selectMaximum: Boolean): Array[Int] =
    if subset.length <= 1 then subset
    else
      var level = subset.flatMap(a =>
        subset.filter(_ != a).map(b => credibility(a)(b))
      ).max
      while subset.length > 1 && level > 0.0 do
        val cutoff = discrimination(level)
        require(cutoff >= 0.0, "The values of s must be nonnegative")
        val nextValues = subset.flatMap(a =>
          subset.filter(b => b != a && credibility(a)(b) < level - cutoff)
            .map(b => credibility(a)(b))
        )
        level = if nextValues.isEmpty then 0.0 else nextValues.max
        val qualifications = subset.map(a =>
          subset.count(b => outranks(a,b,level)) -
            subset.count(b => outranks(b,a,level))
        )
        val selectedValue = if selectMaximum
          then qualifications.max else qualifications.min
        val keep = subset.zip(qualifications)
          .filter((_, q) => q == selectedValue).map(_._1)
        if keep.nonEmpty then
          val oldLength = subset.length
          if keep.length == oldLength then
            return subset
          else
            val result = keep
            if result.length == 1 then return result
            return distill(result, selectMaximum)
      subset

  def distillation(selectMaximum: Boolean): Array[Array[Int]] =
    val result = collection.mutable.ArrayBuffer[Array[Int]]()
    var remaining = (0 until n).toArray
    while remaining.nonEmpty do
      val classNodes = distill(remaining, selectMaximum)
      result += classNodes
      val set = classNodes.toSet
      remaining = remaining.filterNot(set.contains)
    result.toArray

  val descendingClasses = distillation(true)
  val descending = Outranking.classRanks(descendingClasses,n)
  val ascendingClasses = distillation(false).reverse
  val ascending = Outranking.classRanks(ascendingClasses,n)
  val scores = descending.zip(ascending).map((a,b) => (a+b).toDouble)
  val ranking = scores.indices.sortBy(i => scores(i)).map(_+1).toArray
  val relations = Outranking.intersection(descending,ascending)

  Electre3Result(
    decmat,normalized,concordance,credibility,
    descending,ascending,relations,scores,ranking,ranking.head
  )
