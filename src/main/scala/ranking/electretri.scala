package org.expr.mcdm

case class ElectreTriBResult(
    decisionMatrix: Mat,
    profiles: Mat,
    weights: Vec,
    credibility: Mat,
    profileCredibility: Mat,
    relations: Array[Array[Symbol]],
    pessimisticCategories: Array[Int],
    optimisticCategories: Array[Int]
) extends MCDMResult

case class ElectreTriCResult(
    decisionMatrix: Mat,
    profiles: Mat,
    weights: Vec,
    credibility: Mat,
    profileCredibility: Mat,
    relations: Array[Array[Symbol]],
    descendingCategories: Array[Int],
    ascendingCategories: Array[Int]
) extends MCDMResult

private def electreTriPair(
    a: Vec,
    b: Vec,
    weights: Vec,
    qs: Vec,
    ps: Vec,
    vs: Option[Vec]
): (Double, Double) =
  var concordance = 0.0
  val discordance = Array.fill(a.length)(0.0)
  for j <- a.indices do
    val q = qs(j)
    val p = ps(j)
    val v = vs.map(_(j)).getOrElse(Double.PositiveInfinity)
    require(q >= 0.0 && q <= p && p <= v,
      "The thresholds must satisfy 0 <= q <= p <= v")
    val advantage = b(j) - a(j)
    val partial =
      if advantage <= q then 1.0
      else if advantage >= p then 0.0
      else (p - advantage) / (p - q)
    concordance += weights(j) * partial
    discordance(j) =
      if advantage <= p then 0.0
      else if advantage >= v then 1.0
      else if v.isInfinite then 0.0
      else (advantage - p) / (v - p)
  concordance = math.min(concordance,1.0)
  var credibility = concordance
  if concordance > 0.0 && concordance < 1.0 then
    for d <- discordance if d > concordance do
      credibility *= (1.0-d)/(1.0-concordance)
  (concordance, credibility)

def electretrib(
    decmat: Mat,
    profiles: Mat,
    weights: Vec,
    directions: Array[Direction],
    qs: Vec,
    ps: Vec,
    vs: Option[Vec] = None,
    lambda: Double = 0.75
): ElectreTriBResult =
  require(lambda >= 0.5 && lambda <= 1.0,
    "lambda must be between 0.5 and 1")
  val (n, m) = Matrix.size(decmat)
  val k = profiles.length
  require(k > 0, "At least one profile is required")
  require(profiles.forall(_.length == m),
    "The profiles must have a value for each criterion")
  require(qs.length == m && ps.length == m,
    "The thresholds must have an element for each criterion")
  require(vs.isEmpty || vs.get.length == m,
    "The veto thresholds must have an element for each criterion")

  val normalized = Statistics.scoresToWeights(weights)
  val alternatives = Outranking.benefitMatrix(decmat,directions)
  val benefitProfiles = Outranking.benefitMatrix(profiles,directions)
  for h <- 0 until k - 1 do
    require(
      benefitProfiles(h).zip(benefitProfiles(h + 1)).forall((a,b) => a >= b),
      "The bounds must be ordered from the best to the worst"
    )

  val forward = Array.tabulate(n,k)((i,h) =>
    electreTriPair(alternatives(i),benefitProfiles(h),
      normalized,qs,ps,vs)._2
  )
  val backward = Array.tabulate(n,k)((i,h) =>
    electreTriPair(benefitProfiles(h),alternatives(i),
      normalized,qs,ps,vs)._2
  )

  val acceptedForward = forward.map(row =>
    row.map(_ >= lambda - Outranking.tolerance)
  )
  val acceptedBackward = backward.map(row =>
    row.map(_ >= lambda - Outranking.tolerance)
  )
  val relations = Array.tabulate(n,k)((i,h) =>
    val forwardAccepted = acceptedForward(i)(h)
    val backwardAccepted = acceptedBackward(i)(h)
    if forwardAccepted && backwardAccepted then Symbol("I")
    else if forwardAccepted then Symbol("P")
    else if backwardAccepted then Symbol("N")
    else Symbol("R")
  )

  val pessimistic = Array.tabulate(n)(i =>
    val firstPreferred = (0 until k).find(h =>
      relations(i)(h) == Symbol("P") ||
        relations(i)(h) == Symbol("I")
    )
    firstPreferred.map(_ + 1).getOrElse(k + 1)
  )
  val optimistic = Array.tabulate(n)(i =>
    val lastNegative = (0 until k).reverse.find(h =>
      relations(i)(h) == Symbol("N")
    )
    lastNegative.map(_ + 2).getOrElse(1)
  )

  ElectreTriBResult(
    decmat,profiles,normalized,forward,backward,
    relations,pessimistic,optimistic
  )

def electretric(
    decmat: Mat,
    profiles: Mat,
    weights: Vec,
    directions: Array[Direction],
    qs: Vec,
    ps: Vec,
    vs: Option[Vec] = None,
    lambda: Double = 0.75
): ElectreTriCResult =
  require(lambda >= 0.5 && lambda <= 1.0,
    "lambda must be between 0.5 and 1")
  val (n,m) = Matrix.size(decmat)
  val k = profiles.length
  require(k > 1, "At least two categories are required")
  require(profiles.forall(_.length == m),
    "The profiles must have a value for each criterion")
  require(qs.length == m && ps.length == m,
    "The thresholds must have an element for each criterion")
  require(vs.isEmpty || vs.get.length == m,
    "The veto thresholds must have an element for each criterion")

  val normalized = Statistics.scoresToWeights(weights)
  val alternatives = Outranking.benefitMatrix(decmat,directions)
  val benefitProfiles = Outranking.benefitMatrix(profiles,directions)
  for h <- 0 until k - 1 do
    require(
      benefitProfiles(h).zip(benefitProfiles(h + 1)).forall((a,b) => a >= b),
      "The profiles must be ordered from the best to the worst"
    )
  val forward = Array.tabulate(n,k)((i,h) =>
    electreTriPair(alternatives(i),benefitProfiles(h),
      normalized,qs,ps,vs)._2
  )
  val backward = Array.tabulate(n,k)((i,h) =>
    electreTriPair(benefitProfiles(h),alternatives(i),
      normalized,qs,ps,vs)._2
  )
  val acceptedForward = forward.map(row =>
    row.map(_ >= lambda - Outranking.tolerance)
  )
  val acceptedBackward = backward.map(row =>
    row.map(_ >= lambda - Outranking.tolerance)
  )
  val relations = Array.tabulate(n,k)((i,h) =>
    val forwardAccepted = acceptedForward(i)(h)
    val backwardAccepted = acceptedBackward(i)(h)
    if forwardAccepted && backwardAccepted then Symbol("I")
    else if forwardAccepted then Symbol("P")
    else if backwardAccepted then Symbol("N")
    else Symbol("R")
  )

  val similarity = Array.tabulate(n,k)((i,h) =>
    math.min(forward(i)(h),backward(i)(h))
  )
  def choose(i: Int,h: Int,neighbor: Int): Int =
    if neighbor < 0 || neighbor >= k ||
      similarity(i)(h) > similarity(i)(neighbor)+Outranking.tolerance
    then h else neighbor

  val descending = Array.tabulate(n)(i =>
    val h = (0 until k).find(h => acceptedForward(i)(h))
    h match
      case None => k - 1
      case Some(index) =>
        choose(i,index,index-1) + 1
  )
  val ascending = Array.tabulate(n)(i =>
    val h = (0 until k).reverse.find(h => acceptedBackward(i)(h))
    h match
      case None => 1
      case Some(index) =>
        choose(i,index,index+1) + 1
  )

  ElectreTriCResult(
    decmat,profiles,normalized,forward,backward,
    relations,descending,ascending
  )
