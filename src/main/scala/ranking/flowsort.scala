package org.expr.mcdm

enum FlowSortProfileType:
  case Limiting, Central

case class FlowSortResult(
    decisionMatrix: Mat,
    profiles: Mat,
    weights: Vec,
    positiveFlows: Vec,
    negativeFlows: Vec,
    scores: Vec,
    profilePositiveFlows: Mat,
    profileNegativeFlows: Mat,
    positiveCategories: Array[Int],
    negativeCategories: Array[Int],
    categories: Array[Int]
) extends MCDMResult

def flowsort(
    decmat: Mat,
    profiles: Mat,
    weights: Vec,
    directions: Array[Direction],
    preferences: Array[PrometheePreference],
    qs: Vec,
    ps: Vec,
    profileType: FlowSortProfileType = FlowSortProfileType.Limiting
): FlowSortResult =
  require(decmat.nonEmpty && decmat.forall(_.nonEmpty),
    "the decision matrix must not be empty")
  require(profiles.length > 1,
    "At least two profiles are required")
  require(profiles.forall(_.length == decmat.head.length),
    "profiles must have a column for each criterion")
  require(weights.length == decmat.head.length,
    "weights must match the number of criteria")
  require(directions.length == decmat.head.length,
    "directions must match the number of criteria")
  require(preferences.length == decmat.head.length,
    "preferences must match the number of criteria")
  require(qs.length == decmat.head.length,
    "q parameters must match the number of criteria")
  require(ps.length == decmat.head.length,
    "p parameters must match the number of criteria")

  val normalized = Statistics.scoresToWeights(weights)
  val n = decmat.length
  val k = profiles.length
  val positiveFlows = Array.fill(n)(0.0)
  val negativeFlows = Array.fill(n)(0.0)
  val profilePositiveFlows = Array.tabulate(n,k)((_,_) => 0.0)
  val profileNegativeFlows = Array.tabulate(n,k)((_,_) => 0.0)

  for i <- 0 until n do
    val combined = profiles ++ Array(decmat(i))
    val degrees = preferenceDegrees(
      combined,
      normalized,
      directions,
      preferences,
      qs,
      ps
    )
    val (combinedPositive, combinedNegative) = prometheeFlows(degrees)
    positiveFlows(i) = combinedPositive.last
    negativeFlows(i) = combinedNegative.last
    for h <- 0 until k do
      profilePositiveFlows(i)(h) = combinedPositive(h)
      profileNegativeFlows(i)(h) = combinedNegative(h)

  val scores = positiveFlows.zip(negativeFlows).map((positive, negative) =>
    positive - negative
  )
  val profileScores = Array.tabulate(n,k)((i,h) =>
    profilePositiveFlows(i)(h) - profileNegativeFlows(i)(h)
  )

  def bounds(flows: Vec): Vec =
    profileType match
      case FlowSortProfileType.Limiting =>
        flows.slice(1, flows.length - 1)
      case FlowSortProfileType.Central =>
        flows.zip(flows.tail).map((a,b) => (a+b)/2.0)

  def category(flow: Double, flows: Vec): Int =
    val categoryBounds = bounds(flows)
    1 + categoryBounds.count(bound => bound >= flow - 1e-10)

  def negativeCategory(flow: Double, flows: Vec): Int =
    val categoryBounds = bounds(flows)
    1 + categoryBounds.count(bound => bound < flow - 1e-10)

  val positiveCategories = Array.tabulate(n)(i =>
    category(positiveFlows(i),profilePositiveFlows(i))
  )
  val negativeCategories = Array.tabulate(n)(i =>
    negativeCategory(negativeFlows(i),profileNegativeFlows(i))
  )
  val categories = Array.tabulate(n)(i =>
    category(scores(i),profileScores(i))
  )

  FlowSortResult(
    decmat,
    profiles,
    normalized,
    positiveFlows,
    negativeFlows,
    scores,
    profilePositiveFlows,
    profileNegativeFlows,
    positiveCategories,
    negativeCategories,
    categories
  )
