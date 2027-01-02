package org.expr.mcdm

// Relation of the alternative in the row to the alternative in the column
enum OresteRelation:
  case Preferred, NotPreferred, Indifferent, Incomparable

case class OresteResult(
    criteriaRanks: Vec,
    alternativeRanks: Mat,
    projections: Mat,
    globalRanks: Mat,
    preferenceIntensities: Mat,
    relations: Array[Array[OresteRelation]],
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
ORESTE (Organisation, Rangement Et Synthese De Donnees Relationnelles). Only the order of
the weights and of the values are used. Lower scores are better.

r is the order of the mean in the projections, which can be infinite but not zero, and
alpha is the weight of the ranks of the criteria. beta, gamma, and cstar are the
thresholds of the indifference and the conflict analysis. By default, they depend on the
numbers of the alternatives and the criteria.

Pastijn, H. and Leysen, J. (1989), https://doi.org/10.1016/0895-7177(89)90367-1
 */
def oreste(
    decmat: Mat,
    weights: Vec,
    directions: Array[Direction],
    r: Double = 1.0,
    alpha: Double = 0.5,
    beta: Option[Double] = None,
    gamma: Option[Double] = None,
    cstar: Option[Double] = None
): OresteResult =

  val (n, m) = Matrix.size(decmat)

  require(r != 0.0, "r must not be zero")
  require(alpha >= 0.0 && alpha <= 1.0, "alpha must be between 0 and 1")

  val criteriaRanks = Statistics.averageRanks(weights.map(-_))

  val alternativeRanks = decmat.transpose
    .zip(directions)
    .map((col, direction) =>
      Statistics.averageRanks(if direction == Direction.Maximize then col.map(-_) else col)
    )
    .transpose

  def project(criterion: Double, alternative: Double): Double =
    if r == Double.PositiveInfinity then math.max(criterion, alternative)
    else if r == Double.NegativeInfinity then math.min(criterion, alternative)
    else
      val mean = alpha * math.pow(criterion, r) + (1.0 - alpha) * math.pow(alternative, r)
      // Rounded so that rounding errors do not break the ties
      math.rint(math.pow(mean, 1.0 / r) * 1e10) / 1e10

  val projections = Array.tabulate(n, m)((i, j) => project(criteriaRanks(j), alternativeRanks(i)(j)))

  val globalRanks = Statistics.averageRanks(projections.flatten).grouped(m).toArray

  val scores = Matrix.rowsums(globalRanks)

  val intensities = Array.tabulate(n, n)((a, b) =>
    if a == b then 0.0
    else
      Matrix.subtract(globalRanks(b), globalRanks(a)).map(math.max(_, 0.0)).sum /
        ((n - 1.0) * m * m)
  )

  // The default thresholds are slightly shifted against rounding errors
  val tol = 1e-9
  val betaValue = beta.getOrElse((1.0 - tol) / ((n - 1.0) * m))
  val gammaValue = gamma.getOrElse((1.0 + tol) * math.max(m - 2, 0) / 4.0)
  val cstarValue = cstar.getOrElse((1.0 - tol) / (2.0 * (n - 1.0)))

  def relation(ab: Double, ba: Double): OresteRelation =
    val difference = math.abs(ab - ba)
    val smaller = math.min(ab, ba)
    if difference <= betaValue then
      if math.max(ab, ba) <= cstarValue then OresteRelation.Indifferent
      else OresteRelation.Incomparable
    else if smaller > 0.0 && smaller / difference >= gammaValue then OresteRelation.Incomparable
    else if ab > ba then OresteRelation.Preferred
    else OresteRelation.NotPreferred

  val relations = Array.tabulate(n, n)((a, b) =>
    if a == b then OresteRelation.Indifferent
    else relation(intensities(a)(b), intensities(b)(a))
  )

  OresteResult(
    criteriaRanks,
    alternativeRanks,
    projections,
    globalRanks,
    intensities,
    relations,
    scores,
    ranksfromscores(scores, reverse = false)
  )
