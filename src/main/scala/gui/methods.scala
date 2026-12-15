package org.expr.mcdm.gui

import org.expr.mcdm.*

/** Scores and ranks of one method, one entry per alternative. */
case class Ranking(scores: Vec, ranks: Vec):
  def isFinite: Boolean =
    scores.forall(_.isFinite) && ranks.forall(_.isFinite)

/** A ranking method as it is listed on the page. */
case class RankingMethod(
    id: String,
    label: String,
    fullName: String,
    run: (Mat, Vec, Array[Direction]) => Either[String, Ranking],
    lowerIsBetter: Boolean = false
)

/** An objective weighting method as it is listed on the page. */
case class WeightingMethod(
    id: String,
    label: String,
    run: (Mat, Array[Direction]) => Vec
)

/*
To add a method to the page, add one line to `ranking` or `weighting`.
 */
object Methods:

  val ranking: Vector[RankingMethod] = Vector(
    RankingMethod("aras", "ARAS", "Additive ratio assessment",
      (m, w, d) => { val r = aras(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("aroman", "AROMAN", "Alternative ranking order method accounting for two-step normalization",
      (m, w, d) => { val r = aroman(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("cocoso", "CoCoSo", "Combined compromise solution",
      (m, w, d) => { val r = cocoso(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("codas", "CODAS", "Combinative distance-based assessment",
      (m, w, d) => { val r = codas(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("copras", "COPRAS", "Complex proportional assessment",
      (m, w, d) => { val r = copras(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("cradis", "CRADIS", "Compromise ranking of alternatives from distance to ideal solution",
      (m, w, d) => { val r = cradis(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("edas", "EDAS", "Evaluation based on distance from average solution",
      (m, w, d) => { val r = edas(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("ervd", "ERVD", "Election based on relative value distances",
      (m, w, d) => { val r = ervd(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("fuca", "FUCA", "Faire un choix adéquat",
      (m, w, d) => { val r = fuca(m, w, d); Right(Ranking(r.scores, r.ranks)) }, lowerIsBetter = true),
    RankingMethod("lmaw", "LMAW", "Logarithm methodology of additive weights",
      (m, w, d) => { val r = lmaw(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("mabac", "MABAC", "Multi-attributive border approximation area comparison",
      (m, w, d) => { val r = mabac(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("mairca", "MAIRCA", "Multi-attributive ideal-real comparative analysis",
      (m, w, d) => { val r = mairca(m, w, d); Right(Ranking(r.scores, r.ranks)) }, lowerIsBetter = true),
    RankingMethod("marcos", "MARCOS", "Measurement of alternatives and ranking according to compromise solution",
      (m, w, d) => { val r = marcos(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("moosra", "MOOSRA", "Multi-objective optimization on the basis of simple ratio analysis",
      (m, w, d) => moosra(m, w, d).map(r => Ranking(r.scores, r.ranks)).left.map(_ => "at least one criterion must be minimized")),
    RankingMethod("nds", "NDS", "Non-dominated sorting, without weights",
      (m, w, d) => { val r = nds(m, d); Right(Ranking(r.scores, ranksfromscores(r.scores))) }),
    RankingMethod("ocra", "OCRA", "Operational competitiveness rating",
      (m, w, d) => { val r = ocra(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("piv", "PIV", "Proximity indexed value",
      (m, w, d) => { val r = piv(m, w, d); Right(Ranking(r.scores, r.ranks)) }, lowerIsBetter = true),
    RankingMethod("psi", "PSI", "Preference selection index, with its own weights",
      (m, w, d) => { val r = psi(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("ram", "RAM", "Root assessment method",
      (m, w, d) => { val r = ram(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("rim", "RIM", "Reference ideal method",
      (m, w, d) => { val r = rim(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("rov", "ROV", "Range of value",
      (m, w, d) => { val r = rov(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("saw", "SAW", "Simple additive weighting",
      (m, w, d) => { val r = saw(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("spotis", "SPOTIS", "Stable preference ordering towards ideal solution",
      (m, w, d) => { val r = spotis(m, w, d); Right(Ranking(r.scores, r.ranks)) }, lowerIsBetter = true),
    RankingMethod("topsis", "TOPSIS", "Technique for order preference by similarity to ideal solution",
      (m, w, d) => { val r = topsis(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("waspas", "WASPAS", "Weighted aggregated sum product assessment",
      (m, w, d) => { val r = waspas(m, w, d); Right(Ranking(r.scores, r.ranks)) }),
    RankingMethod("wpm", "WPM", "Weighted product model",
      (m, w, d) => { val r = wpm(m, w, d); Right(Ranking(r.scores, r.ranks)) })
  )

  val weighting: Vector[WeightingMethod] = Vector(
    WeightingMethod("equal", "Equal", (m, d) => Array.fill(d.length)(1.0 / d.length)),
    WeightingMethod("entropy", "Entropy", (m, d) => entropy(m, d).weights),
    WeightingMethod("critic", "CRITIC", (m, d) => critic(m, d).weights),
    WeightingMethod("sd", "SD", (m, d) => sd(m, d).weights),
    WeightingMethod("merec", "MEREC", (m, d) => merec(m, d).weights),
    WeightingMethod("cilos", "CILOS", (m, d) => cilos(m, d).weights),
    WeightingMethod("idocriw", "IDOCRIW", (m, d) => idocriw(m, d).weights),
    WeightingMethod("lopcow", "LOPCOW", (m, d) => lopcow(m, d).weights),
    WeightingMethod("gini", "Gini", (m, d) => gini(m, d).weights)
  )

  /** Selected when the page opens. */
  val initial: Set[String] =
    Set("aras", "codas", "copras", "lmaw", "mabac", "marcos", "topsis")

  private val notComputable = "no finite score for these values"

  /** Runs a method; a failure or a non-finite score becomes a readable reason. */
  def run(method: RankingMethod, data: Mat, weights: Vec, directions: Array[Direction]): Either[String, Ranking] =
    try
      method.run(data, weights, directions).filterOrElse(_.isFinite, notComputable)
    catch case _: Exception => Left(notComputable)

  def weights(id: String, data: Mat, directions: Array[Direction]): Option[Vec] =
    try
      weighting.find(_.id == id).map(_.run(data, directions)).filter(_.forall(_.isFinite))
    catch case _: Exception => None
