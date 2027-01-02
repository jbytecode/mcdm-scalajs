package org.expr.mcdm

case class OpaResult(
    expertRanks: Array[Int],
    criteriaRanks: Mat,
    alternativeRanks: Array[Mat],
    expertWeights: Vec,
    w: Vec,
    scores: Vec,
    ranking: Array[Int],
    bestIndex: Int
) extends MCDMResult

def opa(expertRanks: Array[Int], criteriaRanks: Mat,
    alternativeRanks: Array[Mat]): OpaResult =
  val e = criteriaRanks.length
  require(e > 0 && expertRanks.length == e &&
    alternativeRanks.length == e,
    "the ranks of the criteria and the alternatives are required for each expert")
  require(criteriaRanks.forall(_.forall(r => r >= 1.0)),
    "the ranks must be positive integers")
  require(expertRanks.forall(_ >= 1),
    "the ranks of the experts must be positive integers")
  val m = criteriaRanks.head.length
  require(m > 0, "the ranks are empty")
  require(alternativeRanks.forall(matrix =>
    matrix.length == alternativeRanks.head.length &&
    matrix.forall(_.length == m)),
    "the ranks of the alternatives must have a row for each alternative and a column for each criterion")
  require(alternativeRanks.forall(matrix =>
    matrix.flatten.forall(r => r >= 1.0)),
    "the ranks must be positive integers")

  val n = alternativeRanks.head.length
  val weights = Array.tabulate(e, m, n)((expert, criterion, alternative) =>
    val column = alternativeRanks(expert).map(_(criterion))
    val distinct = column.distinct.sorted
    val rank = column(alternative)
    distinct.filter(_ >= rank).map(h => 1.0 / h).sum /
      (expertRanks(expert).toDouble * criteriaRanks(expert)(criterion))
  )
  val total = weights.flatten.flatten.sum
  require(total > 0.0, "all of the ranks are missing")

  val normalized = weights.map(_.map(_.map(_ / total)))
  val expertWeights = Array.tabulate(e)(expert =>
    (0 until m).flatMap(criterion =>
      (0 until n).map(alternative => normalized(expert)(criterion)(alternative))
    ).sum
  )
  val criteriaWeights = Array.tabulate(m)(criterion =>
    (0 until e).flatMap(expert =>
      (0 until n).map(alternative => normalized(expert)(criterion)(alternative))
    ).sum
  )
  val scores = Array.tabulate(n)(alternative =>
    (0 until e).flatMap(expert =>
      (0 until m).map(criterion => normalized(expert)(criterion)(alternative))
    ).sum
  )
  val ranking = scores.indices.sortBy(i => -scores(i)).map(_ + 1).toArray

  OpaResult(expertRanks, criteriaRanks, alternativeRanks, expertWeights,
    criteriaWeights, scores, ranking, ranking.head)
