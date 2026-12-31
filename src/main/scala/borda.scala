package org.expr.mcdm

case class BordaResult(
    scores: Vec,
    ranks: Vec
) extends MCDMResult

/*
Borda count. Rows are the alternatives and columns are the ranks given by the methods
(1 = best), as in Copeland. The score is the sum of the ranks, lower is better. Tied
alternatives share a rank.
 */
def borda(rankmatrix: Mat): BordaResult =
  val scores = Matrix.rowsums(rankmatrix)
  BordaResult(scores, ranksfromscores(scores, reverse = false))
