package org.expr.mcdm

case class CcsdResult(
    weights: Vec,
    converged: Boolean
) extends MCDMResult

/*
CCSD (Correlation Coefficient and Standard Deviation). The weights are the solution of a
system of nonlinear equations, which is solved by averaged fixed point iterations.
converged is false if the changes in the weights exceed tol after maxiter iterations.

Wang, Y. M. and Luo, Y. (2010), https://doi.org/10.1016/j.mcm.2009.07.016
 */
def ccsd(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.MaxMinRangeNormalization,
    tol: Double = 1e-10,
    maxiter: Int = 1000
): CcsdResult =

  val normalizedMat =
    Matrix.zeroConstantColumns(normalization(decmat, Array.emptyDoubleArray, directions))

  val columns = normalizedMat.transpose
  val m = columns.length
  val sds = columns.map(Statistics.std)

  def update(w: Vec): Vec =
    val scores = Array.tabulate(m) { j =>
      val others = normalizedMat.map(row =>
        row.indices.filter(_ != j).map(k => row(k) * w(k)).sum
      )
      val distance = 1.0 - Statistics.correlationZeroIfConstant(columns(j), others)
      // Perfectly correlated criteria have no conflict
      if distance < 1e-12 then 0.0 else sds(j) * math.sqrt(distance)
    }
    Statistics.scoresToWeights(scores, sds)

  var w = Array.fill(m)(1.0 / m)
  var converged = false
  var iteration = 0

  while !converged && iteration < maxiter do
    val updated = update(w)
    converged = Matrix.subtract(updated, w).map(math.abs).max <= tol
    // The iterations can oscillate if they are not averaged
    w = if converged then updated else Matrix.elementwiseAdd(w, updated).map(_ / 2.0)
    iteration += 1

  CcsdResult(w, converged)
