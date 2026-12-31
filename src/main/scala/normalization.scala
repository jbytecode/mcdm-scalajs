package org.expr.mcdm

import org.expr.mcdm.Mat
import org.expr.mcdm.Vec
import org.expr.mcdm.Direction

import scala.math

object Normalization:

  /* 
  Vector Norm Normalization
   */
  def VectorNormNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =
    val (n, m) = Matrix.size(decmat)
    val columnnorms = Matrix.applyFunctionToColumns(decmat, Matrix.norm)
    Array.tabulate(n, m)((i, j) => decmat(i)(j) / columnnorms(j))



  def DivideByColumnsSumNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =

    val (n, m) = Matrix.size(decmat)

    val columnsums = Matrix.colsums(decmat)

    Array.tabulate(n, m)((i, j) => decmat(i)(j) / columnsums(j))




  def MaxMinRangeNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =

    val (n, m) = Matrix.size(decmat)

    val columnmins = Matrix.colmins(decmat)

    val columnmaxs = Matrix.colmaxs(decmat)

    Array.tabulate(n, m)((i, j) =>
      if directions(j) == Direction.Maximize
      then (decmat(i)(j) - columnmins(j)) / (columnmaxs(j) - columnmins(j))
      else (columnmaxs(j) - decmat(i)(j)) / (columnmaxs(j) - columnmins(j))
    )





  def DivideByColumnMaxMinNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =

    val (n, m) = Matrix.size(decmat)

    val columnmins = Matrix.colmins(decmat)

    val columnmaxs = Matrix.colmaxs(decmat)

    Array.tabulate(n, m)((i, j) =>
      directions(j) match
        case Direction.Maximize => decmat(i)(j) / columnmaxs(j)
        case Direction.Minimize => columnmins(j) / decmat(i)(j)
    )



  def NullNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =
    decmat
  


  def DivideByAllNormNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =

    val (n, m) = Matrix.size(decmat)

    val matmat = Array.tabulate(n, m)((i, j) => decmat(i)(j) * decmat(i)(j))

    val sumofall = matmat.flatten.sum

    val sqrtsum = math.sqrt(sumofall)

    Array.tabulate(n, m)((i, j) => decmat(i)(j) / sqrtsum)



  def MarcosNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =

    val (row, col) = Matrix.size(decmat)
    val AAI = Matrix.zeros(col)
    val AI = Matrix.zeros(col)
    val temp = Matrix.appendrow(Matrix.appendrow(decmat, AI), AAI)
    var normalizedDecisionMat = Matrix.similar(temp)


    for i <- 0 until col do
      if directions(i) == Direction.Maximize then
        AI(i) = Matrix.getcolat(decmat, i).max
        temp(row + 0)(i) = AI(i)
        AAI(i) = Matrix.getcolat(decmat, i).min
        temp(row + 1)(i) = AAI(i)
        normalizedDecisionMat = Matrix.setcolat(normalizedDecisionMat, i, Matrix.getcolat(temp, i).map(_ / AI(i)))
      else
        AI(i) = Matrix.getcolat(decmat, i).min
        temp(row + 0)(i) = AI(i)
        AAI(i) = Matrix.getcolat(decmat, i).max
        temp(row + 1)(i) = AAI(i)
        normalizedDecisionMat = Matrix.setcolat(normalizedDecisionMat, i, Matrix.getcolat(temp, i).map(AI(i)/_))

    normalizedDecisionMat
    

    

  def InverseDivideByColumnMaxMinNormalization(mat: Mat, weights: Vec = Array.emptyDoubleArray, fns: Array[Direction]): Mat =
    
    val (row, col) = Matrix.size(mat)

    // Column minima and maxima are computed once, not once per cell
    val columnmins = Matrix.colmins(mat)
    val columnmaxs = Matrix.colmaxs(mat)

    Array.tabulate(row, col)((i, j) =>
      if fns(j) == Direction.Maximize then
        columnmins(j) / mat(i)(j)
      else
        mat(i)(j) / columnmaxs(j)
    )


  /*
  Vector norm normalization that considers the directions of the criteria:
  x / norm(x) for the maximized and 1 - x / norm(x) for the minimized criteria.
   */
  def ComplementVectorNormNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =

    val (n, m) = Matrix.size(decmat)

    val normalized = VectorNormNormalization(decmat, weights, directions)

    Array.tabulate(n, m)((i, j) =>
      directions(j) match
        case Direction.Maximize => normalized(i)(j)
        case Direction.Minimize => 1.0 - normalized(i)(j)
    )



  /*
  p = log(x) / sum(log(x)) for the maximized and (1 - p) / (n - 1) for the minimized
  criteria, where n is the number of alternatives. All values must be positive.
   */
  def LogarithmicNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =

    require(decmat.forall(_.forall(_ > 0.0)), "the values of the decision matrix must be positive")

    val (n, m) = Matrix.size(decmat)

    val logs = decmat.map(_.map(math.log))

    val columnsums = Matrix.colsums(logs)

    Array.tabulate(n, m)((i, j) =>
      val p = logs(i)(j) / columnsums(j)
      directions(j) match
        case Direction.Maximize => p
        case Direction.Minimize => (1.0 - p) / (n - 1.0)
    )



  /*
  Max-min range normalization with the directions reversed: the best value of
  a criterion is 0 and the worst value is 1.
   */
  def InverseMaxMinRangeNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =

    MaxMinRangeNormalization(decmat, weights, Matrix.inversedirections(directions))



  /*
  Divides each column by its maximum regardless of the direction of the criterion.
   */
  def DivideByColumnMaxNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =

    val (n, m) = Matrix.size(decmat)

    val columnmaxs = Matrix.colmaxs(decmat)

    Array.tabulate(n, m)((i, j) => decmat(i)(j) / columnmaxs(j))



  /*
  x / max for the maximized and 1 - (x - min) / max for the minimized criteria,
  so the best value is always 1.
   */
  def ReverseDivideByColumnMaxNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =

    val (n, m) = Matrix.size(decmat)

    val columnmins = Matrix.colmins(decmat)

    val columnmaxs = Matrix.colmaxs(decmat)

    Array.tabulate(n, m)((i, j) =>
      directions(j) match
        case Direction.Maximize => decmat(i)(j) / columnmaxs(j)
        case Direction.Minimize => 1.0 - (decmat(i)(j) - columnmins(j)) / columnmaxs(j)
    )



  /*
  0.01 + 0.99 * (1 - |x - ideal| / range), where the ideal value is the maximum or
  the minimum of the column. The values of a constant column are 1.
  JMcDM also accepts a target value as the ideal; Direction has no such case.
   */
  def TargetRangeNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =

    val (n, m) = Matrix.size(decmat)

    val columnmins = Matrix.colmins(decmat)

    val columnmaxs = Matrix.colmaxs(decmat)

    val ideals = Matrix.colminmax(decmat, directions)

    Array.tabulate(n, m)((i, j) =>
      val range = columnmaxs(j) - columnmins(j)
      if range == 0.0 then 1.0
      else 0.01 + 0.99 * (1.0 - math.abs(decmat(i)(j) - ideals(j)) / range)
    )



  /*
  x / max for the maximized and min / x for the minimized criteria, where max is the
  maximum of all maximized columns and min is the minimum of all minimized columns.
   */
  def GroupedDivideByMaxMinNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =

    val (n, m) = Matrix.size(decmat)

    // An empty group is never read below, so its initial value does not matter
    val groupmax = Matrix.colmaxs(decmat).zip(directions)
      .collect { case (x, Direction.Maximize) => x }
      .foldLeft(Double.NegativeInfinity)(math.max)

    val groupmin = Matrix.colmins(decmat).zip(directions)
      .collect { case (x, Direction.Minimize) => x }
      .foldLeft(Double.PositiveInfinity)(math.min)

    Array.tabulate(n, m)((i, j) =>
      directions(j) match
        case Direction.Maximize => decmat(i)(j) / groupmax
        case Direction.Minimize => groupmin / decmat(i)(j)
    )



  /*
  (x - mean) / sd for each column, where sd is the population standard deviation. The
  values of a constant column are 0.
   */
  def StandardizationNormalization(
      decmat: Mat,
      weights: Vec,
      directions: Array[Direction]
  ): Mat =

    decmat.transpose
      .map(col =>
        if col.forall(_ == col.head) then Matrix.zeros(col.length)
        else
          val mu = Statistics.mean(col)
          val sigma = math.sqrt(Statistics.mean(col.map(x => (x - mu) * (x - mu))))
          col.map(x => (x - mu) / sigma)
      )
      .transpose



  /*
  Vector norm normalization with optional satisficing levels. The values of a maximized
  criterion with a level are min(x / level, 1). The values of a minimized criterion with
  a level are replaced by max(x / level, 1) before the vector norm normalization. The
  values of a zero column are 0.
   */
  def SatisficingNormalization(levels: Array[Option[Double]]): NormalizationFunction =
    (decmat, weights, directions) =>

      def vectorNormalize(col: Vec): Vec =
        val norm = Matrix.norm(col)
        if norm == 0.0 then Matrix.zeros(col.length) else col.map(_ / norm)

      decmat.transpose.zipWithIndex
        .map((col, j) =>
          (directions(j), levels(j)) match
            case (_, None) => vectorNormalize(col)
            case (Direction.Maximize, Some(level)) => col.map(x => math.min(x / level, 1.0))
            case (Direction.Minimize, Some(level)) =>
              vectorNormalize(col.map(x => math.max(x / level, 1.0)))
        )
        .transpose
