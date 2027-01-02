package org.expr.mcdm

case class WingsResult(
    matrix: Mat,
    scaledMatrix: Mat,
    totalMatrix: Mat,
    impact: Vec,
    receptivity: Vec,
    involvement: Vec,
    role: Vec,
    w: Vec
) extends MCDMResult

def wings(matrix: Mat): WingsResult =
  require(matrix.nonEmpty && matrix.forall(_.length == matrix.length),
    "the matrix must be square")
  require(matrix.flatten.forall(_.isFinite),
    "the matrix must have finite values")
  require(matrix.indices.forall(i => matrix(i)(i) >= 0.0),
    "the strengths must not be negative")
  require(
    matrix.indices.exists(i =>
      matrix.indices.exists(j => i != j && matrix(i)(j) != 0.0)
    ) || matrix.flatten.count(_ != 0.0) > 1,
    "the matrix must have at least one influence or two strengths"
  )

  val m = matrix.length
  val absoluteSum = matrix.flatten.map(math.abs).sum
  require(absoluteSum > 0.0, "the matrix must not be zero")
  val scaled = matrix.map(row => row.map(_ / absoluteSum))

  val identity = Matrix.identity(m)
  val inverse = Matrix.inverse(Matrix.subtract(identity, scaled))
  val total = Matrix.mul(scaled, inverse)

  val impact = Matrix.rowsums(total)
  val receptivity = Matrix.colsums(total)
  val involvement = impact.zip(receptivity).map((a, b) =>
    math.abs(a) + math.abs(b)
  )
  val role = impact.zip(receptivity).map((a, b) =>
    math.abs(a) - math.abs(b)
  )

  WingsResult(
    matrix,
    scaled,
    total,
    impact,
    receptivity,
    involvement,
    role,
    Statistics.scoresToWeights(involvement)
  )
