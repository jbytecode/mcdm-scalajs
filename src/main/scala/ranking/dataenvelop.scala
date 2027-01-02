package org.expr.mcdm

case class DataEnvelopResult(
    efficiencies: Vec,
    references: Map[String,Vec],
    orderedCases: Array[String]
) extends MCDMResult

def dataenvelop(
    input: Mat,
    output: Vec,
    optimizer: Optimizer = SimplexOptimizer()
): DataEnvelopResult =
  require(input.nonEmpty && input.forall(_.nonEmpty),
    "the input matrix must not be empty")
  val (n, m) = Matrix.size(input)
  require(output.length == n,
    "output must have a value for each case")
  require(input.flatten.forall(value => value.isFinite && value >= 0.0),
    "input values must be nonnegative")
  require(output.forall(value => value.isFinite && value >= 0.0),
    "output values must be nonnegative")

  val efficiencies = Array.fill(n)(0.0)
  val references = scala.collection.mutable.Map[String,Vec]()
  val variableCount = n + 1
  val thetaIndex = n

  for target <- 0 until n do
    val objective = Array.fill(variableCount)(0.0)
    objective(thetaIndex) = 1.0
    val constraints = scala.collection.mutable.ArrayBuffer[LinearConstraint]()

    for j <- 0 until m do
      val coefficients = Array.fill(variableCount)(0.0)
      for i <- 0 until n do
        coefficients(i) = input(i)(j)
      coefficients(thetaIndex) = -input(target)(j)
      constraints += LinearConstraint(
        coefficients,
        0.0,
        ConstraintDirection.LessEqual
      )

    val outputCoefficients = Array.fill(variableCount)(0.0)
    for i <- 0 until n do
      outputCoefficients(i) = output(i)
    constraints += LinearConstraint(
      outputCoefficients,
      output(target),
      ConstraintDirection.GreaterEqual
    )

    val result = optimizer.solve(LinearProgram(
      objective,
      OptimizationType.Minimize,
      constraints.toArray,
      Some(Array.tabulate(n)(i => s"lambda$i") :+ "theta")
    ))

    efficiencies(target) =
      if result.status == OptimizerStatus.Optimal
        then result.variables(thetaIndex)
      else Double.NaN
    references(s"Case${target + 1}") =
      result.variables.take(n)

  val orderedCases = efficiencies.indices
    .sortBy(i => -efficiencies(i))
    .map(i => s"Case${i + 1}")
    .toArray

  DataEnvelopResult(
    efficiencies,
    references.toMap,
    orderedCases
  )
