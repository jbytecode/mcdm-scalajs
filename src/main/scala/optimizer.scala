package org.expr.mcdm

enum OptimizationType:
  case Minimize, Maximize

enum ConstraintDirection:
  case LessEqual, GreaterEqual, Equal

case class LinearConstraint(
    coefficients: Vec,
    rhs: Double,
    direction: ConstraintDirection
)

case class LinearProgram(
    objective: Vec,
    objectiveType: OptimizationType,
    constraints: Array[LinearConstraint],
    variableNames: Option[Array[String]] = None
)

enum OptimizerStatus:
  case Optimal, Infeasible, Unbounded, NodeLimit

case class OptimizerResult(
    status: OptimizerStatus,
    objectiveValue: Double,
    variables: Vec,
    namedVariables: Map[String, Double]
)

trait Optimizer:
  def solve(problem: LinearProgram): OptimizerResult

enum VariableKind:
  case Continuous
  case Integer
  case Binary

case class OptimizationVariable(
    name: String,
    kind: VariableKind,
    lower: Option[Double] = None,
    upper: Option[Double] = None
)

case class MixedIntegerLinearProgram(
    objective: Vec,
    objectiveType: OptimizationType,
    constraints: Array[LinearConstraint],
    variables: Array[OptimizationVariable]
) {
  require(objective.length == variables.length,
    "objective must have one coefficient for each variable")
  require(
    variables.map(_.name).distinct.length == variables.length,
    "variable names must be unique"
  )
}

trait MixedIntegerOptimizer:
  def solve(problem: MixedIntegerLinearProgram): OptimizerResult

enum NonlinearConstraintType:
  case LessEqual
  case GreaterEqual
  case Equal

case class NonlinearConstraint(
    kind: NonlinearConstraintType,
    rhs: Double,
    value: Array[Double] => Double
)

case class NonlinearProblem(
    objective: Array[Double] => Double,
    objectiveType: OptimizationType,
    variableNames: Array[String],
    lowerBounds: Array[Double],
    upperBounds: Array[Double],
    initialPoint: Array[Double],
    constraints: Array[NonlinearConstraint] = Array.empty,
    gradient: Option[Array[Double] => Array[Double]] = None
):
  require(variableNames.length == lowerBounds.length,
    "variableNames must match lowerBounds")
  require(lowerBounds.length == upperBounds.length,
    "lowerBounds must match upperBounds")
  require(initialPoint.length == lowerBounds.length,
    "initialPoint must match bounds")
  require(
    lowerBounds.zip(upperBounds).forall((lower,upper) => lower <= upper),
    "lower bounds must not exceed upper bounds"
  )
  require(
    initialPoint.zip(lowerBounds.zip(upperBounds)).forall {
      case (value,(lower,upper)) => value >= lower && value <= upper
    },
    "initialPoint must be within bounds"
  )

trait NonlinearOptimizer:
  def solve(problem: NonlinearProblem): OptimizerResult
