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
