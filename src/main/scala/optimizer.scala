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
  case Optimal, Infeasible, Unbounded

case class OptimizerResult(
    status: OptimizerStatus,
    objectiveValue: Double,
    variables: Vec,
    namedVariables: Map[String, Double]
)

trait Optimizer:
  def solve(problem: LinearProgram): OptimizerResult
