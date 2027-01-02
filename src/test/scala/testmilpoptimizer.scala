import munit.Assertions as A
import org.expr.mcdm.*

class TestMilpOptimizer extends munit.FunSuite:
  test("MILP binary knapsack"):
    val program = MixedIntegerLinearProgram(
      objective = Array(5.0,6.0),
      objectiveType = OptimizationType.Maximize,
      constraints = Array(
        LinearConstraint(Array(3.0,4.0),8.0,ConstraintDirection.LessEqual)
      ),
      variables = Array(
        OptimizationVariable("x",VariableKind.Binary),
        OptimizationVariable("y",VariableKind.Binary)
      )
    )
    val result = MilpOptimizer().solve(program)
    A.assertEquals(result.status,OptimizerStatus.Optimal)
    A.assert(Math.abs(result.objectiveValue-11.0) < 1e-6)
    A.assert(Math.abs(result.variables.sum-2.0) < 1e-6)

  test("MILP integer variables"):
    val program = MixedIntegerLinearProgram(
      objective = Array(2.0,3.0),
      objectiveType = OptimizationType.Maximize,
      constraints = Array(
        LinearConstraint(Array(1.0,2.0),3.5,ConstraintDirection.LessEqual)
      ),
      variables = Array(
        OptimizationVariable("x",VariableKind.Integer,Some(0.0),Some(10.0)),
        OptimizationVariable("y",VariableKind.Integer,Some(0.0),Some(10.0))
      )
    )
    val result = MilpOptimizer().solve(program)
    A.assertEquals(result.status,OptimizerStatus.Optimal)
    A.assert(Math.abs(result.objectiveValue-6.0) < 1e-6)

  test("MILP infeasible"):
    val program = MixedIntegerLinearProgram(
      objective = Array(1.0),
      objectiveType = OptimizationType.Maximize,
      constraints = Array(
        LinearConstraint(Array(1.0),2.0,ConstraintDirection.GreaterEqual)
      ),
      variables = Array(
        OptimizationVariable("x",VariableKind.Binary)
      )
    )
    val result = MilpOptimizer().solve(program)
    A.assertEquals(result.status,OptimizerStatus.Infeasible)

  test("MILP node limit status"):
    val program = MixedIntegerLinearProgram(
      objective = Array(1.0),
      objectiveType = OptimizationType.Maximize,
      constraints = Array.empty,
      variables = Array(
        OptimizationVariable("x",VariableKind.Binary)
      )
    )
    val result = MilpOptimizer(nodeLimit = 1).solve(program)
    A.assert(
      result.status == OptimizerStatus.Optimal ||
      result.status == OptimizerStatus.NodeLimit
    )
