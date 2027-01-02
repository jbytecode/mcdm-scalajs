import munit.Assertions as A
import org.expr.mcdm.*

class TestSimplexOptimizer extends munit.FunSuite:
  test("Simplex maximization"):
    val program = LinearProgram(
      objective = Array(2.0,3.0),
      objectiveType = OptimizationType.Maximize,
      constraints = Array(
        LinearConstraint(Array(1.0,2.0),100.0,ConstraintDirection.LessEqual),
        LinearConstraint(Array(2.0,1.0),150.0,ConstraintDirection.LessEqual)
      ),
      variableNames = Some(Array("x","y"))
    )
    val result = SimplexOptimizer().solve(program)
    A.assertEquals(result.status,OptimizerStatus.Optimal)
    A.assert(Math.abs(result.objectiveValue-183.3333333333) < 1e-6)
    A.assert(Math.abs(result.variables(0)-66.6666666667) < 1e-6)
    A.assert(Math.abs(result.variables(1)-16.6666666667) < 1e-6)
    A.assertEquals(result.namedVariables("x"),result.variables(0))

  test("Simplex minimization"):
    val program = LinearProgram(
      objective = Array(3.0,4.0),
      objectiveType = OptimizationType.Minimize,
      constraints = Array(
        LinearConstraint(Array(1.0,1.0),4.0,ConstraintDirection.GreaterEqual)
      )
    )
    val result = SimplexOptimizer().solve(program)
    A.assertEquals(result.status,OptimizerStatus.Optimal)
    A.assert(Math.abs(result.objectiveValue-12.0) < 1e-6)

  test("Simplex equality"):
    val program = LinearProgram(
      objective = Array(1.0,1.0),
      objectiveType = OptimizationType.Maximize,
      constraints = Array(
        LinearConstraint(Array(1.0,1.0),2.0,ConstraintDirection.Equal)
      )
    )
    val result = SimplexOptimizer().solve(program)
    A.assertEquals(result.status,OptimizerStatus.Optimal)
    A.assert(Math.abs(result.objectiveValue-2.0) < 1e-6)

  test("Simplex infeasible"):
    val program = LinearProgram(
      objective = Array(1.0),
      objectiveType = OptimizationType.Maximize,
      constraints = Array(
        LinearConstraint(Array(1.0),1.0,ConstraintDirection.LessEqual),
        LinearConstraint(Array(1.0),-2.0,ConstraintDirection.LessEqual)
      )
    )
    val result = SimplexOptimizer().solve(program)
    A.assertEquals(result.status,OptimizerStatus.Infeasible)

  test("Simplex unbounded"):
    val program = LinearProgram(
      objective = Array(1.0),
      objectiveType = OptimizationType.Maximize,
      constraints = Array.empty
    )
    val result = SimplexOptimizer().solve(program)
    A.assertEquals(result.status,OptimizerStatus.Unbounded)
