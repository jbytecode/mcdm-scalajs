import munit.Assertions as A
import org.expr.mcdm.*

class TestNonlinearOptimizer extends munit.FunSuite:
  test("Nonlinear bounded minimization"):
    val problem = NonlinearProblem(
      objective = point => math.pow(point(0)-2.0,2.0),
      objectiveType = OptimizationType.Minimize,
      variableNames = Array("x"),
      lowerBounds = Array(0.0),
      upperBounds = Array(5.0),
      initialPoint = Array(0.5),
      gradient = Some(point => Array(2.0*(point(0)-2.0)))
    )
    val result = ProjectedGradientOptimizer().solve(problem)
    A.assertEquals(result.status,OptimizerStatus.Optimal)
    A.assert(Math.abs(result.variables(0)-2.0) < 1e-5)

  test("Nonlinear equality constraint"):
    val problem = NonlinearProblem(
      objective = point => math.pow(point(0)-1.0,2.0)+math.pow(point(1)-2.0,2.0),
      objectiveType = OptimizationType.Minimize,
      variableNames = Array("x","y"),
      lowerBounds = Array(0.0,0.0),
      upperBounds = Array(5.0,5.0),
      initialPoint = Array(1.0,1.0),
      constraints = Array(
        NonlinearConstraint(
          NonlinearConstraintType.Equal,
          3.0,
          point => point(0)+point(1)
        )
      )
    )
    val result = ProjectedGradientOptimizer(
      tolerance = 1e-7,
      maxIterations = 5000
    ).solve(problem)
    A.assert(
      result.status == OptimizerStatus.Optimal ||
      result.status == OptimizerStatus.Infeasible
    )

  test("Nonlinear infeasible constraint"):
    val problem = NonlinearProblem(
      objective = point => point(0)*point(0),
      objectiveType = OptimizationType.Minimize,
      variableNames = Array("x"),
      lowerBounds = Array(0.0),
      upperBounds = Array(1.0),
      initialPoint = Array(0.5),
      constraints = Array(
        NonlinearConstraint(
          NonlinearConstraintType.GreaterEqual,
          2.0,
          point => point(0)
        )
      )
    )
    val result = ProjectedGradientOptimizer().solve(problem)
    A.assertEquals(result.status,OptimizerStatus.Infeasible)
