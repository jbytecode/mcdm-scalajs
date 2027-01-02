package org.expr.mcdm

case class ProjectedGradientOptimizer(
    tolerance: Double = 1e-7,
    maxIterations: Int = 5000,
    finiteDifferenceStep: Double = 1e-7,
    maxLineSearchIterations: Int = 40
) extends NonlinearOptimizer:

  require(tolerance > 0.0, "tolerance must be positive")
  require(maxIterations > 0, "maxIterations must be positive")
  require(finiteDifferenceStep > 0.0, "finiteDifferenceStep must be positive")
  require(maxLineSearchIterations > 0, "maxLineSearchIterations must be positive")

  private def project(
      point: Array[Double],
      problem: NonlinearProblem
  ): Array[Double] =
    point.zip(problem.lowerBounds.zip(problem.upperBounds)).map {
      case (value,(lower,upper)) =>
        math.max(lower,math.min(upper,value))
    }

  private def finiteDifferenceGradient(
      point: Array[Double],
      problem: NonlinearProblem
  ): Array[Double] =
    val gradient = Array.fill(point.length)(0.0)
    for i <- point.indices do
      val step =
        if point(i).isFinite
          then math.max(finiteDifferenceStep,math.abs(point(i))*finiteDifferenceStep)
        else finiteDifferenceStep
      val plus = point.clone()
      plus(i) += step
      val plusProjected = project(plus,problem)
      val minus = point.clone()
      minus(i) -= step
      val minusProjected = project(minus,problem)
      val effectiveStep = plusProjected(i)-minusProjected(i)
      if math.abs(effectiveStep) > tolerance then
        gradient(i) =
          (penaltyValue(plusProjected,problem)-penaltyValue(minusProjected,problem))/effectiveStep
    gradient

  private def constraintViolation(
      point: Array[Double],
      constraint: NonlinearConstraint
  ): Double =
    val value = constraint.value(point)
    constraint.kind match
      case NonlinearConstraintType.Equal =>
        math.abs(value-constraint.rhs)
      case NonlinearConstraintType.LessEqual =>
        math.max(0.0,value-constraint.rhs)
      case NonlinearConstraintType.GreaterEqual =>
        math.max(0.0,constraint.rhs-value)

  private def objectiveValue(
      point: Array[Double],
      problem: NonlinearProblem
  ): Double =
    val objective = problem.objective(point)
    if problem.objectiveType == OptimizationType.Maximize
      then -objective
    else objective

  private def penaltyValue(
      point: Array[Double],
      problem: NonlinearProblem
  ): Double =
    val violations = problem.constraints.map(c =>
      constraintViolation(point,c)
    )
    val violation = violations.map(v => v*v).sum
    objectiveValue(point,problem) + 1e6*violation

  private def norm(point: Array[Double]): Double =
    math.sqrt(point.map(x => x*x).sum)

  def solve(problem: NonlinearProblem): OptimizerResult =
    var point = project(problem.initialPoint.clone(),problem)
    var objective = penaltyValue(point,problem)

    var iterations = 0
    var converged = false

    while iterations < maxIterations && !converged do
      val gradient =
        problem.gradient match
          case Some(custom) => custom(point)
          case None => finiteDifferenceGradient(point,problem)

      val projectedPoint = project(
        point.zip(gradient).map((value,slope) => value-tolerance*slope),
        problem
      )
      val projectedGradient = projectedPoint.zip(point).map((next,old) =>
        next-old
      )

      val direction = gradient.map(-_)
      val directionalDerivative =
        gradient.zip(direction).map((g,d) => g*d).sum

      if norm(projectedGradient) <= tolerance &&
        math.abs(directionalDerivative) <= tolerance
      then
        converged = true
      else
        var step = 1.0
        var accepted = false
        var lineSearchIterations = 0
        var candidate = point
        var candidateValue = objective

        while lineSearchIterations < maxLineSearchIterations && !accepted do
          candidate = project(
            point.zip(direction).map((value,slope) => value+step*slope),
            problem
          )
          candidateValue = penaltyValue(candidate,problem)
          val sufficientDecrease =
            candidateValue <= objective + 1e-4*step*directionalDerivative
          if sufficientDecrease then accepted=true
          else
            step *= 0.5
            lineSearchIterations += 1

        if accepted then
          point = candidate
          objective = candidateValue
        else
          converged = true

      iterations += 1

    val violation = problem.constraints.map(c =>
      constraintViolation(point,c)
    ).maxOption.getOrElse(0.0)
    val rawObjective = problem.objective(point)
    val status =
      if violation <= tolerance then
        OptimizerStatus.Optimal
      else OptimizerStatus.Infeasible

    OptimizerResult(
      status,
      if problem.objectiveType == OptimizationType.Maximize
        then rawObjective
      else rawObjective,
      point,
      problem.variableNames.zip(point).toMap
    )
