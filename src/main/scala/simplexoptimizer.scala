package org.expr.mcdm

case class SimplexOptimizer(
    tolerance: Double = 1e-9,
    maxIterations: Int = 10000
) extends Optimizer:

  require(tolerance > 0.0, "tolerance must be positive")
  require(maxIterations > 0, "maxIterations must be positive")

  def solve(problem: LinearProgram): OptimizerResult =
    val variableCount = problem.objective.length
    require(variableCount > 0, "the objective must contain at least one variable")
    require(
      problem.constraints.forall(_.coefficients.length == variableCount),
      "constraint coefficients must match the objective"
    )

    val names = problem.variableNames.getOrElse(
      Array.tabulate(variableCount)(i => s"x${i + 1}")
    )
    require(names.length == variableCount,
      "variableNames must match the objective")

    val originalObjective = problem.objective.clone()
    val maximizeCoefficients = originalObjective.map(value =>
      if problem.objectiveType == OptimizationType.Maximize then value else -value
    )

    val coefficientMagnitude = (
      maximizeCoefficients.map(math.abs).toSeq ++
        problem.constraints.flatMap(c => c.coefficients.map(math.abs)).toSeq ++
        problem.constraints.map(c => math.abs(c.rhs)).toSeq
    ).maxOption.getOrElse(1.0)
    val bigM = math.max(1.0, coefficientMagnitude * 10.0)

    val prepared = problem.constraints.map { constraint =>
      var row = constraint.coefficients.clone()
      var rhs = constraint.rhs
      var direction = constraint.direction
      if rhs < -tolerance then
        row = row.map(-_)
        rhs = -rhs
        direction = direction match
          case ConstraintDirection.LessEqual => ConstraintDirection.GreaterEqual
          case ConstraintDirection.GreaterEqual => ConstraintDirection.LessEqual
          case ConstraintDirection.Equal => ConstraintDirection.Equal
      (row,rhs,direction)
    }

    var columnCount = variableCount
    val slackRows = Array.fill(prepared.length)(-1)
    val surplusRows = Array.fill(prepared.length)(-1)
    val artificialRows = Array.fill(prepared.length)(-1)

    prepared.indices.foreach { i =>
      prepared(i)._3 match
        case ConstraintDirection.LessEqual =>
          slackRows(i) = columnCount
          columnCount += 1
        case ConstraintDirection.GreaterEqual =>
          surplusRows(i) = columnCount
          columnCount += 1
          artificialRows(i) = columnCount
          columnCount += 1
        case ConstraintDirection.Equal =>
          artificialRows(i) = columnCount
          columnCount += 1
    }

    val tableau = Array.tabulate(prepared.length,columnCount)((i,j) =>
      if j < variableCount then prepared(i)._1(j)
      else 0.0
    )
    val rhs = prepared.map(_._2)
    val basic = Array.fill(prepared.length)(-1)
    val artificialIndices = scala.collection.mutable.ArrayBuffer[Int]()

    prepared.indices.foreach { i =>
      prepared(i)._3 match
        case ConstraintDirection.LessEqual =>
          val slack = slackRows(i)
          tableau(i)(slack) = 1.0
          basic(i) = slack
        case ConstraintDirection.GreaterEqual =>
          val surplus = surplusRows(i)
          val artificial = artificialRows(i)
          tableau(i)(surplus) = -1.0
          tableau(i)(artificial) = 1.0
          basic(i) = artificial
          artificialIndices += artificial
        case ConstraintDirection.Equal =>
          val artificial = artificialRows(i)
          tableau(i)(artificial) = 1.0
          basic(i) = artificial
          artificialIndices += artificial
    }

    val objectiveCoefficients = Array.fill(columnCount)(0.0)
    for j <- 0 until variableCount do
      objectiveCoefficients(j) = maximizeCoefficients(j)
    artificialIndices.foreach(index =>
      objectiveCoefficients(index) = -bigM
    )

    def objectiveValue(): Double =
      basic.zip(rhs).map((basicIndex,rowValue) =>
        objectiveCoefficients(basicIndex) * rowValue
      ).sum

    var iterations = 0
    while iterations < maxIterations do
      var entering = -1
      var enteringReducedCost = tolerance
      for j <- 0 until columnCount do
        val reducedCost =
          objectiveCoefficients(j) -
            basic.indices.map(i =>
              objectiveCoefficients(basic(i)) * tableau(i)(j)
            ).sum
        if reducedCost > enteringReducedCost then
          enteringReducedCost = reducedCost
          entering = j

      if entering < 0 then
        val artificialBasic = basic.zip(rhs).exists((index,value) =>
          artificialIndices.contains(index) && math.abs(value) > tolerance
        )
        if artificialBasic then
          return OptimizerResult(
            OptimizerStatus.Infeasible,
            objectiveValue(),
            Array.fill(variableCount)(0.0),
            names.zip(Array.fill(variableCount)(0.0)).toMap
          )

        val variables = Array.tabulate(variableCount)(j =>
          val row = basic.indexOf(j)
          if row >= 0 then math.max(rhs(row),0.0) else 0.0
        )
        val transformedObjective =
          if problem.objectiveType == OptimizationType.Maximize
            then objectiveValue()
          else -objectiveValue()
        return OptimizerResult(
          OptimizerStatus.Optimal,
          transformedObjective,
          variables,
          names.zip(variables).toMap
        )

      var leaving = -1
      var minimumRatio = Double.PositiveInfinity
      for i <- tableau.indices do
        val pivot = tableau(i)(entering)
        if pivot > tolerance then
          val ratio = rhs(i) / pivot
          if ratio >= -tolerance && ratio < minimumRatio then
            minimumRatio = ratio
            leaving = i

      if leaving < 0 then
        val variables = Array.fill(variableCount)(0.0)
        return OptimizerResult(
          OptimizerStatus.Unbounded,
          Double.NaN,
          variables,
          names.zip(variables).toMap
        )

      val pivot = tableau(leaving)(entering)
      for j <- 0 until columnCount do
        tableau(leaving)(j) /= pivot
      rhs(leaving) /= pivot

      for i <- tableau.indices if i != leaving do
        val factor = tableau(i)(entering)
        if math.abs(factor) > tolerance then
          for j <- 0 until columnCount do
            tableau(i)(j) -= factor * tableau(leaving)(j)
          rhs(i) -= factor * rhs(leaving)

      basic(leaving) = entering
      iterations += 1

    val variables = Array.tabulate(variableCount)(j =>
      val row = basic.indexOf(j)
      if row >= 0 then math.max(rhs(row),0.0) else 0.0
    )
    OptimizerResult(
      OptimizerStatus.Infeasible,
      objectiveValue(),
      variables,
      names.zip(variables).toMap
    )
