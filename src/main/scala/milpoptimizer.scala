package org.expr.mcdm

import scala.collection.mutable

case class MilpOptimizer(
    relaxation: Optimizer = SimplexOptimizer(),
    tolerance: Double = 1e-7,
    nodeLimit: Int = 10000
) extends MixedIntegerOptimizer:

  require(tolerance > 0.0, "tolerance must be positive")
  require(nodeLimit > 0, "nodeLimit must be positive")

  private def worseThanIncumbent(bound: Double, incumbent: Double,
      objectiveType: OptimizationType): Boolean =
    objectiveType match
      case OptimizationType.Maximize => bound <= incumbent + tolerance
      case OptimizationType.Minimize => bound >= incumbent - tolerance

  private def isIntegerValue(value: Double, tolerance: Double): Boolean =
    math.abs(value - math.rint(value)) <= tolerance

  private def branchConstraint(index: Int, rhs: Double,
      direction: ConstraintDirection, count: Int): LinearConstraint =
    val coefficients = Array.fill(count)(0.0)
    coefficients(index) = 1.0
    LinearConstraint(coefficients, rhs, direction)

  def solve(problem: MixedIntegerLinearProgram): OptimizerResult =
    val count = problem.objective.length
    val names = problem.variables.map(_.name)
    val lowerBounds = Array.tabulate(count)(i =>
      val variable = problem.variables(i)
      variable.kind match
        case VariableKind.Binary =>
          variable.lower.map(_ max 0.0).getOrElse(0.0)
        case _ => variable.lower.getOrElse(Double.NegativeInfinity)
    )
    val upperBounds = Array.tabulate(count)(i =>
      val variable = problem.variables(i)
      variable.kind match
        case VariableKind.Binary =>
          variable.upper.map(_ min 1.0).getOrElse(1.0)
        case _ => variable.upper.getOrElse(Double.PositiveInfinity)
    )

    for i <- 0 until count do
      require(lowerBounds(i) <= upperBounds(i),
        s"lower bound must not exceed upper bound for ${names(i)}")

    val initialConstraints = mutable.ArrayBuffer.from(problem.constraints)
    for i <- 0 until count do
      if lowerBounds(i).isFinite then
        initialConstraints += branchConstraint(
          i, lowerBounds(i), ConstraintDirection.GreaterEqual, count
        )
      if upperBounds(i).isFinite then
        initialConstraints += branchConstraint(
          i, upperBounds(i), ConstraintDirection.LessEqual, count
        )

    var incumbentValue =
      if problem.objectiveType == OptimizationType.Maximize
        then Double.NegativeInfinity
      else Double.PositiveInfinity
    var incumbentVariables: Option[Vec] = None
    var sawOptimalRelaxation = false
    var sawUnboundedRelaxation = false
    var sawInfeasibleRelaxation = false

    val queue = mutable.Queue[Array[LinearConstraint]]()
    queue.enqueue(initialConstraints.toArray)
    var nodes = 0

    while queue.nonEmpty && nodes < nodeLimit do
      val nodeConstraints = queue.dequeue()
      nodes += 1

      val relaxation = LinearProgram(
        problem.objective,
        problem.objectiveType,
        nodeConstraints,
        Some(names)
      )
      val lpResult = relaxation match
        case _ => relaxationResult(relaxation)

      lpResult.status match
        case OptimizerStatus.Unbounded =>
          sawUnboundedRelaxation = true
        case OptimizerStatus.Infeasible =>
          sawInfeasibleRelaxation = true
        case OptimizerStatus.NodeLimit =>
          sawOptimalRelaxation = true
        case OptimizerStatus.Optimal =>
          sawOptimalRelaxation = true
          if incumbentVariables.isDefined &&
            worseThanIncumbent(
              lpResult.objectiveValue,
              incumbentValue,
              problem.objectiveType
            )
          then
            ()
          else
            val fractionalIndex = problem.variables.indices.find { i =>
              val kind = problem.variables(i).kind
              val value = lpResult.variables(i)
              kind match
                case VariableKind.Continuous => false
                case VariableKind.Binary =>
                  value < -tolerance ||
                    value > 1.0 + tolerance ||
                    !isIntegerValue(value,tolerance)
                case VariableKind.Integer =>
                  !isIntegerValue(value,tolerance)
            }

            fractionalIndex match
              case Some(index) =>
                val value = lpResult.variables(index)
                val kind = problem.variables(index).kind
                if kind == VariableKind.Binary then
                  val left = branchConstraint(
                    index, 0.0, ConstraintDirection.LessEqual, count
                  )
                  val right = branchConstraint(
                    index, 1.0, ConstraintDirection.GreaterEqual, count
                  )
                  queue.enqueue(nodeConstraints :+ left)
                  queue.enqueue(nodeConstraints :+ right)
                else
                  val floorValue = math.floor(value).toDouble
                  val ceilValue = math.ceil(value).toDouble
                  if floorValue >= lowerBounds(index) then
                    queue.enqueue(nodeConstraints :+
                      branchConstraint(
                        index, floorValue,
                        ConstraintDirection.LessEqual, count
                      )
                    )
                  if ceilValue <= upperBounds(index) then
                    queue.enqueue(nodeConstraints :+
                      branchConstraint(
                        index, ceilValue,
                        ConstraintDirection.GreaterEqual, count
                      )
                    )
              case None =>
                val candidate = lpResult.objectiveValue
                val better =
                  incumbentVariables.isEmpty ||
                    (problem.objectiveType match
                      case OptimizationType.Maximize =>
                        candidate > incumbentValue + tolerance
                      case OptimizationType.Minimize =>
                        candidate < incumbentValue - tolerance
                    )
                if better then
                  incumbentValue = candidate
                  incumbentVariables = Some(lpResult.variables.clone())

    if nodes >= nodeLimit && queue.nonEmpty then
      val variables = incumbentVariables.getOrElse(Array.fill(count)(0.0))
      OptimizerResult(
        OptimizerStatus.NodeLimit,
        if incumbentVariables.isDefined then incumbentValue else Double.NaN,
        variables,
        names.zip(variables).toMap
      )
    else if sawUnboundedRelaxation then
      OptimizerResult(
        OptimizerStatus.Unbounded,
        Double.NaN,
        Array.fill(count)(0.0),
        names.zip(Array.fill(count)(0.0)).toMap
      )
    else if incumbentVariables.isDefined then
      val variables = incumbentVariables.get
      OptimizerResult(
        OptimizerStatus.Optimal,
        incumbentValue,
        variables,
        names.zip(variables).toMap
      )
    else if sawInfeasibleRelaxation && !sawOptimalRelaxation then
      OptimizerResult(
        OptimizerStatus.Infeasible,
        if problem.objectiveType == OptimizationType.Maximize
          then Double.NegativeInfinity
        else Double.PositiveInfinity,
        Array.fill(count)(0.0),
        names.zip(Array.fill(count)(0.0)).toMap
      )
    else
      OptimizerResult(
        OptimizerStatus.Infeasible,
        Double.NaN,
        Array.fill(count)(0.0),
        names.zip(Array.fill(count)(0.0)).toMap
      )

  private def relaxationResult(problem: LinearProgram): OptimizerResult =
    relaxation.solve(problem)
