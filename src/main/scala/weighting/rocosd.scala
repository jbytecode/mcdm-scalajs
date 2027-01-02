package org.expr.mcdm

case class RocosdResult(
    decisionMatrix: Mat,
    w: Vec,
    mdsdr: Double,
    mdccr: Double,
    mmsv: Double,
    isoptimal: Boolean
) extends MCDMResult

def rocosd(
    decmat: Mat,
    directions: Array[Direction],
    normalization: NormalizationFunction =
      Normalization.MaxMinRangeNormalization,
    constraints: Array[(Int,Int)] = Array.empty,
    milp: MixedIntegerOptimizer = MilpOptimizer(nodeLimit = 50),
    nodeLimit: Int = 10000
): RocosdResult =
  val (n, m) = Matrix.size(decmat)
  require(n > 0 && m > 0, "the decision matrix must not be empty")
  require(directions.length == m,
    "directions must match the number of criteria")
  require(constraints.forall((smaller,greater) =>
    1 <= smaller && smaller <= m && 1 <= greater && greater <= m),
    s"the indices of the constraints must be between 1 and $m")

  val normalized = normalization(decmat,Array.empty,directions) match
    case value => Matrix.zeroConstantColumns(value)

  val varying = (0 until m).filter(j =>
    Matrix.getcolat(normalized,j).exists(value =>
      math.abs(value) > 1e-10
    )
  ).toArray

  if varying.isEmpty then
    return RocosdResult(
      decmat,
      Array.fill(m)(1.0/m),
      0.0,0.0,1.0,true
    )

  val z = Array.tabulate(n,varying.length)((i,j) =>
    normalized(i)(varying(j))
  )
  val p = varying.length

  val sds = Array.tabulate(p)(j =>
    Statistics.std(Matrix.getcolat(z,j))
  )
  val sdsSum = sds.sum
  val sdratios =
    if sdsSum == 0.0 then Array.fill(p)(1.0/p)
    else sds.map(_ / sdsSum)

  val conflicts = Array.tabulate(p)(j =>
    (0 until p).map(k =>
      if k == j then 0.0
      else
        val correlation = Statistics.correlation(
          Matrix.getcolat(z,j),
          Matrix.getcolat(z,k)
        )
        1.0 - correlation
    ).sum
  )
  val conflictsMax = conflicts.max
  val conflictratios =
    if conflictsMax < 1e-10 then Array.fill(p)(1.0/p)
    else
      val conflictsSum = conflicts.sum
      if conflictsSum == 0.0 then Array.fill(p)(1.0/p)
      else conflicts.map(_ / conflictsSum)

  val mdsdrIndex = p
  val mdccrIndex = p + 1
  val mmsvIndex = p + 2

  val variables = scala.collection.mutable.ArrayBuffer[
    OptimizationVariable
  ]()
  (0 until p).foreach(j =>
    variables += OptimizationVariable(s"w$j",VariableKind.Continuous,
      Some(0.0),Some(1.0))
  )
  variables += OptimizationVariable("mdsdr",VariableKind.Continuous,
    Some(0.0),None)
  variables += OptimizationVariable("mdccr",VariableKind.Continuous,
    Some(0.0),None)
  variables += OptimizationVariable("mmsv",VariableKind.Continuous,
    Some(0.0),Some(1.0))

  val constraintsList = scala.collection.mutable.ArrayBuffer[
    LinearConstraint
  ]()
  val sumWeights = Array.fill(p+3)(0.0)
  for j <- 0 until p do sumWeights(j)=1.0
  constraintsList += LinearConstraint(
    sumWeights,1.0,ConstraintDirection.Equal
  )

  for j <- 0 until p do
    val toMdsdr = Array.fill(p+3)(0.0)
    toMdsdr(j)=1.0
    toMdsdr(mdsdrIndex) = -1.0
    constraintsList += LinearConstraint(
      toMdsdr,sdratios(j),ConstraintDirection.LessEqual
    )
    val reverseMdsdr = Array.fill(p+3)(0.0)
    reverseMdsdr(j)=1.0
    reverseMdsdr(mdsdrIndex)=1.0
    constraintsList += LinearConstraint(
      reverseMdsdr,sdratios(j),ConstraintDirection.GreaterEqual
    )

    val toMdccr = Array.fill(p+3)(0.0)
    toMdccr(j)=1.0
    toMdccr(mdccrIndex) = -1.0
    constraintsList += LinearConstraint(
      toMdccr,conflictratios(j),ConstraintDirection.LessEqual
    )
    val reverseMdccr = Array.fill(p+3)(0.0)
    reverseMdccr(j)=1.0
    reverseMdccr(mdccrIndex)=1.0
    constraintsList += LinearConstraint(
      reverseMdccr,conflictratios(j),ConstraintDirection.GreaterEqual
    )

  val position = varying.indices.toArray
  val varyingPosition = varying.zipWithIndex.map((original,positionIndex) =>
    (original,positionIndex)
  ).toMap
  constraints.foreach((smaller,greater) =>
    if varyingPosition.contains(smaller-1) then
      val smallIndex = varyingPosition(smaller-1)
      val coefficients = Array.fill(p+3)(0.0)
      coefficients(smallIndex)=1.0
      if varyingPosition.contains(greater-1) then
        coefficients(varyingPosition(greater-1)) = -1.0
      constraintsList += LinearConstraint(
        coefficients,
        0.0,
        ConstraintDirection.LessEqual
      )
  )

  for i <- 0 until n do
    for k <- (i+1) until n do
      val d = Array.tabulate(p)(j =>
        z(i)(j)-z(k)(j)
      )
      val dMax = d.map(math.abs).max
      if dMax > 1e-10 then
        val normalizedD = d.map(_ / dMax)
        val isbetterIndex = variables.length
        variables += OptimizationVariable(
          s"isbetter_${i}_$k",
          VariableKind.Binary,
          Some(0.0),
          Some(1.0)
        )
        for sign <- Seq(1.0,-1.0) do
          val isBetter = isbetterIndex
          val inactive =
            if sign > 0.0 then 1.0 else 0.0
          val coefficients = Array.fill(p+3+variables.length-p-3)(0.0)
          val finalCount = variables.length
          val row = Array.fill(finalCount)(0.0)
          for j <- 0 until p do row(j)=sign*normalizedD(j)
          val rightIndex = isBetter
          row(rightIndex) =
            if sign > 0.0 then 1.0 else 1.0
          val rhs =
            if sign > 0.0 then -1.0 else 0.0
          constraintsList += LinearConstraint(
            row,rhs,ConstraintDirection.GreaterEqual
          )

          for j <- 0 until p do
            val e = sign*normalizedD(j)
            if e < -1e-10 then
              val stabilityCoefficients = Array.fill(finalCount)(0.0)
              for l <- 0 until p do
                stabilityCoefficients(l)=sign*normalizedD(l)
              stabilityCoefficients(mmsvIndex) = -e
              if sign > 0.0 then
                stabilityCoefficients(isBetter)=2.0
                constraintsList += LinearConstraint(
                  stabilityCoefficients,-2.0,ConstraintDirection.GreaterEqual
                )
              else
                stabilityCoefficients(isBetter)=2.0
                constraintsList += LinearConstraint(
                  stabilityCoefficients,0.0,ConstraintDirection.GreaterEqual
                )
            else if e > 1e-10 then
              val stableIndex = variables.length
              variables += OptimizationVariable(
                s"isstable_${i}_${k}_${j}_${sign}",
                VariableKind.Binary,
                Some(0.0),
                Some(1.0)
              )
              val finalCountStable = variables.length
              val c1 = Array.fill(finalCountStable)(0.0)
              for l <- 0 until p do c1(l)=sign*normalizedD(l)
              c1(mmsvIndex) = -e
              c1(isBetter)=if sign>0.0 then 2.0 else 2.0
              c1(stableIndex)=2.0
              val rhs1=if sign>0.0 then -2.0 else 0.0
              constraintsList += LinearConstraint(
                c1,rhs1,ConstraintDirection.GreaterEqual
              )
              val c2=Array.fill(finalCountStable)(0.0)
              for l <- 0 until p do c2(l)=sign*normalizedD(l)
              c2(j) -= e
              c2(isBetter)=if sign>0.0 then 2.0 else 2.0
              c2(stableIndex)=if sign>0.0 then -2.0 else -2.0
              val rhs2=if sign>0.0 then -4.0 else -2.0
              constraintsList += LinearConstraint(
                c2,rhs2,ConstraintDirection.GreaterEqual
              )

  val finalVariableCount = variables.length
  val objective = Array.fill(finalVariableCount)(0.0)
  objective(mdsdrIndex)=1.0
  objective(mdccrIndex)=1.0
  objective(mmsvIndex) = -1.0

  // Rebuild variable coefficients to match final variable count.
  val sizedConstraints = constraintsList.map { constraint =>
    val coefficients=Array.fill(finalVariableCount)(0.0)
    for j <- 0 until math.min(constraint.coefficients.length,finalVariableCount) do
      coefficients(j)=constraint.coefficients(j)
    LinearConstraint(coefficients,constraint.rhs,constraint.direction)
  }.toArray

  val milpResult = milp.solve(MixedIntegerLinearProgram(
    objective,
    OptimizationType.Minimize,
    sizedConstraints,
    variables.toArray
  ))

  val weights = Array.fill(m)(0.0)
  if milpResult.status == OptimizerStatus.Optimal ||
    milpResult.status == OptimizerStatus.NodeLimit then
    for j <- 0 until p do
      weights(varying(j))=
        if j < milpResult.variables.length
          then math.max(milpResult.variables(j),0.0)
        else 0.0
    val sumWeights = weights.sum
    if sumWeights != 0.0 then
      for j <- varying.indices do
        weights(varying(j)) /= sumWeights

  val isoptimal = milpResult.status == OptimizerStatus.Optimal
  RocosdResult(
    decmat,
    weights,
    if mdsdrIndex < milpResult.variables.length
      then milpResult.variables(mdsdrIndex) else 0.0,
    if mdccrIndex < milpResult.variables.length
      then milpResult.variables(mdccrIndex) else 0.0,
    if mmsvIndex < milpResult.variables.length
      then milpResult.variables(mmsvIndex) else 0.0,
    isoptimal
  )
