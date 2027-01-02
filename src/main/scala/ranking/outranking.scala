package org.expr.mcdm

object Outranking:
  val tolerance = 1e-10

  def benefitMatrix(decmat: Mat, directions: Array[Direction]): Mat =
    require(directions.length == decmat.head.length,
      "directions must match the number of criteria")
    Array.tabulate(decmat.length, decmat.head.length)((i, j) =>
      if directions(j) == Direction.Maximize then decmat(i)(j)
      else -decmat(i)(j)
    )

  def concordance(benefits: Mat, weights: Vec): Mat =
    val n = benefits.length
    val m = benefits.head.length
    require(weights.length == m, "weights must match the number of criteria")
    val normalized = Statistics.scoresToWeights(weights)
    Array.tabulate(n, n)((i, j) =>
      (0 until m).map(k =>
        if benefits(i)(k) >= benefits(j)(k) then normalized(k) else 0.0
      ).sum
    )

  def criterionScales(benefits: Mat, scales: Option[Vec]): Vec =
    val m = benefits.head.length
    scales match
      case None =>
        Array.tabulate(m)(j =>
          val column = Matrix.getcolat(benefits, j)
          val range = column.max - column.min
          if range == 0.0 then 1.0 else range
        )
      case Some(values) =>
        require(values.length == m, "scales must have an element for each criterion")
        require(values.forall(_ > 0.0), "scales must be positive")
        values

  def discordance(benefits: Mat, scales: Vec): Mat =
    val n = benefits.length
    val m = benefits.head.length
    Array.tabulate(n, n)((i, j) =>
      (0 until m).map(k =>
        math.max((benefits(j)(k) - benefits(i)(k)) / scales(k), 0.0)
      ).max
    )

  def closure(graph: Array[Array[Boolean]]): Array[Array[Boolean]] =
    val reach = graph.map(_.clone)
    val n = reach.length
    for k <- 0 until n do
      for i <- 0 until n do
        for j <- 0 until n do
          reach(i)(j) ||= reach(i)(k) && reach(k)(j)
    reach

  def circuitGroups(graph: Array[Array[Boolean]]): Array[Array[Int]] =
    val reach = closure(graph)
    val n = reach.length
    val groups = for i <- 0 until n yield
      (0 until n).filter(j =>
        i == j || reach(i)(j) && reach(j)(i)
      ).toArray
    groups.distinct.map(_.sortWith(_ < _)).toArray

  def undominated(graph: Array[Array[Boolean]],
      nodes: Array[Int]): Array[Int] =
    val n = nodes.length
    val subgraph = Array.tabulate(n, n)((i, j) =>
      graph(nodes(i))(nodes(j))
    )
    val reach = closure(subgraph)
    (0 until n).filter(i =>
      (0 until n).forall(j =>
        !reach(j)(i) || reach(i)(j)
      )
    ).map(i => nodes(i)).toArray

  def classRanks(classes: Array[Array[Int]], n: Int): Array[Int] =
    val ranks = Array.fill(n)(0)
    var position = 1
    classes.foreach(classNodes =>
      classNodes.foreach(node => ranks(node) = position)
      position += classNodes.length
    )
    ranks

  def intersection(ranks1: VecInt, ranks2: VecInt): Array[Array[Symbol]] =
    val n = ranks1.length
    def sign(x: Int): Int = if x > 0 then 1 else if x < 0 then -1 else 0
    Array.tabulate(n, n)((i, j) =>
      val d1 = sign(ranks1(j) - ranks1(i))
      val d2 = sign(ranks2(j) - ranks2(i))
      if d1 * d2 < 0 then Symbol("R")
      else if d1 + d2 > 0 then Symbol("P")
      else if d1 + d2 < 0 then Symbol("N")
      else Symbol("I")
    )
