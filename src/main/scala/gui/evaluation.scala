package org.expr.mcdm.gui

import org.expr.mcdm.*

/** One selected method with its ranking, or with the reason why it has none. */
case class Column(method: RankingMethod, result: Either[String, Ranking])

/*
Results of the selected methods for one problem. The overall order is the Copeland
aggregation of the ranks of the methods that could be computed.
 */
case class Evaluation(problem: MCDMProblem, columns: Vector[Column]):

  val computed: Vector[(RankingMethod, Ranking)] =
    columns.collect { case Column(m, Right(r)) => (m, r) }

  val overall: Option[Ranking] =
    if computed.isEmpty then None
    else
      val ranks = computed.map(_._2.ranks).toArray.transpose
      val c = copeland(ranks)
      Some(Ranking(c.scores, c.ranks))

  private val names = problem.alternatives

  private def firsts(r: Ranking): Vector[Int] =
    r.ranks.indices.filter(r.ranks(_) == 1.0).toVector

  private def separates(r: Ranking): Boolean = r.ranks.distinct.length > 1

  val winners: Vector[Int] = overall.fold(Vector.empty)(firsts)

  /** The result in one sentence. Parts marked true are names of alternatives. */
  def headline: Vector[(String, Boolean)] =
    val n = computed.length
    winners match
      case Vector() => Vector(("Select at least one method to see a ranking.", false))
      case Vector(w) =>
        val won = computed.count((_, r) => separates(r) && r.ranks(w) == 1.0)
        val rest =
          if n == 1 then s" comes first with ${computed.head._1.label}."
          else if won == n then s" comes first in all $n methods."
          else if won == 0 then " comes first overall, although no method puts it first."
          else s" comes first overall, and in $won of $n methods."
        Vector((names(w), true), (rest, false))
      case ws if ws.length == names.length =>
        Vector(("The selected methods do not separate the alternatives.", false))
      case ws =>
        val separators = Vector.fill(ws.length - 2)(", ") :+ " and "
        ws.map(i => (names(i), true)).zipAll(separators.map((_, false)), ("", false), ("", false))
          .flatMap((a, b) => Vector(a, b)).filter(_._1.nonEmpty) :+ (" share first place overall.", false)

  /** Alternatives from best to worst; tied alternatives are in the same group. */
  def order: Vector[Vector[String]] =
    overall.fold(Vector.empty) { r =>
      names.indices.toVector.groupBy(r.ranks(_)).toVector.sortBy(_._1).map(_._2.map(names(_)))
    }

  /** What the overall order hides: methods that disagree, do not decide or cannot be computed. */
  def notes: Vector[String] =
    val dissent =
      if winners.length != 1 || computed.length < 2 then Vector.empty
      else
        computed.filter((_, r) => separates(r) && r.ranks(winners.head) != 1.0)
          .groupBy((_, r) => firsts(r)).toVector.sortBy((ws, ms) => (-ms.length, ws.head))
          .map { (ws, ms) =>
            s"${Evaluation.list(ms.map(_._1.label))} ${if ms.length == 1 then "puts" else "put"} ${Evaluation.list(ws.map(names(_)))} first."
          }
    val undecided = computed.filterNot((_, r) => separates(r)).map(_._1.label)
    val ties =
      if undecided.isEmpty || names.length < 2 then Vector.empty
      else Vector(s"${Evaluation.list(undecided)} ${if undecided.length == 1 then "gives" else "give"} every alternative the same rank.")
    val failed = columns.collect { case Column(m, Left(reason)) => (m.label, reason) }
      .groupBy(_._2).toVector.sortBy(_._1)
      .map { (reason, ms) =>
        s"${Evaluation.list(ms.map(_._1))} ${if ms.length == 1 then "is" else "are"} left out: $reason."
      }
    dissent ++ ties ++ failed

  /** The table that is copied: methods that could be computed, then Copeland. */
  def table(scores: Boolean): (Array[String], Mat) =
    val all = computed.map((m, r) => (m.label, r)) ++ overall.map(("Copeland", _))
    (all.map(_._1).toArray, all.map((_, r) => if scores then r.scores else r.ranks).toArray.transpose)

object Evaluation:

  def of(problem: MCDMProblem, methods: Vector[RankingMethod]): Evaluation =
    val directions = parser.Parser.str2directions(problem.directions)
    Evaluation(problem, methods.map(m => Column(m, Methods.run(m, problem.data, problem.weights, directions))))

  def list(items: Vector[String]): String = items match
    case Vector() => ""
    case Vector(one) => one
    case _ => items.init.mkString(", ") + " and " + items.last
