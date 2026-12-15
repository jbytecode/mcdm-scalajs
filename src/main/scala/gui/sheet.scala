package org.expr.mcdm.gui

import org.expr.mcdm.{Direction, MCDMProblem}
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.parser.Parser

/*
The decision matrix as it is typed on the page. Cells and custom weights are kept as
text, so that a half-typed number is never lost or changed. Every edit returns a new
sheet. This file does not touch the browser and is covered by unit tests.
 */
case class Sheet(
    alternatives: Vector[String],
    criteria: Vector[String],
    cells: Vector[Vector[String]],
    directions: Vector[Direction],
    weighting: String,
    customWeights: Vector[String]
):

  def alternativeName(i: Int): String =
    if alternatives(i).trim.isEmpty then s"Alternative ${i + 1}" else alternatives(i).trim

  def criterionName(j: Int): String =
    if criteria(j).trim.isEmpty then s"Criterion ${j + 1}" else criteria(j).trim

  def withCell(i: Int, j: Int, text: String): Sheet =
    copy(cells = cells.updated(i, cells(i).updated(j, text)))

  def toggleDirection(j: Int): Sheet =
    copy(directions = directions.updated(j, if directions(j) == Maximize then Minimize else Maximize))

  /** Typing a weight turns the shown weights into custom weights. */
  def withWeight(j: Int, text: String, shown: Vector[String]): Sheet =
    copy(weighting = Sheet.Custom, customWeights = shown.updated(j, text))

  def addAlternative(): Sheet =
    copy(
      alternatives = alternatives :+ Sheet.freshName("A", alternatives),
      cells = cells :+ Vector.fill(criteria.length)("")
    )

  def addCriterion(): Sheet =
    copy(
      criteria = criteria :+ Sheet.freshName("C", criteria),
      cells = cells.map(_ :+ ""),
      directions = directions :+ Maximize,
      customWeights = if weighting == Sheet.Custom then customWeights :+ "" else customWeights
    )

  def removeAlternative(i: Int): Sheet =
    copy(alternatives = alternatives.patch(i, Nil, 1), cells = cells.patch(i, Nil, 1))

  def removeCriterion(j: Int): Sheet =
    copy(
      criteria = criteria.patch(j, Nil, 1),
      cells = cells.map(_.patch(j, Nil, 1)),
      directions = directions.patch(j, Nil, 1),
      customWeights = if weighting == Sheet.Custom then customWeights.patch(j, Nil, 1) else customWeights
    )

  /** Writes a block of cells with its top left corner at (i, j); the sheet grows when needed. */
  def pasteBlock(i: Int, j: Int, block: Vector[Vector[String]]): Sheet =
    val rows = i + block.length
    val columns = j + block.map(_.length).max
    val widened = Iterator.iterate(this)(_.addCriterion()).dropWhile(_.criteria.length < columns).next()
    val grown = Iterator.iterate(widened)(_.addAlternative()).dropWhile(_.alternatives.length < rows).next()
    val edits = for (row, di) <- block.zipWithIndex; (text, dj) <- row.zipWithIndex yield (i + di, j + dj, text)
    edits.foldLeft(grown) { case (s, (r, c, text)) => s.withCell(r, c, text) }

  /** The matrix as comma separated text, in the format that the text editor reads. */
  def toText: String =
    val header = ("" +: criteria.indices.map(criterionName)).mkString(", ")
    val rows = alternatives.indices.map(i => (alternativeName(i) +: cells(i)).mkString(", "))
    (header +: rows).mkString("\n").stripPrefix(", ")

  def emptyCells: Int = cells.map(_.count(_.trim.isEmpty)).sum

  def data: Either[String, Array[Array[Double]]] =
    val wrong = (for
      i <- cells.indices.iterator
      j <- criteria.indices.iterator
      if cells(i)(j).trim.nonEmpty && Sheet.number(cells(i)(j)).isEmpty
    yield (i, j)).nextOption()
    (wrong, emptyCells) match
      case (Some((i, j)), _) =>
        Left(s"“${cells(i)(j).trim}” is not a number (${alternativeName(i)}, ${criterionName(j)}). Use a dot for decimals.")
      case (None, 1) => Left("Fill in the last empty cell to see the ranking.")
      case (None, n) if n > 1 => Left(s"Fill in the $n empty cells to see the ranking.")
      case _ if alternatives.length < 2 => Left("Add a second alternative to see a ranking.")
      case _ => Right(cells.map(_.map(c => Sheet.number(c).get).toArray).toArray)

  def weights(data: Array[Array[Double]]): Either[String, Array[Double]] =
    if weighting == Sheet.Custom then
      val parsed = customWeights.map(Sheet.number(_).filter(_ >= 0))
      parsed.indexWhere(_.isEmpty) match
        case -1 if parsed.flatten.sum <= 0 => Left("At least one weight must be greater than zero.")
        case -1 => Right(parsed.flatten.toArray)
        case j => Left(s"Enter a weight of zero or more for ${criterionName(j)}.")
    else
      val label = Methods.weighting.find(_.id == weighting).fold(weighting)(_.label)
      Methods.weights(weighting, data, directions.toArray)
        .toRight(s"$label weights cannot be computed for these values. Choose another weighting.")

  def problem: Either[String, MCDMProblem] =
    for
      d <- data
      w <- weights(d)
    yield MCDMProblem(
      alternatives.indices.map(alternativeName).toArray,
      criteria.indices.map(criterionName).toArray,
      d,
      w,
      directions.map(x => if x == Minimize then "min" else "max").toArray
    )

  /** How good each value is within its column: 1 = best, 0 = worst, following the direction. */
  def standing(j: Int): Vector[Option[Double]] =
    val column = cells.map(row => Sheet.number(row(j)))
    val known = column.flatten
    if known.isEmpty || known.max == known.min then column.map(_ => None)
    else
      column.map(_.map { x =>
        val up = (x - known.min) / (known.max - known.min)
        if directions(j) == Maximize then up else 1 - up
      })

object Sheet:

  val Custom = "custom"

  def empty(rows: Int, columns: Int): Sheet =
    Sheet(
      Vector.tabulate(rows)(i => s"A${i + 1}"),
      Vector.tabulate(columns)(j => s"C${j + 1}"),
      Vector.fill(rows)(Vector.fill(columns)("")),
      Vector.fill(columns)(Maximize),
      "equal",
      Vector.empty
    )

  /*
  Car selection example with its published weights: J. Dezert, A. Tchamova, D. Han and
  J.-M. Tacnet, The SPOTIS Rank Reversal Free Method for Multi-Criteria Decision-Making
  Support, FUSION 2020, doi:10.23919/FUSION45008.2020.9190347
   */
  val cars: Sheet =
    Sheet(
      Vector("A1", "A2", "A3", "A4"),
      Vector("Price", "Fuel use", "CO2", "Fuel tank", "Trunk"),
      Vector(
        Vector("15000", "4.3", "99", "42", "737"),
        Vector("15290", "5.0", "116", "42", "892"),
        Vector("15350", "5.0", "114", "45", "952"),
        Vector("15490", "5.3", "123", "45", "1120")
      ),
      Vector(Minimize, Minimize, Minimize, Maximize, Maximize),
      Custom,
      Vector("0.2941", "0.2353", "0.2353", "0.0588", "0.1765")
    )

  def number(text: String): Option[Double] =
    text.trim.toDoubleOption.filter(_.isFinite)

  private def freshName(prefix: String, used: Vector[String]): String =
    Iterator.from(used.length + 1).map(n => s"$prefix$n").find(n => !used.contains(n)).get

  private def separatorOf(text: String): String =
    if text.contains("\t") then "\t" else if text.contains(";") then ";" else ","

  private val decimalComma = """[-+]?\d+,\d+""".r
  private val thousands = """[-+]?[1-9]\d{0,2}(,\d{3})+""".r

  /*
  Spreadsheets in many languages write 0,5 for 0.5. Commas are read as decimal commas only
  when the values leave no doubt: no value has a dot, and at least one of them cannot be
  a number with thousands separators.
   */
  private def normalizeDecimals(block: Vector[Vector[String]]): Vector[Vector[String]] =
    val values = block.flatten.filter(c => number(c).isDefined || decimalComma.matches(c))
    val certain = values.exists(v => decimalComma.matches(v) && !thousands.matches(v)) &&
      !values.exists(_.contains("."))
    if certain then block.map(_.map(c => if decimalComma.matches(c) then c.replace(',', '.') else c))
    else block

  /** Splits pasted text into cells; tabs, semicolons and commas are recognised. */
  def cellsOf(text: String): Vector[Vector[String]] =
    val separator = separatorOf(text)
    val rows = text.split("\r\n|\n|\r").toVector.filter(_.trim.nonEmpty)
      .map(_.split(separator, -1).toVector.map(_.trim))
    if separator == "," then rows else normalizeDecimals(rows)

  /** True when the text has a row of criterion names and a column of alternative names. */
  def isWholeTable(block: Vector[Vector[String]]): Boolean =
    block.length > 1 && block.tail.forall(row => row.length > 1 && number(row.head).isEmpty) &&
      block.head.tail.forall(number(_).isEmpty)

  /*
  Reads a whole table: criterion names in the first row, alternative names in the first
  column. Directions and weights are kept when the criteria have not changed.
   */
  def fromText(text: String, previous: Option[Sheet] = None): Either[String, Sheet] =
    val block = cellsOf(text)
    // The corner cell above the alternative names may be missing, empty or a title
    val rows = block match
      case head +: tail if tail.nonEmpty && tail.forall(_.length == head.length) => ("" +: head.tail) +: tail
      case _ => block
    // A private use character separates the cells, so names may contain commas
    val mark = "\uE000"
    Parser.validateCSV(rows.map(_.mkString(mark)).mkString("\n"), mark).map { p =>
      val names = p.criteria.toVector
      val base = Sheet(
        p.alternatives.toVector, names, rows.tail.map(_.tail),
        Vector.fill(names.length)(Maximize), "equal", Vector.empty)
      previous.filter(s => s.criteria.indices.map(s.criterionName).toVector == names)
        .fold(base)(s => base.copy(directions = s.directions, weighting = s.weighting, customWeights = s.customWeights))
    }
