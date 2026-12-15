package org.expr.mcdm.gui

import org.scalajs.dom
import org.scalajs.dom.{HTMLButtonElement, HTMLDialogElement, HTMLElement, HTMLInputElement, HTMLSelectElement, HTMLTextAreaElement}
import scala.scalajs.js

import org.expr.mcdm.{MCDMProblem, MetaInformation}
import org.expr.mcdm.Direction.{Maximize, Minimize}

/*
The page. The state is the sheet, the set of selected methods and the shown table (ranks
or scores). `renderMatrix` rebuilds the input table after a structural change; `update`
recomputes everything else after any edit and leaves the focused input alone.
 */
object Page:

  private val document = dom.document

  private var sheet: Sheet = Sheet.cars
  private var selected: Set[String] = Methods.initial
  private var showScores = false
  private var evaluation: Either[String, Evaluation] = Left("")
  private var toastTimer = 0
  private var pending = 0
  private var lastDuration = 0.0

  // Rows of the input table that are not alternatives
  private val NameRow = -1
  private val WeightRow = -2
  private val NameColumn = -1

  private def byId[T <: dom.Element](id: String): T = document.getElementById(id).asInstanceOf[T]

  private def el(tag: String, cls: String = "", text: String = ""): HTMLElement =
    val e = document.createElement(tag).asInstanceOf[HTMLElement]
    if cls.nonEmpty then e.className = cls
    if text.nonEmpty then e.textContent = text
    e

  extension (e: HTMLElement)
    private def add(children: dom.Node*): HTMLElement =
      children.foreach(e.appendChild)
      e
    private def attr(name: String, value: String): HTMLElement =
      e.setAttribute(name, value)
      e
    private def onClick(f: => Unit): HTMLElement =
      e.addEventListener("click", (_: dom.MouseEvent) => f)
      e

  private def show(e: dom.Element, visible: Boolean): Unit =
    if visible then e.removeAttribute("hidden") else e.setAttribute("hidden", "")

  private def clear(e: dom.Element): Unit = e.textContent = ""

  private def icon(name: String): dom.Node =
    val svg = document.createElementNS("http://www.w3.org/2000/svg", "svg")
    svg.setAttribute("class", "icon")
    svg.setAttribute("aria-hidden", "true")
    val use = document.createElementNS("http://www.w3.org/2000/svg", "use")
    use.setAttribute("href", s"#i-$name")
    svg.appendChild(use)
    svg

  // ---------------------------------------------------------------- input table

  private def field(i: Int, j: Int, value: String, label: String): HTMLInputElement =
    val input = el("input").asInstanceOf[HTMLInputElement]
    input.id = s"cell:$i:$j"
    input.value = value
    input.size = 4 // the column, not the input, sets the width
    input.setAttribute("autocomplete", "off")
    input.setAttribute("spellcheck", "false")
    input.setAttribute("aria-label", label)
    if i != NameRow && j != NameColumn then input.setAttribute("inputmode", "decimal")
    input

  private def removeButton(label: String)(f: => Unit): HTMLElement =
    el("button", "remove").attr("type", "button").attr("aria-label", label).attr("title", label)
      .add(icon("close")).onClick(f)

  private def renderMatrix(): Unit =
    val table = byId[HTMLElement]("matrix")
    clear(table)

    val names = el("tr", "row-names").add(el("th", "corner", "Alternative").attr("scope", "col"))
    for j <- sheet.criteria.indices do
      val input = field(NameRow, j, sheet.criteria(j), s"Name of criterion ${j + 1}")
      input.placeholder = s"Criterion ${j + 1}"
      input.oninput = _ =>
        sheet = sheet.copy(criteria = sheet.criteria.updated(j, input.value))
        typed()
      val th = el("th", "name").attr("scope", "col").add(input)
      if sheet.criteria.length > 1 then
        th.add(removeButton(s"Remove ${sheet.criterionName(j)}")(change(sheet.removeCriterion(j), s"Removed ${sheet.criterionName(j)}.")))
      names.add(th)

    val directions = el("tr", "row-directions").add(el("th", "", "Direction").attr("scope", "row"))
    for j <- sheet.criteria.indices do
      val button = el("button", "direction").attr("type", "button").attr("id", s"direction:$j")
      button.onClick {
        sheet = sheet.toggleDirection(j)
        paintDirection(j)
        update()
      }
      directions.add(el("td").add(button))

    val weights = el("tr", "row-weights").add(el("th").attr("scope", "row").add(weightingSelect()))
    for j <- sheet.criteria.indices do
      val input = field(WeightRow, j, "", s"Weight of ${sheet.criterionName(j)}")
      input.oninput = _ =>
        val shown = sheet.criteria.indices.map(k => byId[HTMLInputElement](s"cell:$WeightRow:$k").value).toVector
        sheet = sheet.withWeight(j, input.value, shown)
        byId[HTMLSelectElement]("weighting").value = Sheet.Custom
        typed()
      weights.add(el("td").add(input, el("span", "bar")))

    val body = el("tbody")
    for i <- sheet.alternatives.indices do
      val nameInput = field(i, NameColumn, sheet.alternatives(i), s"Name of alternative ${i + 1}")
      nameInput.placeholder = s"Alternative ${i + 1}"
      nameInput.oninput = _ =>
        sheet = sheet.copy(alternatives = sheet.alternatives.updated(i, nameInput.value))
        typed()
      val th = el("th", "name").attr("scope", "row").add(nameInput)
      if sheet.alternatives.length > 2 then
        th.add(removeButton(s"Remove ${sheet.alternativeName(i)}")(change(sheet.removeAlternative(i), s"Removed ${sheet.alternativeName(i)}.")))
      val tr = el("tr").attr("data-row", i.toString).add(th)
      for j <- sheet.criteria.indices do
        val input = field(i, j, sheet.cells(i)(j), s"${sheet.criterionName(j)} of ${sheet.alternativeName(i)}")
        input.oninput = _ =>
          sheet = sheet.withCell(i, j, input.value)
          typed()
        tr.add(el("td").add(input, el("span", "bar")))
      body.add(tr)

    table.add(el("thead").add(names, directions, weights), body)
    sheet.criteria.indices.foreach(paintDirection)

  private def weightingSelect(): HTMLElement =
    val select = el("select").attr("id", "weighting").attr("aria-label", "Weighting method").asInstanceOf[HTMLSelectElement]
    val options = Methods.weighting.map(w => (w.id, w.label)) :+ (Sheet.Custom, "Custom")
    for (id, label) <- options do
      select.appendChild(el("option", "", s"$label weights").attr("value", id))
    select.value = sheet.weighting
    select.onchange = _ =>
      val shown = sheet.criteria.indices.map(k => byId[HTMLInputElement](s"cell:$WeightRow:$k").value).toVector
      sheet = sheet.copy(weighting = select.value, customWeights = shown)
      update()
    el("div", "select").add(select, icon("down"))

  private def paintDirection(j: Int): Unit =
    val button = byId[HTMLElement](s"direction:$j")
    val min = sheet.directions(j) == Minimize
    clear(button)
    button.className = if min then "direction is-min" else "direction is-max"
    button.add(icon(if min then "min" else "max"), document.createTextNode(if min then "min" else "max"))
    val (now, other) = if min then ("lower", "higher") else ("higher", "lower")
    button.setAttribute("aria-label", s"${sheet.criterionName(j)}: $now is better. Change to $other is better.")
    button.title = s"${now.capitalize} is better. Click to change."

  /** Replaces the sheet and offers to take the change back. */
  private def change(next: Sheet, message: String): Unit =
    val previous = sheet
    sheet = next
    renderMatrix()
    update()
    if message.nonEmpty then toast(message, Some(() => change(previous, "")))

  // ---------------------------------------------------------------- results

  private def decimals(x: Double, whole: Boolean): String =
    if whole then "%.0f".format(x)
    else if x != 0 && math.abs(x) < 0.001 then "%.6f".format(x) else "%.4f".format(x)

  private def weightText(x: Double): String =
    "%.4f".format(x).reverse.dropWhile(_ == '0').reverse.stripSuffix(".")

  /** Recomputes while typing; a large matrix waits for a short pause so that keys are not delayed. */
  private def typed(): Unit =
    dom.window.clearTimeout(pending)
    if lastDuration < 40 then update()
    else pending = dom.window.setTimeout(() => update(), 250)

  private def update(): Unit =
    val begin = dom.window.performance.now()
    dom.window.clearTimeout(pending)
    recompute()
    lastDuration = dom.window.performance.now() - begin

  private def recompute(): Unit =
    val problem = sheet.problem
    val methods = Methods.ranking.filter(m => selected(m.id))
    evaluation = problem.map(Evaluation.of(_, methods))

    // Weights: shown in the input unless the user types them
    val weights = sheet.data.flatMap(sheet.weights)
    val largest = weights.fold(_ => 0.0, _.max)
    for j <- sheet.criteria.indices do
      val input = byId[HTMLInputElement](s"cell:$WeightRow:$j")
      val text =
        if sheet.weighting == Sheet.Custom then sheet.customWeights(j)
        else weights.fold(_ => "", w => weightText(w(j)))
      if input.value != text then input.value = text
      input.setAttribute("aria-invalid", (sheet.weighting == Sheet.Custom && Sheet.number(text).forall(_ < 0)).toString)
      bar(input).style.setProperty("--v", (if largest > 0 then weights.fold(_ => 0.0, _(j) / largest) else 0.0).toString)

    // Cells: position of every value within its criterion
    for j <- sheet.criteria.indices do
      val standing = sheet.standing(j)
      for i <- sheet.alternatives.indices do
        val input = byId[HTMLInputElement](s"cell:$i:$j")
        val text = sheet.cells(i)(j).trim
        input.setAttribute("aria-invalid", (text.nonEmpty && Sheet.number(text).isEmpty).toString)
        bar(input).style.setProperty("--v", standing(i).getOrElse(0.0).toString)
        input.parentElement.classList.toggle("is-best", standing(i).contains(1.0))

    val winners = evaluation.fold(_ => Vector.empty, _.winners)
    val decided = winners.length < sheet.alternatives.length
    for i <- sheet.alternatives.indices do
      byId[HTMLElement](s"cell:$i:$NameColumn").parentElement.classList.toggle("is-winner", decided && winners.contains(i))

    renderHeadline(decided)
    renderRanking(decided)
    renderWeightSum(weights)
    show(byId("source"), sheet.eq(Sheet.cars))
    byId[HTMLElement]("method-count").textContent = s"${selected.size} of ${Methods.ranking.length} selected"

  private def bar(input: HTMLInputElement): HTMLElement =
    input.nextElementSibling.asInstanceOf[HTMLElement]

  private def renderHeadline(decided: Boolean): Unit =
    val headline = byId[HTMLElement]("headline")
    val parts = evaluation.fold(message => Vector((message, false)), _.headline)
    if headline.textContent != parts.map(_._1).mkString then
      clear(headline)
      parts.foreach((text, isName) => headline.add(if isName then el("mark", "", text) else document.createTextNode(text)))
    headline.classList.toggle("is-waiting", evaluation.isLeft)

    val order = byId[HTMLElement]("order")
    clear(order)
    for e <- evaluation.toOption if decided do
      val shown = e.order.take(8)
      shown.zipWithIndex.foreach { (group, k) =>
        if k > 0 then order.add(icon("next"))
        order.add(el("span", "", group.mkString(" = ")))
      }
      if e.order.length > shown.length then order.add(icon("next"), el("span", "", s"${e.order.length - shown.length} more"))

    val notes = byId[HTMLElement]("notes")
    clear(notes)
    evaluation.foreach(_.notes.foreach(n => notes.add(el("li", "", n))))

  private def renderRanking(decided: Boolean): Unit =
    val table = byId[HTMLElement]("ranking")
    clear(table)
    val columns = evaluation.fold(_ => Vector.empty, _.columns)
    val overall = evaluation.toOption.flatMap(_.overall)
    table.classList.toggle("shows-scores", showScores)

    val head = el("tr").add(el("th", "who", "Alternative").attr("scope", "col"))
    head.add(el("th", "overall").attr("scope", "col").add(el("span", "", "Overall"), el("small", "", "Copeland")))
    if evaluation.isLeft then
      Methods.ranking.filter(m => selected(m.id)).foreach(m => head.add(methodHead(m)))
    else columns.foreach(c => head.add(methodHead(c.method)))

    val body = el("tbody")
    val count = if evaluation.isLeft then selected.size else columns.length
    for i <- sheet.alternatives.indices do
      val tr = el("tr").attr("data-row", i.toString)
      tr.add(el("th", "who", sheet.alternativeName(i)).attr("scope", "row"))
      tr.add(tile(overall, i, "overall", lowerIsBetter = false))
      for k <- 0 until count do
        tr.add(tile(columns.lift(k).flatMap(_.result.toOption), i, "", columns.lift(k).exists(_.method.lowerIsBetter)))
      body.add(tr)
    table.add(el("thead").add(head), body)

    // The two panes share the width according to what they hold
    val style = byId[HTMLElement]("sheet").style
    val needed = 220 + 92 * sheet.criteria.length
    val share = ((needed + 60.0) / (needed + 170 + 62 * count)).max(0.4).min(0.62)
    style.setProperty("--data-need", s"${needed}px")
    style.setProperty("--data-share", s"${100 * share}fr")
    style.setProperty("--rank-share", s"${100 - 100 * share}fr")

  private def methodHead(m: RankingMethod): HTMLElement =
    val th = el("th", "method").attr("scope", "col").attr("title", m.fullName).add(el("span", "", m.label))
    if showScores && m.lowerIsBetter then th.add(el("small", "", "lower is better"))
    th

  private def tile(ranking: Option[Ranking], i: Int, cls: String, lowerIsBetter: Boolean): HTMLElement =
    val td = el("td", cls)
    ranking match
      case None => td.add(el("span", "tile is-missing", "–"))
      case Some(r) =>
        val rank = r.ranks(i)
        val last = r.ranks.max
        val t = if last > 1 then (rank - 1) / (last - 1) else 1.0
        val text = if showScores then decimals(r.scores(i), r.scores.forall(_.isWhole)) else "%.0f".format(rank)
        val span = el("span", if rank == 1.0 && last > 1 then "tile is-first" else "tile", text)
        span.style.setProperty("--t", t.toString)
        td.add(span)

  private def renderWeightSum(weights: Either[String, Array[Double]]): Unit =
    val note = byId[HTMLElement]("weight-sum")
    val sum = weights.fold(_ => 1.0, _.sum)
    val off = sheet.weighting == Sheet.Custom && math.abs(sum - 1) > 0.002
    show(note, off)
    if off then
      clear(note)
      note.add(
        document.createTextNode(s"Weights add up to ${weightText(sum)}. "),
        el("button", "link", "Scale to 1").attr("type", "button").onClick {
          val scaled = weights.fold(_ => sheet.customWeights, _.toVector.map(w => weightText(w / sum)))
          change(sheet.copy(customWeights = scaled), "Weights scaled to 1.")
        }
      )

  // ---------------------------------------------------------------- methods

  private def renderMethods(): Unit =
    val list = byId[HTMLElement]("method-list")
    clear(list)
    for m <- Methods.ranking do
      val box = el("input").attr("type", "checkbox").asInstanceOf[HTMLInputElement]
      box.checked = selected(m.id)
      box.onchange = _ =>
        selected = if box.checked then selected + m.id else selected - m.id
        update()
      list.add(el("li").add(el("label").add(
        box, el("span", "box").add(icon("check")), el("b", "", m.label), el("span", "full", m.fullName))))

  private def select(ids: Set[String]): Unit =
    selected = ids
    renderMethods()
    update()

  // ---------------------------------------------------------------- keyboard and clipboard

  private def focus(i: Int, j: Int): Unit =
    for cell <- Option(byId[HTMLInputElement](s"cell:$i:$j")) do
      cell.focus()
      cell.select()

  private def position(target: dom.EventTarget): Option[(HTMLInputElement, Int, Int)] =
    target match
      case input: HTMLInputElement if input.id.startsWith("cell:") =>
        val Array(_, i, j) = input.id.split(":")
        Some((input, i.toInt, j.toInt))
      case _ => None

  private def move(event: dom.KeyboardEvent): Unit =
    for (input, i, j) <- position(event.target) do
      val rows = (Vector(NameRow, WeightRow) ++ sheet.alternatives.indices)
      val at = rows.indexOf(i)
      val start = input.selectionStart == 0 && input.selectionEnd == 0
      val all = input.selectionStart == 0 && input.selectionEnd == input.value.length
      val end = input.selectionStart == input.value.length
      val next = event.key match
        case "Enter" => Some((at + (if event.shiftKey then -1 else 1), j))
        case "ArrowDown" => Some((at + 1, j))
        case "ArrowUp" => Some((at - 1, j))
        case "ArrowLeft" if start || all => Some((at, j - 1))
        case "ArrowRight" if end || all => Some((at, j + 1))
        case _ => None
      for (r, c) <- next; row <- rows.lift(r) do
        event.preventDefault()
        focus(row, c)

  private def paste(event: dom.ClipboardEvent): Unit =
    for (_, i, j) <- position(event.target) do
      val text = event.clipboardData.getData("text/plain")
      if text.trim.contains("\n") || text.contains("\t") then
        val block = Sheet.cellsOf(text)
        if Sheet.isWholeTable(block) then
          event.preventDefault()
          Sheet.fromText(text, Some(sheet)) match
            case Right(next) => change(next, "Matrix replaced with the pasted table.")
            case Left(message) => toast(message, None)
        else if i >= 0 && j >= 0 then
          event.preventDefault()
          change(sheet.pasteBlock(i, j, block), "Values pasted.")
          focus(i, j)

  private def copy(format: String): Unit =
    byId[HTMLElement]("copy").removeAttribute("open")
    if pending != 0 then update()
    evaluation.toOption.filter(_.computed.nonEmpty) match
      case None => toast("There is no ranking to copy yet.", None)
      case Some(e) =>
        val (names, values) = e.table(showScores)
        val what = if showScores then "Scores" else "Ranks"
        def text(g: OutputGenerator) = g.generateOutput(e.problem, names, values)
        val written: js.Promise[Unit] = format match
          case "table" =>
            val rows = e.problem.alternatives.zip(values).map((name, row) => (name +: row.map(NumberUtilities.roundToNDigits(_).toString)))
            writeTable(text(HtmlOutputGenerator), (("Alternatives" +: names) +: rows).map(_.mkString("\t")).mkString("\n"))
          case "markdown" => dom.window.navigator.clipboard.writeText(text(MarkdownOutputGenerator))
          case "latex" => dom.window.navigator.clipboard.writeText(text(LatexOutputGenerator))
          case _ => dom.window.navigator.clipboard.writeText(text(CsvOutputGenerator))
        written.`then`[Unit](
          _ => toast(s"$what copied.", None),
          js.defined((_: Any) => toast("The browser did not allow copying.", None))
        )

  /** Copies a real table for word processors and spreadsheets. */
  private def writeTable(html: String, plain: String): js.Promise[Unit] =
    def blob(content: String, kind: String) =
      new dom.Blob(js.Array(content), new dom.BlobPropertyBag { `type` = kind })
    val item = js.Dynamic.newInstance(js.Dynamic.global.ClipboardItem)(
      js.Dictionary("text/html" -> blob(html, "text/html"), "text/plain" -> blob(plain, "text/plain")))
    dom.window.navigator.clipboard.asInstanceOf[js.Dynamic].write(js.Array(item)).asInstanceOf[js.Promise[Unit]]

  private def toast(message: String, undo: Option[() => Unit]): Unit =
    val box = byId[HTMLElement]("toast")
    dom.window.clearTimeout(toastTimer)
    clear(box)
    box.add(el("span", "", message))
    undo.foreach { f =>
      box.add(el("button", "link", "Undo").attr("type", "button").onClick {
        box.classList.remove("is-open")
        f()
      })
    }
    box.classList.add("is-open")
    toastTimer = dom.window.setTimeout(() => box.classList.remove("is-open"), if undo.isDefined then 8000 else 4000)

  // ---------------------------------------------------------------- dialog, theme and events

  private def registerDialog(): Unit =
    val dialog = byId[HTMLDialogElement]("text-dialog")
    val area = byId[HTMLTextAreaElement]("text-area")
    val error = byId[HTMLElement]("text-error")
    byId[HTMLElement]("open-text").onClick {
      area.value = sheet.toText
      error.textContent = ""
      dialog.showModal()
      area.select()
    }
    byId[HTMLElement]("text-cancel").onClick(dialog.close())
    byId[HTMLElement]("text-apply").onClick {
      Sheet.fromText(area.value, Some(sheet)) match
        case Left(message) => error.textContent = message
        case Right(next) =>
          dialog.close()
          change(next, "Matrix replaced.")
    }

  private def registerTheme(): Unit =
    val root = document.documentElement
    byId[HTMLElement]("theme").onClick {
      val dark = root.getAttribute("data-theme") match
        case "dark" => true
        case "light" => false
        case _ => dom.window.matchMedia("(prefers-color-scheme: dark)").matches
      val next = if dark then "light" else "dark"
      root.setAttribute("data-theme", next)
      try dom.window.localStorage.setItem("theme", next)
      catch case _: Exception => () // private windows may refuse storage
    }

  private def highlightRow(event: dom.Event, on: Boolean): Unit =
    val row = event.target.asInstanceOf[dom.Element].closest("[data-row]")
    if row != null then
      document.querySelectorAll(s"[data-row='${row.getAttribute("data-row")}']").foreach(_.classList.toggle("is-active", on))

  def start(): Unit =
    byId[HTMLElement]("add-criterion").onClick {
      change(sheet.addCriterion(), "")
      focus(NameRow, sheet.criteria.length - 1)
    }
    byId[HTMLElement]("add-alternative").onClick {
      change(sheet.addAlternative(), "")
      focus(sheet.alternatives.length - 1, NameColumn)
    }
    byId[HTMLElement]("load-example").onClick(change(Sheet.cars, "Example loaded."))
    byId[HTMLElement]("start-empty").onClick {
      change(Sheet.empty(3, 4), "Matrix cleared.")
      focus(0, 0)
    }
    byId[HTMLElement]("select-all").onClick(select(Methods.ranking.map(_.id).toSet))
    byId[HTMLElement]("select-none").onClick(select(Set.empty))
    for (id, scores) <- Vector(("show-ranks", false), ("show-scores", true)) do
      byId[HTMLInputElement](id).onchange = _ =>
        showScores = scores
        update()
    document.querySelectorAll("[data-copy]").foreach { b =>
      b.asInstanceOf[HTMLElement].onClick(copy(b.getAttribute("data-copy")))
    }
    document.addEventListener("click", (e: dom.MouseEvent) =>
      val menu = byId[HTMLElement]("copy")
      if !menu.contains(e.target.asInstanceOf[dom.Node]) then menu.removeAttribute("open"))
    document.addEventListener("keydown", (e: dom.KeyboardEvent) =>
      if e.key == "Escape" then byId[HTMLElement]("copy").removeAttribute("open"))

    val matrix = byId[HTMLElement]("matrix")
    matrix.addEventListener("keydown", (e: dom.KeyboardEvent) => move(e))
    matrix.addEventListener("paste", (e: dom.ClipboardEvent) => paste(e))
    val both = byId[HTMLElement]("sheet")
    both.addEventListener("mouseover", (e: dom.MouseEvent) => highlightRow(e, true))
    both.addEventListener("mouseout", (e: dom.MouseEvent) => highlightRow(e, false))

    registerDialog()
    registerTheme()
    byId[HTMLElement]("version").textContent = s"Version ${MetaInformation.version}, ${MetaInformation.updateDate}"
    renderMethods()
    renderMatrix()
    update()
