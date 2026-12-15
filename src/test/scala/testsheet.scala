import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.gui.{Evaluation, Methods, Sheet}

class TestSheet extends munit.FunSuite {

  private def evaluate(sheet: Sheet, ids: Set[String]): Evaluation =
    Evaluation.of(sheet.problem.toOption.get, Methods.ranking.filter(m => ids(m.id)))

  private def ranksOf(e: Evaluation, label: String): Vector[Double] =
    e.computed.find(_._1.label == label).get._2.ranks.toVector

  test("Dezert et al. (2020): published TOPSIS and SPOTIS orders, Copeland order") {
    val e = evaluate(Sheet.cars, Methods.initial + "spotis")
    assertEquals(ranksOf(e, "TOPSIS"), Vector(2.0, 4.0, 3.0, 1.0)) // A4, A1, A3, A2
    assertEquals(ranksOf(e, "SPOTIS"), Vector(1.0, 3.0, 2.0, 4.0)) // A1, A3, A2, A4
    val seven = evaluate(Sheet.cars, Methods.initial)
    assertEquals(seven.order, Vector(Vector("A1"), Vector("A3"), Vector("A4"), Vector("A2")))
    assertEquals(seven.headline.map(_._1).mkString, "A1 comes first overall, and in 6 of 7 methods.")
    assertEquals(seven.notes, Vector("TOPSIS puts A4 first."))
  }

  test("Every method and every weighting gives finite results on the example") {
    val e = evaluate(Sheet.cars, Methods.ranking.map(_.id).toSet)
    assertEquals(e.computed.length, 26)
    for w <- Methods.weighting do
      val weights = Sheet.cars.copy(weighting = w.id).problem.toOption.get.weights
      assertEqualsDouble(weights.sum, 1.0, 1e-9, w.label)
  }

  test("The direction that a method ranks by matches lowerIsBetter") {
    for (m, r) <- evaluate(Sheet.cars, Methods.ranking.map(_.id).toSet).computed do
      val best = if m.lowerIsBetter then r.scores.min else r.scores.max
      assertEquals(r.ranks(r.scores.indexOf(best)), 1.0, m.label)
  }

  test("A method that cannot be computed is left out of the overall order and explained") {
    val benefits = Sheet.cars.copy(directions = Vector.fill(5)(Maximize))
    val e = evaluate(benefits, Set("moosra", "saw"))
    assertEquals(e.computed.map(_._1.label), Vector("SAW"))
    assertEquals(e.notes, Vector("MOOSRA is left out: at least one criterion must be minimized."))
  }

  test("Text: separators, corner cell and decimal commas") {
    val expected = Vector(Vector("1.5", "2"), Vector("3", "4"))
    val inputs = Vector(
      "Price, Size\nA, 1.5, 2\nB, 3, 4",
      ",Price,Size\nA,1.5,2\nB,3,4",
      "Name;Price;Size\nA;1.5;2\nB;3;4",
      "Name\tPrice\tSize\r\nA\t1,5\t2\r\nB\t3\t4\r\n"
    )
    for text <- inputs do
      val s = Sheet.fromText(text).toOption.get
      assertEquals(s.criteria, Vector("Price", "Size"))
      assertEquals(s.alternatives, Vector("A", "B"))
      assertEquals(s.cells, expected)
  }

  test("Text: a possible thousands separator is never read as a decimal comma") {
    assert(Sheet.fromText("Name\tPrice\nA\t15,000\nB\t16,500").isLeft)
  }

  test("Text: errors name the row and the criterion") {
    assertEquals(Sheet.fromText("C1,C2\nA,1\nB,2,3").left.toOption.get.take(9), "Row 2 (A)")
    assert(Sheet.fromText("C1,C2\nA,1,x\nB,2,3").left.toOption.get.contains("C2"))
  }

  test("Text: the written matrix can be read back and keeps directions and weights") {
    val s = Sheet.fromText(Sheet.cars.toText, Some(Sheet.cars)).toOption.get
    assertEquals(s, Sheet.cars)
    val other = Sheet.fromText("C1,C2\nA,1,2\nB,3,4", Some(Sheet.cars)).toOption.get
    assertEquals(other.weighting, "equal")
  }

  test("Pasting a block grows the sheet") {
    val s = Sheet.empty(2, 2).pasteBlock(1, 1, Vector(Vector("1", "2"), Vector("3", "4")))
    assertEquals((s.alternatives.length, s.criteria.length), (3, 3))
    assertEquals(s.cells(2), Vector("", "3", "4"))
  }

  test("Empty and wrong cells are explained instead of computed") {
    assertEquals(Sheet.empty(2, 2).problem, Left("Fill in the 4 empty cells to see the ranking."))
    assert(Sheet.cars.withCell(1, 0, "15,290").problem.left.toOption.get.contains("(A2, Price)"))
  }

  test("Custom weights are used as typed") {
    val s = Sheet.cars.withWeight(0, "2", Sheet.cars.customWeights)
    assertEquals(s.problem.toOption.get.weights(0), 2.0)
    assert(Sheet.cars.withWeight(0, "-1", Sheet.cars.customWeights).problem.isLeft)
  }

  test("The standing of a value follows the direction") {
    assertEquals(Sheet.cars.standing(0).head, Some(1.0))
    assertEquals(Sheet.cars.toggleDirection(0).standing(0).head, Some(0.0))
    assertEquals(Sheet.cars.directions.head, Minimize)
  }
}
