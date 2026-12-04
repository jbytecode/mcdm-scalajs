import munit.Assertions as A

import org.expr.mcdm.parser.Parser
import org.expr.mcdm.MCDMProblem
import org.expr.mcdm.Direction
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix
import org.expr.mcdm.Mat

import org.expr.mcdm.gui.HtmlOutputGenerator

class TestHtmlOutputGenerator extends munit.FunSuite {
  test("HtmlOutputGenerator - 1") {
    val alternatives: Array[String] = Array("Alt1", "Alt2", "Alt3")
    val criteria: Array[String] = Array("Crit1", "Crit2", "Crit3")
    val values = Array[Array[Double]](
      Array(1.0, 2.0, 3.0),
      Array(4.0, 5.0, 6.0),
      Array(7.0, 8.0, 9.0)
    )
    val directions: Array[String] = Array("Min", "Max", "Min")
    val weights: Array[Double] = Array(0.3, 0.4, 0.3)
    val problem: MCDMProblem = MCDMProblem(
      alternatives,
      criteria,
      values,
      weights,
      directions,
    )

    val methodnames: Array[String] = Array("Method1", "Method2", "Method3")
    val scores: Array[Array[Double]] = Array(
      Array(0.1, 0.2, 0.3),
      Array(0.4, 0.5, 0.6),
      Array(0.7, 0.8, 0.9)
    )
    val htmlOutput = HtmlOutputGenerator.generateOutput(problem, methodnames, scores)

    val expected = "<table><tr><th>Alternatives</th><th>Method1</th><th>Method2</th><th>Method3</th></tr><tr><td>Alt1</td><td>0.1</td><td>0.2</td><td>0.3</td></tr><tr><td>Alt2</td><td>0.4</td><td>0.5</td><td>0.6</td></tr><tr><td>Alt3</td><td>0.7</td><td>0.8</td><td>0.9</td></tr></table>"

    A.assertEquals(htmlOutput, expected)
  }
}