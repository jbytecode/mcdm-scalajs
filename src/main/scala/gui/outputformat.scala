package org.expr.mcdm.gui

import org.expr.mcdm.*
import org.expr.mcdm.gui.DomObjects

trait OutputGenerator:
    def generateOutput(problem: MCDMProblem, methodnames: Array[String], scores: Mat): String

object HtmlOutputGenerator extends OutputGenerator:
    def generateOutput(problem: MCDMProblem, methodnames: Array[String], scores: Mat): String =
        val sb = new StringBuilder
        sb.append("<table>")
        sb.append("<tr>")
        sb.append("<th>Alternatives</th>")
        for (i <- methodnames.indices) 
            sb.append(s"<th>${methodnames(i)}</th>")
        sb.append("</tr>")
        for (i <- problem.alternatives.indices) 
            sb.append("<tr>")
            sb.append(s"<td>${problem.alternatives(i)}</td>")
            for (j <- methodnames.indices) 
                sb.append(s"<td>${NumberUtilities.roundToNDigits(scores(i)(j))}</td>")
            sb.append("</tr>")
        sb.append("</table>")
        sb.toString()