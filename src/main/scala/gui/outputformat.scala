package org.expr.mcdm.gui

import org.expr.mcdm.*

trait OutputGenerator:
    def generateOutput(problem: MCDMProblem, methodnames: Array[String], scores: Mat): String

object OutputEscaping:
    def html(s: String): String =
        s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;").replace("\"", "&quot;")

    def latex(s: String): String =
        val sb = new StringBuilder
        for c <- s do
            if "&%_#$".indexOf(c) >= 0 then sb.append('\\')
            sb.append(c)
        sb.toString()

    def markdown(s: String): String = s.replace("|", "\\|")

    def csv(s: String): String =
        if s.exists(c => c == ',' || c == '"' || c == '\n' || c == '\r') then "\"" + s.replace("\"", "\"\"") + "\""
        else s

object HtmlOutputGenerator extends OutputGenerator:
    def generateOutput(problem: MCDMProblem, methodnames: Array[String], scores: Mat): String =
        val sb = new StringBuilder
        sb.append("<table>")
        sb.append("<tr>")
        sb.append("<th>Alternatives</th>")
        for (i <- methodnames.indices) 
            sb.append(s"<th>${OutputEscaping.html(methodnames(i))}</th>")
        sb.append("</tr>")
        for (i <- problem.alternatives.indices) 
            sb.append("<tr>")
            sb.append(s"<td>${OutputEscaping.html(problem.alternatives(i))}</td>")
            for (j <- methodnames.indices) 
                sb.append(s"<td>${NumberUtilities.roundToNDigits(scores(i)(j))}</td>")
            sb.append("</tr>")
        sb.append("</table>")
        sb.toString()

object MarkdownOutputGenerator extends OutputGenerator:
    def generateOutput(problem: MCDMProblem, methodnames: Array[String], scores: Mat): String =
        val sb = new StringBuilder
        sb.append("| Alternatives |")
        for (i <- methodnames.indices) 
            sb.append(s" ${OutputEscaping.markdown(methodnames(i))} |")
        sb.append("\n")
        sb.append("|---|")
        for (i <- methodnames.indices) 
            sb.append("---|")
        sb.append("\n")
        for (i <- problem.alternatives.indices) 
            sb.append(s"| ${OutputEscaping.markdown(problem.alternatives(i))} |")
            for (j <- methodnames.indices) 
                sb.append(s" ${NumberUtilities.roundToNDigits(scores(i)(j))} |")
            sb.append("\n")
        sb.toString()


// do not enter comma after the last item
object CsvOutputGenerator extends OutputGenerator:
    def generateOutput(problem: MCDMProblem, methodnames: Array[String], scores: Mat): String =
        val sb = new StringBuilder
        sb.append("Alternatives,")
        for (i <- methodnames.indices) 
            if i < methodnames.indices.last then
                sb.append(s"${OutputEscaping.csv(methodnames(i))},")
            else
                sb.append(s"${OutputEscaping.csv(methodnames(i))}")
        sb.append("\n")
        for (i <- problem.alternatives.indices) 
            sb.append(s"${OutputEscaping.csv(problem.alternatives(i))},")
            for (j <- methodnames.indices) 
                if j < methodnames.indices.last then
                    sb.append(s"${NumberUtilities.roundToNDigits(scores(i)(j))},")
                else
                    sb.append(s"${NumberUtilities.roundToNDigits(scores(i)(j))}")
            sb.append("\n")
        sb.toString()




object LatexOutputGenerator extends OutputGenerator:
    def generateOutput(problem: MCDMProblem, methodnames: Array[String], scores: Mat): String =
        val sb = new StringBuilder
        sb.append("\\begin{table}\n")
        sb.append("\\centering\n")
        sb.append("\\caption{MCDM Results}\n")
        sb.append("\\label{tab:mcdm_results}\n")
        sb.append("\\begin{tabular}{|l|")
        for (i <- methodnames.indices) 
            sb.append("c|")
        sb.append("}\n")
        sb.append("\\hline\n")
        sb.append("Alternatives &")
        for (i <- methodnames.indices) 
            sb.append(s" ${OutputEscaping.latex(methodnames(i))} &")
        sb.setLength(sb.length - 1) // Remove last &
        sb.append(" \\\\\n")
        sb.append("\\hline\n")
        for (i <- problem.alternatives.indices) 
            sb.append(s"${OutputEscaping.latex(problem.alternatives(i))} &")
            for (j <- methodnames.indices) 
                sb.append(s" ${NumberUtilities.roundToNDigits(scores(i)(j))} &")
            sb.setLength(sb.length - 1) // Remove last &
            sb.append(" \\\\\n")
            sb.append("\\hline\n")
        sb.append("\\end{tabular}\n")
        sb.append("\\end{table}")
        sb.toString()