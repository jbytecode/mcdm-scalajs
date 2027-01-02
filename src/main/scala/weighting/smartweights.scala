package org.expr.mcdm

def smartweights(grades: Vec): Vec =
  require(grades.nonEmpty, "The grades are empty")
  val maximum = grades.max
  Statistics.scoresToWeights(grades.map(g => math.pow(math.sqrt(2.0), g - maximum)))
