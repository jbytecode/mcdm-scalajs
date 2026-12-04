package org.expr.mcdm.gui

object NumberUtilities:
    def roundToNDigits(x: Double, n: Int = 6): Double = 
        s"%.${n}f".format(x).toDouble