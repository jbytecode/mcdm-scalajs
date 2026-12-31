import munit.Assertions as A

import scala.math as math
import org.expr.mcdm.Matrix
import org.expr.mcdm.Mat
import org.expr.mcdm.NormalizationFunction
import org.expr.mcdm.topsis
import org.expr.mcdm.Direction._
import org.expr.mcdm.Normalization._
import org.expr.mcdm.Normalization

class TestNormalizations extends munit.FunSuite {

  test("Vector Norm Normalization") {
    val mat =
      Array(Array(1.0, 2.0, 3.0), Array(4.0, 5.0, 6.0), Array(7.0, 8.0, 9.0))
    val columnnorms = Matrix.applyFunctionToColumns(mat, Matrix.norm)
    Matrix.prettyPrint(columnnorms)
    val expected = Array(
      math.sqrt(1.0 * 1.0 + 4.0 * 4.0 + 7.0 * 7.0),
      math.sqrt(2.0 * 2.0 + 5.0 * 5.0 + 8.0 * 8.0),
      math.sqrt(3.0 * 3.0 + 6.0 * 6.0 + 9.0 * 9.0)
    )
    A.assert(Matrix.elementwise_equal(columnnorms, expected), 
      "Wrong normalization in Vector Norm Normalization")
  }

  test("Divide By Columns Sum Normalization"){
    val decmat = Array(
            Array(0.616812,  0.415094 ,  0.0168757,  0.338965 ,  0.190954),
            Array(0.938958,  0.363936 ,  0.528116 ,  0.739575 ,  0.669537),
            Array(0.816357,  0.538917 ,  0.306811 ,  0.356321 ,  0.380972),
            Array(0.874629,  0.0295879,  0.340564 ,  0.0345955,  0.291483))

    val weights = Array(0.2, 0.2, 0.2, 0.2, 0.2)

    val directions = Array(Maximize, Maximize, Minimize, Minimize, Maximize)

    val normalizedMatrix = DivideByColumnsSumNormalization(decmat, weights, directions)

    val expected = Array(
       Array(0.189978,  0.30804 ,  0.0141531,  0.230674 ,  0.124567),
       Array(0.289199,  0.270075,  0.442914 ,  0.503298 ,  0.436765),
       Array(0.251438,  0.399928,  0.257313 ,  0.242485 ,  0.248523),
       Array(0.269385,  0.021957,  0.28562  ,  0.0235431,  0.190145))
       
    A.assert(Matrix.elementwise_equal(normalizedMatrix, expected, 1e-5),
      "Wrong normalization in Divide By Columns Sum Normalization")
  }
  
  test("Max Min Range Normalization"){
      val mat = Array(
         Array(0.868611,  0.35464 ,  0.703252,  0.764339,  0.114943),
         Array(0.63451 ,  0.77493 ,  0.869208,  0.11187 ,  0.669837),
         Array(0.121569,  0.158548,  0.193922,  0.296039,  0.581193),
         Array(0.682846,  0.710512,  0.230163,  0.249112,  0.546892))
      val directions = Array(Maximize, Minimize, Maximize, Minimize, Maximize)
      // Weights are not used in this normalization
      val weights = Array(0.2, 0.2, 0.2, 0.2, 0.2)
      val normalizedMatrix = MaxMinRangeNormalization(mat, weights, directions)

      val expected = Array(
         Array(1.0     ,  0.681866,  0.754244 ,  0.0     ,  0.0),
         Array(0.686629,  0.0     ,  1.0      ,  1.0     ,  1.0),
         Array(0.0     ,  1.0     ,  0.0      ,  0.717735,  0.840251),
         Array(0.751333,  0.104509,  0.0536683,  0.789658,  0.778435))

      A.assert(Matrix.elementwise_equal(normalizedMatrix, expected, 1e-5),
        "Wrong normalization in Max Min Range Normalization")
  }

  test("Divide by column max min normalization"){
    val mat = Array(
       Array(0.0264859,  0.0565293,  0.960557,  0.765195,  0.135447),
       Array(0.31746  ,  0.631628 ,  0.142819,  0.94584 ,  0.553917),
       Array(0.166361 ,  0.197306 ,  0.725104,  0.334121,  0.202895))

    val directions = Array(Maximize, Minimize, Maximize, Minimize, Maximize)

    val result = Normalization.DivideByColumnMaxMinNormalization(mat, Array.emptyDoubleArray, directions)

    val expected = Array(
       Array(0.0834308,  1.0      ,  1.0     ,  0.436648,  0.244525),
       Array(1.0      ,  0.0894977,  0.148684,  0.353253,  1.0),
       Array(0.524038 ,  0.286505 ,  0.75488 ,  1.0     ,  0.366291))

    A.assert(Matrix.elementwise_equal(result, expected, 1e-5),
      "Wrong normalization in Divide By Column Max Min Normalization")
  }

  test("Divide By All Norm Normalization"){
      val mat = Array(
       Array(0.0264859,  0.0565293,  0.960557,  0.765195,  0.135447),
       Array(0.31746  ,  0.631628 ,  0.142819,  0.94584 ,  0.553917),
       Array(0.166361 ,  0.197306 ,  0.725104,  0.334121,  0.202895))

      val directions = Array(Maximize, Minimize, Maximize, Minimize, Maximize)

      val result = Normalization.DivideByAllNormNormalization(mat, Array.emptyDoubleArray, directions)

      val expected = Array(
         Array(0.0132476,  0.0282746,  0.480447 ,  0.382732,  0.0677471),
         Array(0.158786 ,  0.315925 ,  0.0714348,  0.473086,  0.277056),
         Array(0.0832097,  0.0986878,  0.36268  ,  0.167119,  0.101483))

      A.assert(Matrix.elementwise_equal(result, expected, 1e-5),
        "Wrong normalization in Divide By All Norm Normalization")
  }

  test("Null Normalization"){
      val mat = Array(
       Array(0.0264859,  0.0565293,  0.960557,  0.765195,  0.135447),
       Array(0.31746  ,  0.631628 ,  0.142819,  0.94584 ,  0.553917),
       Array(0.166361 ,  0.197306 ,  0.725104,  0.334121,  0.202895))

      val directions = Array(Maximize, Minimize, Maximize, Minimize, Maximize)

      val result = Normalization.NullNormalization(mat, Array.emptyDoubleArray, directions)

      val expected = mat

      A.assert(Matrix.elementwise_equal(result, expected, 1e-5), 
        "Wrong normalization in Null Normalization")
  }


  test("Marcos Normalization"){
    val mat = Array(
       Array(0.859421,  0.647379,  0.60974   ,  0.220985),
       Array(0.417171,  0.505196,  0.00828995,  0.505368),
       Array(0.953921,  0.25618 ,  0.927723  ,  0.50633),
       Array(0.832288,  0.561702,  0.618042  ,  0.376513),
       Array(0.934752,  0.66324 ,  0.848654  ,  0.14122))

    val directions = Array(Maximize, Minimize, Minimize, Maximize)

    val expected = Array(
       Array(0.900936,  0.395719,  0.0135959,   0.436445),
       Array(0.437322,  0.50709 ,  1.0      ,   0.998101),
       Array(1.0     ,  1.0     ,  0.0089358,   1.0),
       Array(0.872492,  0.456078,  0.0134132,   0.743611),
       Array(0.979906,  0.386255,  0.00976835,  0.278908),
       Array(1.0     ,  1.0     ,  1.0      ,   1.0),
       Array(0.437322,  0.386255,  0.0089358,   0.278908))

    val result = Normalization.MarcosNormalization(mat, Array.emptyDoubleArray, directions)

    A.assert(Matrix.elementwise_equal(result, expected, 1e-5), 
      "Wrong normalization in Marcos Normalization")
  }

  test("InverseDivideByColumnMaxMinNormalization normalization"){

    val decmat = Array(
      Array(0.585045, 0.843294, 0.790536, 0.930791, 0.465402),
      Array(0.650532, 0.186987, 0.198324, 0.617555, 0.671299),
      Array(0.97345 , 0.979501, 0.352456, 0.932621, 0.315139),
      Array(0.583945, 0.481464, 0.465672, 0.948473, 0.945432))

    val dirs = Array(
      Maximize,
      Maximize,
      Minimize,
      Minimize,
      Maximize
    )

    val expected_result = Array(
      Array(0.998119, 0.221734, 1.0, 0.981357, 0.677133),
      Array(0.897643, 1.0, 0.250873, 0.651104, 0.469446),
      Array(0.599872, 0.1909, 0.445844, 0.983286, 1.0),
      Array(1.0, 0.388371, 0.589059, 1.0, 0.333327)
    )

    val result = InverseDivideByColumnMaxMinNormalization(decmat, Array.emptyDoubleArray, dirs)

    A.assert(Matrix.elementwise_equal(result, expected_result, 1e-5),
      "Wrong normalization in Inverse Divide By Column Max Min Normalization")
  }

  // The expected values of the tests below are generated with JMcDM 0.9.0
  val jmcdmMat = Array(
    Array(2.0, 30.0, 5.0, 8.0),
    Array(4.0, 10.0, 7.0, 2.0),
    Array(3.0, 20.0, 6.0, 4.0)
  )

  val jmcdmDirections = Array(Maximize, Minimize, Maximize, Minimize)

  def assertMatrix(result: Mat, expected: Mat, eps: Double = 1e-9)(implicit loc: munit.Location): Unit =
    assertEquals(Matrix.size(result), Matrix.size(expected))
    A.assert(Matrix.elementwise_equal(result, expected, eps),
      s"Expected:\n${Matrix.prettyPrint(expected)}\nObtained:\n${Matrix.prettyPrint(result)}")

  test("ComplementVectorNormNormalization matches JMcDM") {
    val expected = Array(
      Array(0.3713906764, 0.1982162743, 0.4767312946, 0.1271284391),
      Array(0.7427813527, 0.7327387581, 0.6674238125, 0.7817821098),
      Array(0.5570860145, 0.4654775162, 0.5720775535, 0.5635642195)
    )
    assertMatrix(ComplementVectorNormNormalization(jmcdmMat, Array.emptyDoubleArray, jmcdmDirections), expected)
  }

  test("LogarithmicNormalization matches JMcDM") {
    val expected = Array(
      Array(0.218104292, 0.3045179829, 0.3009922473, 0.25),
      Array(0.436208584, 0.367660142, 0.363918275, 0.4166666667),
      Array(0.345687124, 0.3278218751, 0.3350894776, 0.3333333333)
    )
    assertMatrix(LogarithmicNormalization(jmcdmMat, Array.emptyDoubleArray, jmcdmDirections), expected)
  }

  test("InverseMaxMinRangeNormalization matches JMcDM") {
    val expected = Array(
      Array(1.0, 1.0, 1.0, 1.0),
      Array(0.0, 0.0, 0.0, 0.0),
      Array(0.5, 0.5, 0.5, 0.3333333333)
    )
    assertMatrix(InverseMaxMinRangeNormalization(jmcdmMat, Array.emptyDoubleArray, jmcdmDirections), expected)
  }

  test("DivideByColumnMaxNormalization matches JMcDM") {
    val expected = Array(
      Array(0.5, 1.0, 0.7142857143, 1.0),
      Array(1.0, 0.3333333333, 1.0, 0.25),
      Array(0.75, 0.6666666667, 0.8571428571, 0.5)
    )
    assertMatrix(DivideByColumnMaxNormalization(jmcdmMat, Array.emptyDoubleArray, jmcdmDirections), expected)
  }

  test("ReverseDivideByColumnMaxNormalization matches JMcDM") {
    val expected = Array(
      Array(0.5, 0.3333333333, 0.7142857143, 0.25),
      Array(1.0, 1.0, 1.0, 1.0),
      Array(0.75, 0.6666666667, 0.8571428571, 0.75)
    )
    assertMatrix(ReverseDivideByColumnMaxNormalization(jmcdmMat, Array.emptyDoubleArray, jmcdmDirections), expected)
  }

  test("TargetRangeNormalization matches JMcDM") {
    val expected = Array(
      Array(0.01, 0.01, 0.01, 0.01),
      Array(1.0, 1.0, 1.0, 1.0),
      Array(0.505, 0.505, 0.505, 0.67)
    )
    assertMatrix(TargetRangeNormalization(jmcdmMat, Array.emptyDoubleArray, jmcdmDirections), expected)
  }

  test("GroupedDivideByMaxMinNormalization matches JMcDM") {
    val expected = Array(
      Array(0.2857142857, 0.0666666667, 0.7142857143, 0.25),
      Array(0.5714285714, 0.2, 1.0, 1.0),
      Array(0.4285714286, 0.1, 0.8571428571, 0.5)
    )
    assertMatrix(GroupedDivideByMaxMinNormalization(jmcdmMat, Array.emptyDoubleArray, jmcdmDirections), expected)
  }

  test("LogarithmicNormalization rejects values that are not positive") {
    val directions = Array(Maximize, Minimize)
    for bad <- Array(0.0, -1.0, Double.NaN) do
      intercept[IllegalArgumentException] {
        LogarithmicNormalization(Array(Array(1.0, 2.0), Array(bad, 3.0)), Array.emptyDoubleArray, directions)
      }
  }

  test("TargetRangeNormalization gives 1 for a constant column") {
    val mat = Array(Array(5.0, 1.0), Array(5.0, 3.0))
    val result = TargetRangeNormalization(mat, Array.emptyDoubleArray, Array(Maximize, Minimize))
    assertMatrix(result, Array(Array(1.0, 1.0), Array(1.0, 0.01)))
  }

  test("GroupedDivideByMaxMinNormalization with a single direction") {
    val mat = Array(Array(1.0, 2.0), Array(4.0, 8.0))
    assertMatrix(
      GroupedDivideByMaxMinNormalization(mat, Array.emptyDoubleArray, Array(Maximize, Maximize)),
      Array(Array(0.125, 0.25), Array(0.5, 1.0)))
    assertMatrix(
      GroupedDivideByMaxMinNormalization(mat, Array.emptyDoubleArray, Array(Minimize, Minimize)),
      Array(Array(1.0, 0.5), Array(0.25, 0.125)))
  }

  test("New normalizations do not change the decision matrix and can be given to a method") {
    val normalizations: Array[NormalizationFunction] = Array(
      ComplementVectorNormNormalization,
      LogarithmicNormalization,
      InverseMaxMinRangeNormalization,
      DivideByColumnMaxNormalization,
      ReverseDivideByColumnMaxNormalization,
      TargetRangeNormalization,
      GroupedDivideByMaxMinNormalization
    )
    val original = jmcdmMat.map(_.clone)
    val weights = Array(0.25, 0.25, 0.25, 0.25)
    for normalization <- normalizations do
      val result = topsis(jmcdmMat, weights, jmcdmDirections, normalization)
      A.assert(result.scores.forall(s => !s.isNaN && !s.isInfinite))
      assertMatrix(jmcdmMat, original, 1e-15)
  }

  test("StandardizationNormalization") {
    val mat = Array(Array(1.0, 5.0), Array(2.0, 5.0), Array(3.0, 5.0))
    val result = StandardizationNormalization(mat, Array.emptyDoubleArray, Array(Maximize, Minimize))
    val z = math.sqrt(1.5)
    assertMatrix(result, Array(Array(-z, 0.0), Array(0.0, 0.0), Array(z, 0.0)))
  }

  test("SatisficingNormalization") {
    val mat = Array(Array(3.0, 3.0, 2.0, 0.0), Array(4.0, 8.0, 8.0, 0.0))
    val directions = Array(Maximize, Maximize, Minimize, Maximize)
    val levels = Array(None, Some(4.0), Some(4.0), None)
    val result = SatisficingNormalization(levels)(mat, Array.emptyDoubleArray, directions)
    // The third criterion is replaced by 1 and 2 before the vector norm normalization
    assertMatrix(result, Array(
      Array(0.6, 0.75, 1.0 / math.sqrt(5.0), 0.0),
      Array(0.8, 1.0, 2.0 / math.sqrt(5.0), 0.0)))
  }
}
