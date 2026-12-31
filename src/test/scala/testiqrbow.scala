import munit.Assertions as A

import org.expr.mcdm.iqrbow
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestIqrbow extends munit.FunSuite {

  // Example of Erbey (2024). The printed matrix is rounded to two digits, so the tolerance is larger
  val decmat = Array(
    Array(4086.15, 0.24, 1.73, 2.17),
    Array(40.66, 0.32, 2.27, 1.31),
    Array(256.65, 0.32, 2.8, 1.69),
    Array(975.86, 0.23, 1.64, 1.41),
    Array(26.88, 0.23, 1.57, 1.1),
    Array(52.92, 0.13, 0.95, 0.93),
    Array(9.13, 0.18, 1.39, 0.95),
    Array(12.8, 0.28, 3.9, 2.89),
    Array(14.23, 0.12, 0.73, 0.97),
    Array(12.35, 0.32, 2.57, 1.39)
  )

  val directions = Array(Maximize, Minimize, Minimize, Maximize)

  test("IQRBOW gives the published weights") {
    val published = Array(0.0529, 0.4005, 0.306, 0.2406)
    val result = iqrbow(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 1e-2))
  }

  test("IQRBOW matches JMcDM") {
    val expected = Array(0.05237424021033046, 0.40808802600754984, 0.30206974014568655, 0.23746799363643326)
    val result = iqrbow(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("IQRBOW with mixed directions matches JMcDM") {
    val mixed = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val expected = Array(0.21791767554479421, 0.2615012106537531, 0.1937046004842615, 0.3268765133171913)
    val result = iqrbow(mixed, Array(Maximize, Minimize, Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("IQRBOW with constant criteria") {
    val constant = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val expected = Array(0.0, 0.5789473684210527, 0.42105263157894735)
    val result = iqrbow(constant, Array(Maximize, Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))

    // The weights are equal if none of the criteria varies
    val same = iqrbow(Array.fill(3, 3)(0.1), Array(Maximize, Minimize, Maximize))
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }

  test("IQRBOW with zero interquartile ranges") {
    // The criteria are not constant but the middle half of their values are the same
    val decmat = Array(Array(5.0, 9.0), Array(5.0, 5.0), Array(5.0, 5.0), Array(5.0, 5.0), Array(9.0, 5.0))
    val result = iqrbow(decmat, Array(Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.weights, Array(0.5, 0.5), 1e-12))
  }

  test("IQRBOW rejects normalized values that are not finite") {
    intercept[IllegalArgumentException] {
      iqrbow(Array(Array(-1.0, 2.0), Array(0.0, 3.0), Array(-4.0, 5.0)), Array(Maximize, Maximize))
    }
  }
}
