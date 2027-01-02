import munit.Assertions as A

import org.expr.mcdm.borda
import org.expr.mcdm.Matrix

class TestBorda extends munit.FunSuite {

  test("Borda with tied alternatives") {
    // Example in the tests of JMcDM. Its order is 2, 3, 1, 4, 5, 6
    val ranks = Array(
      Array(1.0, 2.0, 4.0, 4.0),
      Array(2.0, 1.0, 3.0, 3.0),
      Array(3.0, 3.0, 1.0, 2.0),
      Array(4.0, 4.0, 2.0, 1.0),
      Array(5.0, 5.0, 6.0, 6.0),
      Array(6.0, 6.0, 5.0, 5.0)
    )
    val result = borda(ranks)
    A.assert(Matrix.elementwise_equal(result.scores, Array(11.0, 9.0, 9.0, 11.0, 22.0, 22.0), 1e-12))
    A.assert(Matrix.elementwise_equal(result.ranks, Array(3.0, 1.0, 1.0, 3.0, 5.0, 5.0), 1e-12))
  }
}
