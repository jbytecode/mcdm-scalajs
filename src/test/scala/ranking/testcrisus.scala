import munit.Assertions as A

import org.expr.mcdm.crisus
import org.expr.mcdm.Direction.{Maximize, Minimize}
import org.expr.mcdm.Matrix

class TestCrisus extends munit.FunSuite {

  // Example of Adalar and Isik (2025), https://doi.org/10.24818/18423264/59.2.25.13
  val decmat = Array(
    Array(59.34, 86.04, 59.04, 93.71, 8.79, 52.62, 22.53),
    Array(42.13, 68.35, 70.56, 482.65, 21.63, 74.08, 20.71),
    Array(85.74, 89.43, 42.93, 172.53, 16.09, 53.88, 25.26),
    Array(92.5, 94.78, 62.34, 1260.45, 11.88, 96.99, 32.07),
    Array(51.72, 59.54, 45.62, 1553.92, 18.6, 94.78, 25.8),
    Array(47.41, 72.84, 56.29, 183.75, 13.16, 45.32, 30.91),
    Array(88.25, 89.76, 41.6, 199.59, 3.71, 83.36, 23.89)
  )

  val directions = Array(Maximize, Maximize, Maximize, Maximize, Maximize, Minimize, Minimize)

  test("CRISUS gives the published weights") {
    val published = Array(0.107, 0.0533, 0.066, 0.4719, 0.1564, 0.0936, 0.0518)
    val result = crisus(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, published, 1e-4))
  }

  test("CRISUS matches JMcDM") {
    val expected = Array(0.10701537489900172, 0.0533083795542299, 0.06601270940148048, 0.4719239824968076, 0.15640743176992183, 0.09355783461572818, 0.05177428726283029)
    val result = crisus(decmat, directions)
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("CRISUS with mixed directions matches JMcDM") {
    val mixed = Array(
      Array(2.5, 30.0, 5.0, 8.0),
      Array(4.0, 10.0, 7.5, 2.0),
      Array(3.0, 21.0, 6.0, 4.0),
      Array(1.5, 17.0, 9.0, 3.0),
      Array(3.5, 12.0, 5.5, 6.0)
    )
    val expected = Array(0.22084718771157727, 0.2836529814370983, 0.16204609797685254, 0.33345373287447194)
    val result = crisus(mixed, Array(Maximize, Minimize, Maximize, Minimize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))
  }

  test("CRISUS with constant criteria") {
    val constant = Array(
      Array(0.1, 1.5, 3.0),
      Array(0.1, 2.0, 5.0),
      Array(0.1, 4.0, 4.0),
      Array(0.1, 3.0, 7.0)
    )
    val expected = Array(0.0, 0.5442649894125383, 0.4557350105874617)
    val result = crisus(constant, Array(Maximize, Maximize, Maximize))
    A.assert(Matrix.elementwise_equal(result.weights, expected, 1e-10))

    // The weights are equal if none of the criteria varies
    val same = crisus(Array.fill(3, 3)(0.1), Array(Maximize, Minimize, Maximize))
    A.assert(Matrix.elementwise_equal(same.weights, Array(0.3333333333333333, 0.3333333333333333, 0.3333333333333333), 1e-10))
  }
}
