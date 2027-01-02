import munit.Assertions as A
import org.expr.mcdm.*

class TestDataEnvelop extends munit.FunSuite:
  test("Data Envelopment Analysis example"):
    val input = Array(
      Array(96.0,300.0),
      Array(84.0,282.0),
      Array(90.0,273.0),
      Array(81.0,270.0),
      Array(102.0,309.0),
      Array(83.0,285.0),
      Array(108.0,294.0),
      Array(99.0,288.0),
      Array(95.0,306.0)
    )
    val output = Array(166.0,150.0,140.0,136.0,171.0,144.0,172.0,170.0,165.0)
    val result = dataenvelop(input,output)

    val expected = Array(
      0.9879815986,1.0,0.8959653733,0.9421686747,
      0.9659435121,0.9715662651,0.9911164466,1.0,0.9841048790
    )
    for i <- expected.indices do
      A.assert(Math.abs(result.efficiencies(i)-expected(i)) < 1e-5)

  test("DEA requires matching output values"):
    val input = Array(Array(1.0,2.0),Array(2.0,1.0))
    A.intercept[IllegalArgumentException](dataenvelop(input,Array(1.0)))

  test("DEA rejects negative values"):
    val input = Array(Array(1.0,-2.0),Array(2.0,1.0))
    A.intercept[IllegalArgumentException](dataenvelop(input,Array(1.0,2.0)))
