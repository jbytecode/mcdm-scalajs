import munit.Assertions as A
import org.expr.mcdm.*
import org.expr.mcdm.Direction.Maximize

class TestElectreTri extends munit.FunSuite {
  test("ELECTRE Tri-B example") {
    val decmat = Array(
      Array(75.0,67.0,85.0,82.0,90.0),
      Array(28.0,35.0,70.0,90.0,95.0),
      Array(45.0,60.0,55.0,68.0,60.0)
    )
    val profiles = Array(
      Array(70.0,75.0,80.0,75.0,85.0),
      Array(50.0,48.0,55.0,55.0,60.0)
    )
    val result = electretrib(
      decmat,
      profiles,
      Array.fill(5)(0.2),
      Array.fill(5)(Maximize),
      Array.fill(5)(5.0),
      Array.fill(5)(10.0),
      Some(Array.fill(5)(30.0))
    )

    A.assert(result.pessimisticCategories.toSeq == Seq(1,3,2))
  }

  test("ELECTRE Tri-C example") {
    val decmat = Array(
      Array(16.0,15.0,40.0),
      Array(45.0,92.0,85.0),
      Array(15.0,30.0,40.0),
      Array(35.0,70.0,60.0)
    )
    val profiles = Array(
      Array(45.0,90.0,80.0),
      Array(25.0,50.0,60.0),
      Array(5.0,10.0,20.0)
    )
    val result = electretric(
      decmat,
      profiles,
      Array(0.5,0.3,0.2),
      Array.fill(3)(Maximize),
      Array(4.0,10.0,10.0),
      Array(8.0,15.0,15.0),
      lambda = 0.6
    )

    A.assert(result.descendingCategories.length == 4)
    A.assert(result.ascendingCategories.length == 4)
  }

  test("ELECTRE Tri validates lambda and thresholds") {
    val decmat = Array(Array(1.0,2.0),Array(2.0,1.0))
    val profiles = Array(Array(1.5,1.5))
    A.intercept[IllegalArgumentException](electretrib(
      decmat,profiles,Array(0.5,0.5),
      Array.fill(2)(Maximize),
      Array.fill(2)(5.0),Array.fill(2)(10.0),
      lambda = 0.4
    ))
  }
}
