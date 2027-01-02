import munit.Assertions as A
import org.expr.mcdm.*
import org.expr.mcdm.Direction.{Maximize, Minimize}

class TestFlowSort extends munit.FunSuite {
  test("FlowSort limiting profiles") {
    val decmat = Array(
      Array(8.0,1.0,16.0,28.0),
      Array(9.0,3.0,8.0,12.0)
    )
    val profiles = Array(
      Array(10.0,0.0,20.0,30.0),
      Array(5.0,5.0,10.0,15.0),
      Array(0.0,10.0,0.0,0.0)
    )
    val result = flowsort(
      decmat,
      profiles,
      Array(0.06,0.24,0.28,0.42),
      Array(Maximize,Minimize,Maximize,Maximize),
      Array.fill[PrometheePreference](4)(prometUShape),
      Array.fill(4)(0.0),
      Array.fill(4)(0.0)
    )
    A.assert(Matrix.elementwise_equal(
      result.positiveFlows,
      Array(0.667,0.433),
      1e-3
    ))
    A.assert(Matrix.elementwise_equal(
      result.negativeFlows,
      Array(0.333,0.566),
      1e-3
    ))
    A.assert(Matrix.elementwise_equal(
      result.scores,
      Array(0.333,-0.133),
      1e-3
    ))
    A.assertEquals(result.categories.toSeq,Seq(1,2))
  }

  test("FlowSort ten cars limiting profiles") {
    val decmat = Array(
      Array(16000.0,12.0,185.0,3.1),
      Array(15750.0,13.5,163.0,3.8),
      Array(15050.0,11.0,173.0,4.0),
      Array(15260.0,12.0,172.0,3.3),
      Array(16300.0,10.6,183.0,3.7),
      Array(16050.0,10.8,180.0,3.4),
      Array(17000.0,11.0,170.0,3.8),
      Array(17500.0,12.9,174.0,3.5),
      Array(17800.0,11.8,170.0,3.8),
      Array(17060.0,13.9,175.0,3.9)
    )
    val profiles = Array(
      Array(15000.0,10.5,190.0,3.0),
      Array(16000.0,11.5,180.0,3.4),
      Array(17000.0,12.5,170.0,3.8),
      Array(18000.0,15.0,160.0,4.2)
    )
    val result = flowsort(
      decmat,
      profiles,
      Array.fill(4)(0.25),
      Array(Minimize,Minimize,Maximize,Minimize),
      Array.fill[PrometheePreference](4)(prometUShape),
      Array.fill(4)(0.0),
      Array.fill(4)(0.0)
    )
    A.assertEquals(
      result.categories.toSeq,
      Seq(1,3,2,2,2,2,2,3,3,3)
    )
  }

  test("FlowSort central profiles") {
    val profiles = Array(
      Array(10.0),
      Array(5.0),
      Array(0.0)
    )
    val decmat = Array(
      Array(12.0),Array(9.0),Array(6.0),
      Array(4.0),Array(1.0),Array(-3.0)
    )
    val result = flowsort(
      decmat,
      profiles,
      Array(1.0),
      Array(Maximize),
      Array[PrometheePreference](prometVShape),
      Array(0.0),
      Array(20.0),
      FlowSortProfileType.Central
    )
    A.assertEquals(result.categories.toSeq,Seq(1,1,2,2,3,3))
  }

  test("FlowSort categories do not depend on other alternatives") {
    val decmat = Array(
      Array(16000.0,12.0,185.0,3.1),
      Array(15750.0,13.5,163.0,3.8)
    )
    val profiles = Array(
      Array(15000.0,10.5,190.0,3.0),
      Array(16000.0,11.5,180.0,3.4),
      Array(17000.0,12.5,170.0,3.8),
      Array(18000.0,15.0,160.0,4.2)
    )
    val result = flowsort(
      decmat,profiles,Array.fill(4)(0.25),
      Array(Minimize,Minimize,Maximize,Minimize),
      Array.fill[PrometheePreference](4)(prometUShape),
      Array.fill(4)(0.0),Array.fill(4)(0.0)
    )
    val single = flowsort(
      decmat.take(1),profiles,Array.fill(4)(0.25),
      Array(Minimize,Minimize,Maximize,Minimize),
      Array.fill[PrometheePreference](4)(prometUShape),
      Array.fill(4)(0.0),Array.fill(4)(0.0)
    )
    A.assertEquals(single.categories.toSeq,result.categories.take(1).toSeq)
  }

  test("FlowSort rejects invalid profiles") {
    val decmat = Array(Array(1.0,2.0),Array(3.0,4.0))
    A.intercept[IllegalArgumentException](flowsort(
      decmat,
      Array(Array(5.0,0.0)),
      Array(0.5,0.5),
      Array(Maximize,Minimize),
      Array.fill[PrometheePreference](2)(prometUShape),
      Array.fill(2)(0.0),
      Array.fill(2)(0.0)
    ))
  }
}
