package net.metrosystems.ufm.stockassignment.entity

import org.scalatest.junit.JUnitSuite
import org.scalatest.mock.MockitoSugar
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.HashMap
import org.junit.Test

class StockAssignDCEntityTest extends JUnitSuite with MockitoSugar {
  @Test
  def testEvalCalcEntity() {
    val stockAssignDCEntity = new StockAssignDCEntity(0, "test", 1.9f, false, 100f,
      100f,
      100f, 100f,
      "r", List(1, 2, 3),
      new ListBuffer(), new ListBuffer(), new HashMap())

    stockAssignDCEntity.evaluateCalcFields()
  }

}