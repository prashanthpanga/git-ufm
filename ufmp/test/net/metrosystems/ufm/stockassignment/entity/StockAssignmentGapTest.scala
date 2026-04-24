package net.metrosystems.ufm.stockassignment.entity

import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer

import org.junit.Assert._
import org.junit.Test
import org.scalatest.junit.JUnitSuite
import org.scalatest.mock.MockitoSugar

class StockAssignmentGapTest extends JUnitSuite with MockitoSugar {
  @Test
  def gapInStoreCascadesToDC {
    val stockAssignmentStoreEntity = new StockAssignStoreEntity(
      0, 0, false, "aldi", 0.0f, 0.2f, 0.3f, 0.4f, 0.5f, 0.6f, 0.7f, 0.8f, 0.9f, -1, -1, -1, 0, 1.0f)
    stockAssignmentStoreEntity._quantityGap = -4f
    val dcNumber = 100;
    val stockAssignDCEntity = new StockAssignDCEntity(0, " Bucharest DC", 0.0f, false, 0.1f, 0.2f, 0.3f, 0.4f, "nfp", List(), new ListBuffer(), new ListBuffer(), new HashMap())
    stockAssignDCEntity.stEntities += stockAssignmentStoreEntity
    assertEquals(stockAssignDCEntity.quantityGap, 0.30f, 0.0001)
    assertFalse(stockAssignDCEntity.isQuantityGapBalanced);
  }

  @Test
  def gapInStoreCascadesToDCAndArticle {
    val stockAssignmentStoreEntity = new StockAssignStoreEntity(
      0, 0, false, "aldi", 0.0f, 0.2f, 0.3f, 0.4f, 0.5f, 0.6f, 0.7f, 0.8f, 0.9f, -1, -1, -1, 0, 1.0f)
    stockAssignmentStoreEntity._quantityGap = 2f

    val stockAssignmentStoreEntity1 = new StockAssignStoreEntity(0
	,0
	,false
	,"lidl"    						 
	,0.1f
	,0.2f
	,0.3f
	,0.4f    						 
	,0.5f
	,0.6f
	,0.7f
	,0.8f    						 
	,0.9f
	,-1
	, -1
	,-1
	,0
	,1.0f)
    stockAssignmentStoreEntity1._quantityGap = -4f
    val dcNumber = 100;
    val stockAssignDCEntity = new StockAssignDCEntity(0, " Bucharest DC", 0.0f, false, 0.1f, 0.2f, 0.3f, 0.4f, "nfp", List(), new ListBuffer(), new ListBuffer(), new HashMap())
    val stockAssignDCEntitySecondStore = new StockAssignDCEntity(0, " Cluj DC", 0.0f, false, 0.1f, 0.2f, 0.3f, 0.4f, "nfp", List(), new ListBuffer(), new ListBuffer(), new HashMap())
    stockAssignDCEntity.stEntities+= stockAssignmentStoreEntity
    stockAssignDCEntity.stEntities+= stockAssignmentStoreEntity1
    stockAssignDCEntitySecondStore.stEntities+= stockAssignmentStoreEntity

    assertEquals(stockAssignDCEntity.quantityGap, 0.30f, 0.0001)
    assertFalse(stockAssignDCEntity.isQuantityGapBalanced);
    assertTrue(stockAssignDCEntitySecondStore.isQuantityGapBalanced);
    val stockAssignmentArticle = new StockAssignArticleEntity(0,1
			, 2
			, 3
			, " apples"
			, 1
			, 1221
			, "Green apples"
			, "e"
      , ""
			, "3"
			, 0			
			, 0.1f 
			, 0.2f
			, 0.3f
			, 0.4f
			, 0.5f
			, -1
			, new ListBuffer()			
			)
    assertEquals(stockAssignDCEntity.quantityGapForDisplay(), -4, 0.0001)
    stockAssignmentArticle.dcEntities += stockAssignDCEntity
    stockAssignmentArticle.dcEntities += stockAssignDCEntitySecondStore

    assertFalse(stockAssignmentArticle.isQuantityGapBalanced())
    assertEquals(stockAssignmentArticle.quantityGapForDisplay(), -4, 0.0001)
    assertEquals(stockAssignmentArticle.quantityGap, 0.30f, 0.0001)
  }

}