package net.metrosystems.ufm.supplierassignment.entity

import org.junit.Test

import org.scalatest.junit.JUnitSuite
import org.junit.Assert._
import org.scalatest.mock.MockitoSugar

class SupplierAssignmetnGapTest extends JUnitSuite with MockitoSugar {
  @Test
  def gapInStoreCascadesToDC {
    val supplierAssignmentStoreEntity = new SAStoreEntity(0, null, 0)
    supplierAssignmentStoreEntity._quantityGap = -4f
    val dcNumber = 100;
    val saDCEntity = new SADCEntity(dcNumber)
    saDCEntity addStore supplierAssignmentStoreEntity
    assertEquals(saDCEntity.quantityGap, 0f, 0.0001)
    assertFalse(saDCEntity.isQuantityGapBalanced);
  }
  
  @Test
  def gapInStoreCascadesToDCAndArticle {
    val supplierAssignmentStoreEntity = new SAStoreEntity(0, null, 0)
    supplierAssignmentStoreEntity._quantityGap = 2f
    
    
    val supplierAssignmentStoreEntity1 = new SAStoreEntity(0, null, 0)
    supplierAssignmentStoreEntity1._quantityGap = -4f
    val dcNumber = 100;
    val saDCEntity = new SADCEntity(dcNumber)
    val saDCEntitySecondStore = new SADCEntity(dcNumber)
    
    
    
    saDCEntity addStore supplierAssignmentStoreEntity
    saDCEntity addStore supplierAssignmentStoreEntity1
    saDCEntitySecondStore addStore supplierAssignmentStoreEntity
    
    assertEquals(saDCEntity.quantityGap, 0f, 0.0001)
    assertFalse(saDCEntity.isQuantityGapBalanced);
    assertTrue(saDCEntitySecondStore.isQuantityGapBalanced);
    val supplierAssignmentArticle= new SAArticleEntity(0,0,0,0,0,null,null,"")
    assertEquals(saDCEntity.quantityGapForDisplay(),-4,0.0001)
    supplierAssignmentArticle.dcList+=saDCEntity
    supplierAssignmentArticle.dcList+=saDCEntitySecondStore
    
    assertFalse(supplierAssignmentArticle.isQuantityGapBalanced())
    assertEquals(supplierAssignmentArticle.quantityGapForDisplay(),-4,0.0001)
    assertEquals(supplierAssignmentArticle.quantityGap,0,0.0001)
  }
  @Test
  def gapInStoreCascadesToDCAndArticleBalanced {
    val supplierAssignmentStoreEntity = new SAStoreEntity(0, null, 0)
    supplierAssignmentStoreEntity._quantityGap = 0f
    val dcNumber = 100;
    val saDCEntity = new SADCEntity(dcNumber)
    saDCEntity addStore supplierAssignmentStoreEntity
    assertEquals(saDCEntity.quantityGap, 0f, 0.0001)
    assertTrue(saDCEntity.isQuantityGapBalanced);
    val supplierAssignmentArticle= new SAArticleEntity(0,0,0,0,0,null,null,"")
    supplierAssignmentArticle.dcList+=saDCEntity
    assertTrue(supplierAssignmentArticle.isQuantityGapBalanced())
    
  }
  
  @Test
  def gapInStoreCascadesToDCBalanced {
    val supplierAssignmentStoreEntity = new SAStoreEntity(0, null, 0)
    supplierAssignmentStoreEntity._quantityGap = 4f
    val dcNumber = 100;
    val saDCEntity = new SADCEntity(dcNumber)
    saDCEntity addStore supplierAssignmentStoreEntity
    assertEquals(saDCEntity.quantityGap, 0f, 0.0001)
    assertTrue(saDCEntity.isQuantityGapBalanced);
  }
  

}