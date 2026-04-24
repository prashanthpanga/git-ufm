package net.metrosystems.ufm.generalparameter.entity

import java.lang.{Boolean => JBoolean}
import scala.annotation.serializable
import net.metrosystems.base.web.RootApp
//HIER_LFD_SEND

@serializable 
case class SalesLineEntity (
    var id: Integer     //refers to RT_VL2.VL
  , var sl_id: Integer  //refers to ZB_VL.VL_ID
  , var isActive: JBoolean  
  , var isMGLSalesLine: JBoolean  
  , var _pseudoStore: Option[Any]
  , var canEdit: JBoolean 
  , var pseudoStHierNr: Integer = -1
  , var slHierNr:Int = 0
  , var superSLID:Int = 0) {
	
	def pseudoStore = { _pseudoStore }
	def pseudoStore_=(i: Option[Any]): Unit = {			
		_pseudoStore = i
	}

  var slName = ""

  /**
   * To decide whether the entity is changed by user or not.
   */
  def isChanged(dbEntity: SalesLineEntity): Boolean = {
    var result = false
    if ((dbEntity.isActive.booleanValue != this.isActive.booleanValue) ||
      (dbEntity.isMGLSalesLine.booleanValue != this.isMGLSalesLine.booleanValue) ||
      (dbEntity.pseudoStore != None && this.pseudoStore == None) ||
      (dbEntity.pseudoStore == None && this.pseudoStore != None)) {
      result = true
    } //end of change check

    if (!result && dbEntity.pseudoStore != None && this.pseudoStore != None) {
      var dbVal = dbEntity.pseudoStore.asInstanceOf[Option[Int]].get
      var thisVal = this.pseudoStore.asInstanceOf[Option[Int]].get
      if (dbVal != thisVal) result = true
    }

    result
  }//end of isEntityChanged	
  
  def isSubSalesLine = (superSLID !=0)
  def isMainSalesLine = (id == RootApp.vl)
}