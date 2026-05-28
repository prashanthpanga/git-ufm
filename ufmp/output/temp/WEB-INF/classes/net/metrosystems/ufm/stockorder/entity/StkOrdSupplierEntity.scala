package net.metrosystems.ufm.stockorder.entity

import scala.annotation.serializable
import java.lang.{ Boolean => JBoolean }
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.{StateChange, StateChangeType}

@serializable
case class StkOrdSupplierEntity(var suppNr:         Int,
						  		var suppName:       String,
						  		var moq:            Float,
						  		var isMultiple:     Boolean,
						  		var palFactor:     String
						) extends Persistable[StkOrdSupplierEntity] with StateChange{
  val tablename = ""
  	/** To set the required change type */
	override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state		
  }//end of setChangeType
	
  /** To get/set the BUBP Permanent Status: UFM-457  */
  var _isBUBPPerm:JBoolean = false
  def getBUBPPerm = _isBUBPPerm
  def setBUBPPerm_=(b: JBoolean): Unit = {
    _isBUBPPerm = b
  }
  
  var _isBUBPToCB:JBoolean = false
  def getBUBPToCB = _isBUBPToCB
  def setBUBPToCB_=(b: JBoolean): Unit = {
    _isBUBPToCB = b
  }
  var isSUpMoqModified = false
  var isFromLocalSupMoq = false
  var isSupBubpModified = false
  var _supBubp:BigDecimal   = 0
  
  def setSupMoq_=(value: BigDecimal): Unit = {		
		moq = value.toFloat
	}
   
  def getSupBubp = _supBubp
  def setSupBubp_=(price: BigDecimal): Unit = {
    _supBubp = price
  }
  
  var _oldSupBubp: BigDecimal   = 0
   def getOldSupBubp = _oldSupBubp
   def setOldSupBubp_=(price: BigDecimal): Unit = {
    _oldSupBubp = price
  }
}//end of class


