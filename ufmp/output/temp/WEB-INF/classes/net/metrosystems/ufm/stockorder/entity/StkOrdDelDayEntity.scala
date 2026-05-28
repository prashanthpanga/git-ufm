package net.metrosystems.ufm.stockorder.entity

import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ArrayBuffer
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.{StateChange, StateChangeType}
import scala.math.BigDecimal

@serializable
case class StkOrdDelDayEntity(var delDay: Date,
                              var ordEntities: ArrayBuffer[StkOrdOrderEntity] =  ArrayBuffer[StkOrdOrderEntity] ()
    ) extends Persistable[StkOrdDelDayEntity] with StateChange{
  
  var _newOrdersQuantity: Float	= 0 
  var _exportedOrdersQuantity: Float = 0 
	

  val tablename = ""
	/** To set the required change type */
	override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state		
  }//end of setChangeType
  
  def newOrdersQuantity = _newOrdersQuantity
   var _dcSupNo:Int=0
  def dcSupNo=_dcSupNo
  
  def dcSupNo_=(q:Int):Unit={
    _dcSupNo=q
  }

  def newOrdersQuantity_=(q: Float) : Unit = {
	  _newOrdersQuantity = q
  } 
  
  def exportedOrdersQuantity = _exportedOrdersQuantity
	
  def exportedOrdersQuantity_=(q: Float) : Unit = {
  	  _exportedOrdersQuantity = q
  } 
  
}//end of class