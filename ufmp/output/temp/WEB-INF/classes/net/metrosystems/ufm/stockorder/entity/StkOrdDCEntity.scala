package net.metrosystems.ufm.stockorder.entity

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer

import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.{StateChange, StateChangeType}

@serializable
case class StkOrdDCEntity(var dcSuppNr:    Int,
						  var dcName:      String,	
						  var moq: 		   Float,
						  var remQty:      Float,
						  var onOrdQty1:    Float,
						  var onOrdQty3:    Float,
  				  		  var factor: 	   Boolean,
  				  		  var hierLfd:     Int = 0,
  				  		  var salesLineNr:     Int = 0,  				  		  
  				  		  var delDayEntities:      ListBuffer[StkOrdDelDayEntity] = new ListBuffer()
						  	
    ) extends Persistable[StkOrdDCEntity] with StateChange{
  
  val tablename = ""
    
  /** 
   * To set the required change type 
   */
  override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state		
  }//end of setChangeType
  
  /**
   * To set the change type to None for the parent as well as for all its child's (both dc, delivery day and orders lists)
   * Generally this will be used when you save individual article entity.
   */
  def doResetChangeType(): Unit = {
  	this.resetChangeType  	
  	delDayEntities.foreach(_.resetChangeType)
  	
  	/* Reset the change type of order entities */
  	delDayEntities.foreach(delDayEnt => delDayEnt.ordEntities.foreach(ordEnty =>ordEnty.setChangeType(StateChangeType.NONE)))
  	
  }//end of doResetChangeType  
	
}//end of class


