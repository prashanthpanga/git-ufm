package net.metrosystems.ufm.stockorder.entity

import java.util.Date

import scala.annotation.serializable
import scala.math.BigDecimal.int2bigDecimal

import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.{StateChange, StateChangeType}

@serializable
case class StkOrdOrderEntity(var _ordNr:    Long,
							 var ordDay:   Date,
							 var delDay:   Date,
							 var _ordQty:   Float,
							 var _ufmPrice: BigDecimal,
							 var _ordStatus:   String,  // "NEW,EXP,UPD_QT,UPD_QT,GRE,CLO"
							 var suppNr: Int,
					  		 var bubp: 		BigDecimal,
                             var tid:		 Int = -1,
					  		 var vorbestXdId : Long	 = -1	     ,                            
					  		 var vorbestArtXdId: Long = -1		,
                             var sperrStat:      Int = -1,  // if sperr_stat!=0 then supplier is invalid                             
					  		 var suppEnty:StkOrdSupplierEntity = null,
					  		 var artEnty:StkOrdArticleEntity   = null,
					  		 var dcSperrStatus:      Boolean = false  // if sperr_stat!=0 then supplier is invalid  
    ) extends Persistable[StkOrdOrderEntity] with StateChange{

    val tablename = ""
      
    /* Getter and Setter methods for ordQty */	
    def ordQty = _ordQty 
	def ordQty_=(f: Float): Unit = {
		if(ordNr > 0) { setChangeType(StateChangeType.UPDATE) }
		else if(f > 0f || _ordQty != f){ 
		  setChangeType(StateChangeType.ADD)
		}
		_ordQty = f
	}
    
    var _ordQtytemp: Float=0f
  /** To get/set the ordQtytemp */
  def ordQtytemp = _ordQtytemp
  def ordQtytemp_=(f: Float): Unit = {
    if(ordNr > 0) { setChangeType(StateChangeType.UPDATE) }
    else if(f > 0f || _ordQtytemp != f){ 
      setChangeType(StateChangeType.ADD)
    }
    _ordQtytemp = f
  }
    
     var _dcSupNo:Int=0
  def dcSupNo=_dcSupNo
  
  def dcSupNo_=(q:Int):Unit={
    _dcSupNo=q
  }
    
   /* Getter and Setter methods for ufmPrice */	
    def ufmPrice = _ufmPrice 
	def ufmPrice_=(f: BigDecimal): Unit = {
		if(ordNr > 0 ) setChangeType(StateChangeType.UPDATE)
		else if(f > 0 || _ufmPrice != f) setChangeType(StateChangeType.ADD)
		_ufmPrice = f
	}    

    /* Getter and Setter methods for ordNr */	
    def ordNr = _ordNr
	def ordNr_=(nr: Long): Unit = {
		_ordQty = nr
	}
    
    /* Getter and Setter methods for ordStatus */	
    def ordStatus = _ordStatus
	def ordStatus_=(s: String): Unit = {
		_ordStatus = s
	}    
    
	/** To set the required change type */
	override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state		
  }//end of setChangeType
	
}//end of class