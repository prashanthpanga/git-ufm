package net.metrosystems.ufm.stockorder.entity

import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ArrayBuffer
import scala.math.BigDecimal.int2bigDecimal
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.{StateChange, StateChangeType}
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.mutable.ListBuffer

@serializable
case class StkOrdArticleEntity(	var artNr:    Int,
                                var varNr:    Int,
                                var gebiNr:   Int,
                                var sortGrp:  Int,
                                var subSysNr: Int,
                                var merchGrp: String,
                                var cbb:      Int,
                                var artDesc:  String,
                                var sortText: String,
                                var fullsortText: String,
                                var sizeText: String,
                                var isKg:     Boolean,
                                var projektId:    Long,
                                var assortName: String,
                                var projektartikelId: Int = 0,
                                var validFrom: Option[Date]=None   ,
                                var validTo:   Option[Date]=None   ,                              
                                var suppEntities: ArrayBuffer[StkOrdSupplierEntity] =  ArrayBuffer[StkOrdSupplierEntity] (),
                                var dcEntities: ArrayBuffer[StkOrdDCEntity] =  ArrayBuffer[StkOrdDCEntity] (),
                                var liValidityPeriod: ArrayBuffer[ValidityEntity] =  ArrayBuffer[ValidityEntity] ()
				) extends Persistable[StkOrdArticleEntity] with StateChange {
  
  val tablename = ""
  private  var _qty     = 0F   
  private  var _price:BigDecimal   = 0
  
  private  var _ordNr   = 0L
  private  var _tid     = 0L
  private  var _vorbestXdId     = 0L
  private  var _vorbestArtXdId     = 0L
  private  var _ordStat = ""   
  private var _isOrderExists = false  
  var mrp:Float = 0
  var vat:Float = 0
  var EK_MWST:Int = 0
  var hsn:String = null
  var cGST:Float = 0
  var sGST:Float = 0
  var iGST:Float = 0
  var cess:Float = 0
  var vkGebiNr: Int = 0
  var validFrom_MD = new Date() //UFM-457
  var isArtModified = false //UFM-457
  var oldOrdersOrdDatToUpdate = ListBuffer[String]()
  
   def avg = new ArtVarGeb(artNr, varNr, gebiNr) 
   def avgWithSalesBundle = ArtVarGeb(artNr, varNr, vkGebiNr)
    
 /** To set the required change type */
  override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state		
  }//end of setChangeType

 
  /**
   * To know whether any order is add/update.
   * @return true - if add/updated, false otherwise.
   */
  def isModifed() : Boolean = {  	
  	var isModified = false
  	dcEntities.foreach( dcEle => {
  	    dcEle.delDayEntities.foreach(ddEle =>  {
  	      isModified = (ddEle.ordEntities.view.filter(_.getChangeType == StateChangeType.UPDATE).size > 0 )
  	      if(!isModified)isModified = (ddEle.ordEntities.view.filter(_.getChangeType == StateChangeType.ADD).size > 0 )
  	      if(isModified) return isModified  
  	    } )// end of DelDay  loop
  	    })  // end of DC loop
  	isModified  	  
  }//end of isStoreUpdated
  
  def resetStageChange() = {
    dcEntities.foreach(_.delDayEntities.foreach(_.ordEntities.foreach(_.setChangeType(StateChangeType.NONE))))
  }
	
 	def ordQty = _qty
	def ordQty_=(value: Float): Unit = {		
		_qty = value
	}   
  
 	def ordPrice = _price
	def ordPrice_=(value: BigDecimal): Unit = {		
		_price = value
	}   

  	def ordNumber = _ordNr
	def ordNumber_=(value: Long): Unit = {		
		_ordNr = value
	}   
	
 	
   	def ordStatus = _ordStat
	def ordStatus_=(value: String): Unit = {		
		_ordStat = value
	}   

   	def tid = _tid
	def tid_=(value: Long): Unit = {		
		_tid = value
	}   

   	def vorbestArtXdId = _vorbestArtXdId
	def vorbestArtXdId_=(value: Long): Unit = {		
		_vorbestArtXdId = value
	}
   	
   	
    def vorbestXdId = _vorbestXdId
	def vorbestXdId_=(value: Long): Unit = {		
		_vorbestXdId = value
	}
   	  	

   	def isOrderExists = _isOrderExists
	def isOrderExists_=(value: Boolean): Unit = {		
		_isOrderExists = value
	}   
   	
   	
}//end of class


@serializable 
case class ValidityEntity( var from : Option[Date]=None   ,
                           var to:    Option[Date]=None   			    
)