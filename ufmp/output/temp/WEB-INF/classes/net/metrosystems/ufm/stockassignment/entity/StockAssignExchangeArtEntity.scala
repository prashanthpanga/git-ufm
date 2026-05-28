package net.metrosystems.ufm.stockassignment.entity

import java.util.Date
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.StateChange
import scala.collection.mutable.ListBuffer
import java.lang.{Boolean => JBoolean}
import net.metrosystems.ufm.common.calc.ArtVarGeb

@serializable
case class StockAssignExchangeArtEntity (
									 var sortGrpNr:    Int
									,var art_no: Int
									, var art_bez: String
									, var sorten_text: String
                  , var fullsortText: String
									, var varnr: Int
									, var gebi_nr: Int
									, var subsysNumber:Int				
									,var sizeText:String
									,var contentBuyingBundle:Int
									, var dcmoq:    Float = 0f
									, var dcMoqFactor:Boolean =false
									, var availableStock: Float = 0f
									, var allocatedStock: Float = 0f
									, var selected: Boolean = false
									, var dcEntity: EXDCEntity =  EXDCEntity(0,0,0,0)
									, var hierLFD: Int = 0
									) 
    								extends Persistable[StockAssignExchangeArtEntity] with StateChange{
  
  var artStockOrds: ListBuffer[StockOrderEntity] = new ListBuffer()
	val tablename = ""
	var kgPiece:Int = 0
  var _tempAllocatedStock =0f
  def tempAllocatedStock=_tempAllocatedStock
  def tempAllocatedStock_=(s:Float): Unit ={
    _tempAllocatedStock=s;
  }

	/** To set the required change type */
	override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state }//end of setChangeType
  
    def avg = new ArtVarGeb(art_no, varnr, gebi_nr) 
     private  var _oldestDelDay:Date      = _
    
        /** To get/set the required delDay1  */
 	def oldestDelDay = _oldestDelDay
	def oldestDelDay_=(value:Date): Unit = {		
		_oldestDelDay = value
	}      
     
   var stWish       = 0f
   var bbdQty = 0f
   var dist_Qty = 0f
   var bbdDate:Date =_
   var canExcahnge =false
   var ufmStock = 0f
   var _reqPerc =0f
    def reqPerc =  _reqPerc
  def reqPerc__=(f: Float): Unit = {   
    _reqPerc = f
  }
   
      
} // end of StockAssignExchangeArtEntity



@serializable
case class EXDCEntity(
  var artNr:Int,
  var varNr:Int,
  var gebiNr:Int,
  var dcNr: Int,
  var stEntities: ListBuffer[EXStoreEntity] = new ListBuffer() 
  ) 
  
  
@serializable
case class EXStoreEntity(
  var hierLFD: Int
  )   
  
 /**
  * Stock Assign selected article for display in Exchange article dialogue 
  */
@serializable
case class SelExArticleDisplayEntity (
              var _sortgroup: Int
			, var _artNo: Int
			, var _varNo: Int
			, var _bundleNo : Int
			,var _subsysNumber:Int
			,var _sizeText:String
			,var _sortText:String
      ,var _fullsortText: String
			,var _contentBuyingBundle:Int			
			, var _articleDesc : String
			, var _dcNo: Int 			
			, var _storeQty : Float
			, var _dcmoq: Float
			, var _dcOrderFactor : JBoolean
			, var _avlStock : Float
			, var _qtyGap  : Float
		)   {
  
  	def sortgroup = _sortgroup
	def sortgroup_=(i: Int): Unit = {		
		_sortgroup = i
	}

  	def artNo =  _artNo
    def artno_=(i: Int): Unit = {       
        _artNo = i
    }	
	
	def varNo  =  _varNo
	def varno_=(i: Int): Unit = {		
		_varNo = i
	}
	
	def bundleNo =  _bundleNo
	def bundleNo_=(i: Int): Unit = {		
		_bundleNo = i
	}
	
	def articleDesc =  _articleDesc
	def articleDesc_=(s: String): Unit = {		
		_articleDesc = s
	}
	
	def dcNo =  _dcNo
	def dcNo_=(i: Int): Unit = {		
		_dcNo = i
	}	
	def subsysNumber=_subsysNumber
	def subsysNumber_=(i:Int): Unit ={
	  _subsysNumber=i;
	}
	def sortText=_sortText
	def sortText_=(s:String): Unit ={
	  _sortText=s;
	}
  def fullsortText=_fullsortText
  def fullsortText_=(s:String): Unit ={
    _fullsortText=s;
  }
	def sizeText=_sizeText
	def sizeText_=(s:String): Unit ={
	  _sizeText=s;
	}
	
	def contentBuyingBundle=_contentBuyingBundle
	def contentBuyingBundle_=(cbb:Int):Unit={
	  _contentBuyingBundle=cbb
	}
	
	def wishQty =  _storeQty
	def storeQty_=(f: Float): Unit = {		
		_storeQty = f
	}	

	def dcmoq =  _dcmoq
	def dcmoq_=(f: Float): Unit = {		
		_dcmoq = f
	}
	
	def dcOrderFactor =  _dcOrderFactor
	def dcOrderFactor_=(b: JBoolean): Unit = {		
		_dcOrderFactor = b
	}
	
	def avlStock =  _avlStock
	def avlStock_=(f: Float): Unit = {		
		_avlStock = f
	}
	def qtyGap =  _qtyGap
	def qtyGap_=(f: Float): Unit = {		
		_qtyGap = f
	}
}
  