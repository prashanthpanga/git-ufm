package net.metrosystems.ufm.supplierassignment.entity

import java.util.Date
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.StateChange
import scala.collection.mutable.ListBuffer
import java.lang.{Boolean => JBoolean}
import net.metrosystems.ufm.common.calc.ArtVarGeb

 /**
  * Entity for exchangeable Articles (in-Memmory)   
  */
@serializable
case class SuppAssArtExEntity ( var sortGrpNr:    Int
							    , var art_no: Int
								, var art_bez: String
								, var sorten_text: String
								, var varnr: Int
								, var gebi_nr: Int
								, var dcmoq:    Float = 0f
								, var dcMoqFactor:Boolean =false
								, var availableStock: Float = 0f
								, var existingStoreQuantity: Float = 0f
								, var allocatedStorewish: Float = 0f
								, var selected: Boolean = false
								, var dcEntity: EXDCEntity =  EXDCEntity(0)
								, var hierLFD: Int = 0 ) 
   								extends Persistable[SuppAssArtExEntity] with StateChange{
  
	val tablename = ""

  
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
    
    var subSys = 0
	var sortText = ""
	var sizeText = ""
	var promotion = ""
	var cbb = 0
     
} // end of StockAssignExchangeArtEntity



@serializable
case class EXDCEntity(
  var dcNr: Int,
  var stEntities: ListBuffer[EXStoreEntity] = new ListBuffer() 
  ) 
  
  
@serializable
case class EXStoreEntity(
  var hierLFD: Int
  )   
  
 /**
  * Selected Article Entity Information to display in Article Exchange Dialog.  
  */
@serializable
case class SelExArticleDisplayEntity (
              var _sortgroup: Int			, 
			var _artNo: Int
			, var _varNo: Int
			, var _bundleNo : Int
      , var _sortText : String
      , var _sizeText : String
      , var _subSys : Int
			, var _articleDesc : String
      , var _cbb : Int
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
  
  def subSys =  _subSys
  def subSys_=(i: Int): Unit = {    
    _subSys = i
  }
  
  def cbb =  _cbb
  def cbb_=(i: Int): Unit = {    
    _cbb = i
  }
  
  def sortText =  _sortText
  def sortText_=(s: String): Unit = {    
    _sortText = s
  }
  
  def sizeText =  _sizeText
  def sizeText_=(s: String): Unit = {    
    _sizeText = s
  }
	
	//var subSys = 0
	//var sortText = ""
	//var sizeText = ""
	var promotion = ""
	//var cbb = 0
}
  