package net.metrosystems.ufm.stockassignment.entity

import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.base.util.StateChangeType
import java.lang.{Boolean => JBoolean}
import net.metrosystems.base.util.StateChange

@serializable
case class StockAssignStoreEntity (
	var _dcNumber : Int
	,var _sid : Int
	,var _fixed : Boolean
	,var _storeName : String    						 
	,var _wishQty1 : Float
	,var _wishQty2 : Float
	,var _wishQty3 : Float
	,var _wishQty4 : Float    						 
	,var _assQty1  : Float
	,var _assQty2  : Float
	,var _assQty3  : Float
	,var _assQty4  : Float    						 
	,var _quantityGap   : Float
	,var hier_lfd: Int = -1
	,var tid: Int = -1
	,var tid_lief: Int = -1
	,var stOrdArtId: Int
	,var _storeStock: Float) extends Persistable[StockAssignStoreEntity] with StateChange {

  val tablename=""
  var akt_menge = 0f
  var standardSales = 0f 
  var promoSales = 0f 
  var openOrdersToday = 0f 
  var openOrdersFuture = 0f
  	
  var _wishQty : Float = 0f	
  var _assTempQty:Float = 0f
  var _assQty  : Float = 0f
  var isStoreQtychanged = false
  
  
  private var _storeOrdNum = 0L
  
  private var _artDistPerct = 0f
    
  var sperrStatus = -1
  private var _storeDistPercentage:Float = _
  
  def getStoreDistPercentage = _storeDistPercentage
  def setStoreDistPercentage_=(value: Float): Unit = {
    _storeDistPercentage = value
  }
  
  def storeOrdNum = _storeOrdNum
  def storeOrdNum_=(i: Long): Unit = {		
	_storeOrdNum = i
  }    
  

  def artDistPerct = _artDistPerct
  def artDistPerct_=(f: Float): Unit = {		
	_artDistPerct = f
  }    
  
  
  
  def dcNumber = _dcNumber
  def dcNumber_=(i: Int): Unit = {		
		_dcNumber = i
	}
  
	def sid = _sid
	def sid_=(i: Int): Unit = {		
		_sid = i
	}
	
	def fixed = _fixed
	def fixed_=(b: JBoolean): Unit = {
		_fixed = b
	}
	
  def storeName = _storeName
  def storeName_=(s: String): Unit = {
		_storeName = s
	}
  
  def wishQty = _wishQty
  def wishQty_=(f: Float): Unit = {
		_wishQty = f
	}
  
  def assQty = _assQty
  def assQty_=(f: Float): Unit = {
		setChangeType(StateChangeType.UPDATE)
		_assQty = f
	}
  
  def assTempQty = _assTempQty
  def assTempQty_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _assTempQty = f
  }
  
  def quantityGap = _quantityGap
  def quantityGap_=(f: Float): Unit = {
		_quantityGap = f
	}    	
  
  def storeStock = _storeStock
  def storeStock_=(f: Float): Unit = {
		_storeStock = f
  }

  
  /**
	 * To set the calculation fields related to the store
	 */
	def evaluateCalcFields(): Unit = {
		/* To set it for dcs */
		_wishQty = (_wishQty1 + _wishQty2 + _wishQty3 + _wishQty4)
		_assQty  = (_assQty1 + _assQty2 + _assQty3 + _assQty4)		
		_quantityGap =  (_assQty - _wishQty)			
	}	
  
  
  def wishQty1 = _wishQty1
  def wishQty1_=(f: Float): Unit = _wishQty1 = f
  def wishQty2 = _wishQty2
  def wishQty2_=(f: Float): Unit = _wishQty2 = f
  def wishQty3 = _wishQty3
  def wishQty3_=(f: Float): Unit = _wishQty3  = f  
  def wishQty4 = _wishQty4
  def wishQty4_=(f: Float): Unit = _wishQty4 = f
	
  def assQty1 = _assQty1
  def assQty1_=(f: Float): Unit = _assQty1 = f
  def assQty2 = _assQty2
  def assQty2_=(f: Float): Unit = _assQty2 = f
  def assQty3 = _assQty3
  def assQty3_=(f: Float): Unit = _assQty3 = f  
  def assQty4 = _assQty4
  def assQty4_=(f: Float): Unit = _assQty4 = f
  
  
    private var _exArtTempWishQty = 0f
	def exArtTempWishQty = _exArtTempWishQty
	def exArtTempWishQty_=(f: Float): Unit = {		
		_exArtTempWishQty = f
	}  
  
  
  
}//end of class