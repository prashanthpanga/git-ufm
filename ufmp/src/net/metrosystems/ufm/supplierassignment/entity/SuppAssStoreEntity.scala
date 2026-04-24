package net.metrosystems.ufm.supplierassignment.entity

import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.base.util.StateChangeType
import java.lang.{Boolean => JBoolean}
import net.metrosystems.base.util.StateChange
import net.metrosystems.ufm.common.calc.ArtVarGeb

@serializable
case class SuppAssStoreEntity (var _dcNumber : Int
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
    						 ,var _qtyGap   : Float
    						 ,var hier_lfd: Int = -1
    						 ,var tid: Int = -1
    						 ,var tid_lief: Int = -1
    						 ,var marktBestellArtXdId: Int) extends Persistable[SuppAssStoreEntity] with StateChange {
  val tablename=""
     /**In part of Redesig - Added to find out records to update in New tables */
  var avg:ArtVarGeb = null
  	
  var _wishQty : Float = 0f	
  var _assQty  : Float = 0f
  
  private var _storeOrdNum = 0L
  
  private var _artDistPerct = 0f
    
  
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
//        setChangeType(StateChangeType.UPDATE)
		_wishQty = f
	}
  
  def assQty = _assQty
  def assQty_=(f: Float): Unit = {
//		setChangeType(StateChangeType.UPDATE)
		_assQty = f
	}
  
  def qtyGap = _qtyGap
  def qtyGap_=(f: Float): Unit = {
		_qtyGap = f
	}    	
  
  /**
	 * To set the calculation fields related to the store
	 */
	def evaluateCalcFields(): Unit = {
		/* To set it for dcs */
		_wishQty = (_wishQty1 + _wishQty2 + _wishQty3 + _wishQty4)
		_assQty  = (_assQty1 + _assQty2 + _assQty3 + _assQty4)		
		_qtyGap =  (_assQty - _wishQty)			
	}	
  
  
  def wishQty1 = _wishQty1
  def wishQty1_=(f: Float): Unit = { setChangeType(StateChangeType.UPDATE); _wishQty1 = f}
  def wishQty2 = _wishQty2
  def wishQty2_=(f: Float): Unit = { setChangeType(StateChangeType.UPDATE); _wishQty2 = f}
  def wishQty3 = _wishQty3
  def wishQty3_=(f: Float): Unit = { setChangeType(StateChangeType.UPDATE); _wishQty3 = f}  
  def wishQty4 = _wishQty4
  def wishQty4_=(f: Float): Unit = { setChangeType(StateChangeType.UPDATE); _wishQty4 = f}
	
  def assQty1 = _assQty1
  def assQty1_=(f: Float): Unit = { setChangeType(StateChangeType.UPDATE); _assQty1 = f}
  def assQty2 = _assQty2
  def assQty2_=(f: Float): Unit = { setChangeType(StateChangeType.UPDATE); _assQty2 = f}
  def assQty3 = _assQty3
  def assQty3_=(f: Float): Unit = { setChangeType(StateChangeType.UPDATE); _assQty3 = f}  
  def assQty4 = _assQty4
  def assQty4_=(f: Float): Unit = { setChangeType(StateChangeType.UPDATE); _assQty4 = f}
  
  
    private var _exArtTempWishQty = 0f
	def exArtTempWishQty = _exArtTempWishQty
	def exArtTempWishQty_=(f: Float): Unit = {		
		_exArtTempWishQty = f
	}  
  
  
  
}//end of class