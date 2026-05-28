package net.metrosystems.ufm.ordermaintenance.stocdist.entity

import java.lang.{Boolean => JBoolean}
import scala.annotation.serializable
import scala.math.abs
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import scala.collection.mutable.ListBuffer

/**
 * An entity which holds store information.
 */
@serializable
case class OMSDStoreEntity (   var sid : Int
							 , var storeName  : String
							 ,var BC : Int =0
							 , var salesOrdNo : Long
							 , var promoted   : JBoolean
    						 , var orgDistQty  : Float
    						 , var distQty1  : Float
    						 , var distQty2  : Float
    						 , var distQty3  : Float
    						 , var distQty4  : Float 
    						 , var legacyId : Long   
    						 , var distUpdStatus: String //zb_bkz_vertailllung.status
    						 , var hier_lfd: Int = -1
    						 , var tid: Long = -1l
    						 , var tid_lief: Long = -1l
                 , var orderNo:Long = -1l
    						 ) extends StateChange {
  
 
  
   
  var _distQtytemp:Float = 0f
  def distQtytemp = _distQtytemp
  def distQtytemp_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _distQtytemp = f
  }
  def distQty = (distQty1 + distQty2 + distQty3 + distQty4)
  def distQty_=(f: Float) = { clearQtys(); distQty1 = abs(f) }

  def clearQtys() = { distQty1 = 0f; distQty2 = 0f; distQty3 = 0f; distQty4 = 0f }
  
  var _currDist:Float = 0f
  def currDist = _currDist
  def currDist_=(f: Float) = {  _currDist = abs(f) }
  
  var _currDisttemp:Float = 0f
  def currDisttemp = _currDisttemp
  def currDisttemp_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _currDisttemp = abs(f)
  }
  
  private  var _maxSplitAtArtLevel      = 0
  private  var _isSplitAllowed: Boolean = false
  private  var _storeStock                    = 0f
  private  var _divQty                    = 0f
  private  var _blockingCode              = 0
  private var _storeShare: Float = _
  private var _storeDistPercentage: Float = _
  
  var standardSales = 0f
  var promoSales = 0f
  var openOrdersToday = 0f
  var openOrdersFuture = 0f
  
  def blockingCode = _blockingCode
  def blockingCode_=(value: Int): Unit = {
    _blockingCode = value
  }
  
      /** To get/set the required maxSplitAtArtLevel  */
 	def maxSplitAtArtLevel = _maxSplitAtArtLevel
	def maxSplitAtArtLevel_=(value: Int): Unit = {		
		_maxSplitAtArtLevel = value
	} 
  
  
  
      /** To get/set the required split allowed or not   */
 	def isSplitAllowed = _isSplitAllowed
	def isSplitAllowed_=(bln: Boolean): Unit = {		
		_isSplitAllowed = bln
	}   
  
  	/** To get/set the required storeStock  */
  	def storeStock = _storeStock
	def storeStock_=(value: Float): Unit = {		
		_storeStock= value
	}   	
 	
   	/** To get/set the required divQty  */
  	def divQty = _divQty
	def divQty_=(value: Float): Unit = {		
		_divQty= value
	}
    
  def getStoreShare = _storeShare
  def setStoreShare_=(value: Float): Unit = {
    _storeShare = value
  }
  
  def getStoreDistPercentage = _storeDistPercentage
  def setStoreDistPercentage_=(value: Float): Unit = {
    _storeDistPercentage = value
  }

  def setSplitValues(stEnty: OMSDStoreEntity) = {
    this.distQty1_=(stEnty.distQty1); this.distQty2_=(stEnty.distQty2)
    this.distQty3_=(stEnty.distQty3); this.distQty4_=(stEnty.distQty4);
    this.setChangeType(StateChangeType.UPDATE)
  } 	
 	
  /**
   * If change type is updated and tid is -1 then this record should be treated as ADD
   * This has to be inserted in distribution table.
   */
  override def getChangeType() = {
    if(this.changeType == StateChangeType.UPDATE && this.tid < 0) {
      this.resetChangeType; this.setChangeType(StateChangeType.ADD)
    } 
    
    this.changeType
  }//end of getChangeType
  
  
  /**
   * This will be called to set the existing values of a store
   * Note: To get the existing store from DB, this will be called.
   */
  def setRequiredValues(arg: ListBuffer[OMSDStoreEntity]) {
    arg.headOption match {
      case Some(st) => {
        this.maxSplitAtArtLevel_=(st.maxSplitAtArtLevel)
        this.isSplitAllowed_=(st.isSplitAllowed)
        this.storeStock_=(st.storeStock)
      }
      case None => /* Nothing to do */
    }
  }  
  
}//end of class