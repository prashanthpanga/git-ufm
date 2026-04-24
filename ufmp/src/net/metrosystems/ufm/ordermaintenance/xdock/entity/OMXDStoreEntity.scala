package net.metrosystems.ufm.ordermaintenance.xdock.entity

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
case class OMXDStoreEntity (   var sid : Int
							 , var storeName  : String
							 , var salesOrdNo : Long
							 , var promoted   : JBoolean
    						 , var orgDistQty  : Float
    						 , var distQty1  : Float
    						 , var distQty2  : Float
    						 , var distQty3  : Float
    						 , var distQty4  : Float     						  
    						 , var distUpdStatus: String
    						 , var hier_lfd: Int = -1
    						 , var tid: Long = -1l
    						 , var tid_lief: Long = -1l
                 , var ordNo:Long =0l
                 , var dc: Int = -1
                 , var BC : Int =0
                 ,var ordStatus: String =""    //zb_bestullung.bestell_status
                 ,var distOrdStatus: String=""
                  //zb_bkz_vertililung.exprot_to_mdls 
) extends StateChange {

  def distQty = (distQty1 + distQty2 + distQty3 + distQty4)
  def distQty_=(f: Float) = { clearQtys(); distQty1 = abs(f) }

  def clearQtys() = { distQty1 = 0f; distQty2 = 0f; distQty3 = 0f; distQty4 = 0f }
  var sperrStatus = -1
  
  private var _maxSplitAtArtLevel = 0
  private var _isSplitAllowed: Boolean = false
  private var _storeStock = 0f
  private var _divQty = 0f
  private var _isIslandSt = false  //will be used to identify whether it is Island store or not
  private var _stGrId = -1
  var standardSales = 0f
  var promoSales = 0f
  var openOrdersToday = 0f
  var openOrdersFuture = 0f
  private var _storeShare: Float = _
  private var _storeDistPercentage: Float = _
  var distFlagWWS = 0
  var ordFlagWWS = 0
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
    _storeStock = value
  }

  /** To get/set the required divQty  */
  def divQty = _divQty
  def divQty_=(value: Float): Unit = {
    _divQty = value
  }

  /** To get/set the required isIslandSt  */
  def isIslandSt = _isIslandSt
  def isIslandSt_=(value: Boolean): Unit = {
    _isIslandSt = value
  }

  /** To get/set the required isIslandSt  */
  def stGrId = _stGrId
  def stGrId_=(value: Int): Unit = {
    _stGrId = value
  }
  
  
  def getStoreShare = _storeShare
  def setStoreShare_=(value: Float): Unit = {
    _storeShare = value
  }
  
  def getStoreDistPercentage = _storeDistPercentage
  def setStoreDistPercentage_=(value: Float): Unit = {
    _storeDistPercentage = value
  }
  
  
  def setSplitValues(stEnty: OMXDStoreEntity) = {
    this.distQty1_=(stEnty.distQty1); this.distQty2_=(stEnty.distQty2)
    this.distQty3_=(stEnty.distQty3); this.distQty4_=(stEnty.distQty4);
    this.setChangeType(StateChangeType.UPDATE)
  }

  /**
   * If change type is updated and tid is -1 then this record should be treated as ADD
   * This has to be inserted in distribution table.
   */
  override def getChangeType() = {
    if (this.changeType == StateChangeType.UPDATE && this.tid < 0) {
      this.resetChangeType; this.setChangeType(StateChangeType.ADD)
    }

    this.changeType
  }//end of getChangeType
  
  /**
   * This will be called to set the existing values of a store
   * Note: To get the existing store from DB, this will be called.
   */
  def setRequiredValues(arg: ListBuffer[OMXDStoreEntity]) {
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