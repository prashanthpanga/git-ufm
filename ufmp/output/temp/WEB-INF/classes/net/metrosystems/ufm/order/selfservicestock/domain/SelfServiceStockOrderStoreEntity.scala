package net.metrosystems.ufm.order.selfservicestock.domain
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
case class  SelfServiceStockOrderStoreEntity (   var sid : Int
               , var storeName  : String
               , var salesOrdNo : Long
               , var promoted   : JBoolean
               , var orgDistributedQuantity  : Float
               , var distributedQuantity1  : Float
               , var distributedQuantity2  : Float
               , var distributedQuantity3  : Float
               , var distributedQuantity4  : Float 
               , var legacyId : Long   
               , var distributionUpdateStatus: String //zb_bkz_vertailllung.status
               , var hier_lfd: Int = -1
               , var tid: Long = -1l
               , var tid_lief: Long = -1l
                 ) extends StateChange {

  def distributedQuantity = (distributedQuantity1 + distributedQuantity2 + distributedQuantity3 + distributedQuantity4)
  def distributedQuantity_=(f: Float) = { clearQuantities(); distributedQuantity1 = abs(f) }

  def clearQuantities() = { distributedQuantity1 = 0f; distributedQuantity2 = 0f; distributedQuantity3 = 0f; distributedQuantity4 = 0f }
  
  private  var _maxSplitAtArtLevel      = 0
  private  var _isSplitAllowed: Boolean = false
  private  var _storeStock                    = 0f
  private  var _divQty                    = 0f
  
  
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

  def setSplitValues(stEnty: SelfServiceStockOrderStoreEntity) = {
    this.distributedQuantity1_=(stEnty.distributedQuantity1); this.distributedQuantity2_=(stEnty.distributedQuantity2)
    this.distributedQuantity3_=(stEnty.distributedQuantity3); this.distributedQuantity4_=(stEnty.distributedQuantity4);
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
  def setRequiredValues(arg: ListBuffer[SelfServiceStockOrderStoreEntity]) {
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

  
