package net.metrosystems.ufm.supplierassignment.entity

import java.lang.{ Boolean => JBoolean }
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import scala.collection.mutable.ListBuffer
import scala.collection.immutable.HashMap
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.Component

@serializable
case class SAOrderEntity extends StateChange {

  var orderType: String = ""
  var supplierName = ""
  var supplierMoq = 0f
  var supplierOrderFactor: JBoolean = false
  var tid = 0l //To identify the record
  var tid_lief = 0l //To identify the record
  var _isDSDSelected: JBoolean = false
  var isAllDSDSelected: Boolean = false
  var sid = 0l
  var storeHlfd = 0
  var mdlsStatus = ""
  var storeStatus = ""
  var ordStatus = ""
  var _bubp_ukz = 0f
  var _is_Bubp_Chng = false
  //Article or DC or Store level
  var levelMode: String = ""
  
  var palFactor:String=""
  
  var prevPal:String=""
  
  var nextPal:String=""

  //Split is not required
  /*var _akt_menge1 = 0f //AKT_MENGE_1
 var _akt_menge2 = 0f //AKT_MENGE_2
  var _akt_menge3 = 0f //AKT_MENGE_3
  var _akt_menge4 = 0f //AKT_MENGE_4
*/
  var _orderNo = ""
  var _supplierNo = 0
  var _bubp: Float = 0f
  var _quantityGap = 0f
  var _orderQuantity = 0f
  var _isSelected: JBoolean = false
  var goodsReceivedQuantity = 0f
  var remainingQuantity = 0f
  var dbStockQuantity = 0f
  // used in only Add Stock operation 
  var tempRemainingQuantity = 0f
  var ordArtStatus = ""
  var mmsBubp = 0f
  
  var isPAxdSupp = false

  var tabIndexValue = 0

  def orderQuantity = _orderQuantity

  def orderQuantity_=(qty: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _orderQuantity = qty
  }

  def bubp = _bubp

  def bubp_=(price: Float): Unit = {
    _is_Bubp_Chng = true
    _bubp = price
  }
    
  /*UFM-461*/ 
  var _oldBubp: Float = 0f
   def getOldBubp = _oldBubp
   def setOldBubp_=(price: Float): Unit = {
    _oldBubp = price
  } 
  
 /* To get/set the BUBP Permanent Status: UFM-457  */
  var _isBUBPPerm:JBoolean = false
  def getBUBPPerm = _isBUBPPerm
  def setBUBPPerm_=(b: JBoolean): Unit = {
    _isBUBPPerm = b
  } 
  
  var _isBUBPToCB:JBoolean = false
  def getBUBPToCB = _isBUBPToCB
  def setBUBPToCB_=(b: JBoolean): Unit = {
    _isBUBPToCB = b
  }
  
  def quantityGap = _quantityGap
  def quantityGap_=(f: Float): Unit = {
    _quantityGap = f
  }

  def supplierNo = _supplierNo

  def supplierNo_=(supplier: Int): Unit = {
    _supplierNo = supplier
  }

  def isSelected = _isSelected

  def isSelected_=(b: JBoolean): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _isSelected = b
  }

  def orderNo = _orderNo

  def orderNo_=(order: String): Unit = {
    _orderNo = order
  }

  def isDSDSelected = _isDSDSelected

  def isDSDSelected_=(b: JBoolean): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _isDSDSelected = b
  }

  /**Assign number based on order type*/
  def getOrderType(): Int = {
    orderType match {
      case "BBSU" | "DSD" => 1
      case "STOC" => 0
      case _ => -1
    }
  }

  /* def akt_menge1 = _akt_menge1
  def akt_menge1_=(f: Float): Unit = _akt_menge1 = f

  def akt_menge2 = _akt_menge2
  def akt_menge2_=(f: Float): Unit = _akt_menge2 = f
  def akt_menge3 = _akt_menge3
  def akt_menge3_=(f: Float): Unit = _akt_menge3 = f
  def akt_menge4 = _akt_menge4
  def akt_menge4_=(f: Float): Unit = _akt_menge4 = f*/

  /**
   * To set the calculation fields related to the store
   */
  //def evaluateCalcFields(): Unit = _ordQty = _akt_menge1 // + _akt_menge2 + _akt_menge3 + _akt_menge4)
  var _saOrderPalFacNr:Component =null
    def saOrderPalFacNr = _saOrderPalFacNr
  def saOrderPalFacNr_=(value: Component): Unit = {   
    _saOrderPalFacNr = value
  }
  /*prevPal*/
   var _saOrderPrevPal:Component =null
    def saOrderPrevPal = _saOrderPrevPal
  def saOrderPrevPal_=(value: Component): Unit = {   
    _saOrderPrevPal = value
  }
  /*nextPal*/
   var _saOrderNextPal:Component =null
    def saOrderNextPal = _saOrderNextPal
  def saOrderNextPal_=(value: Component): Unit = {   
    _saOrderNextPal= value
  }
}

 