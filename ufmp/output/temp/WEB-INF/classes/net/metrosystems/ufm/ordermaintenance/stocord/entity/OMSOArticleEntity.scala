package net.metrosystems.ufm.ordermaintenance.stocord.entity

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import scala.math.BigDecimal.double2bigDecimal

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants.STATUS_CLO
import net.metrosystems.base.web.RootAppConstants.STATUS_DEL
import net.metrosystems.base.web.RootAppConstants.STATUS_GRE
import net.metrosystems.base.web.RootAppConstants.STATUS_PRE_DEL
import net.metrosystems.base.web.RootAppConstants.STATUS_EXP
import net.metrosystems.base.web.RootAppConstants.STATUS_PR_UPD
import net.metrosystems.base.web.RootAppConstants.STATUS_QU_UPD
import net.metrosystems.base.web.RootAppConstants.STATUS_PR_QU_UPD
import net.metrosystems.base.web.RootAppConstants.STATUS_NOTIFIED
import net.metrosystems.base.web.RootAppConstants.STATUS_NOTIFY

import net.metrosystems.ufm.common.calc.ArtVarGeb

/**
 * An entity which holds article information.
 */
@serializable
case class OMSOArticleEntity (         var sgNr:Int 
								    ,var art: Int
                                    , var variant: Int
									, var gebi: Int
									, var desc: String
									, var phyQty: Float
									, var _ordQty: Float
									, var distQty: Float
									, var _price: Float
									, var moq: Float
									, var factor: Boolean
									, var subSys: Int
									, var projArtId:Int
									, var orgOrdQty: Float
									, var orgPrice: Float
									, var artStatus: String
									, var isSelected: Boolean = false 
									, var delDate: java.util.Date) extends StateChange {
  /* Prepare the avg object */
  def avg = new ArtVarGeb(art, variant, gebi)  
  var readGlue = new OMSOReadGlue(None)
  var mmsBubp:scala.Float       = 0f
  var merchGrp:String=""
  var sortText = ""
  var fullsortText= ""
  var sizeText = ""
  var cbb = 0
  var _pt = ""
  var promo=""
  var _suppNo=0
  var _newTid:Long =0
  var _newOrdNr:Long =0
  def ordQty = _ordQty
  var statusWWS:Int=0
  var isFromLocalSupMoq = false
  def ordQty_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _ordQty = if(f < 0f) 0f else f
  }
  
  var _ordQtytemp: Float=0f
  /** To get/set the ordQtytemp */
  def ordQtytemp = _ordQtytemp
  def ordQtytemp_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _ordQtytemp = if(f < 0f) 0f else f
  }
  var kgPiece : Int      = 0
  /** To get/set the KGPIECE value  */
  def getKgPiece = kgPiece
  def setKgPiece_= (value: Int): Unit = {   
    kgPiece = value
  }
 /** To get/set the required packing type  */
  def pt = _pt
  def pt_=(value: String): Unit = {   
    _pt = value
  }   
  def price = _price
  def price_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _price = if(f.equals(null) || f < 0f) 0f else f
  }
   
  def suppNo = _suppNo
  def suppNo_=(value: Int): Unit = {   
    if(desc!="")
     setChangeType(StateChangeType.UPDATE)
    _suppNo = value
  }   
  
  def  newTid=_newTid
  def newTid_=(value: Long): Unit = {   
    _newTid = value
  } 
  def  newOrdNr=_newOrdNr
  def newOrdNr_=(value: Long): Unit = {   
    _newOrdNr = value
  } 
  /* selected order dc number */
  var selDc: Option[Int] = None 
  
  lazy val _stores   =  readGlue.getStores(avg, selDc)  
   
  def stores = _stores
  def stores_=(lb: ListBuffer[OMSOStoreEntity]): Unit = {  
    _stores.clear()
    _stores.appendAll(lb)
  }
  
  def reloadStores():Unit = {
    _stores.clear()
    _stores.appendAll(readGlue.getStores(avg, selDc))
  }

  /* To get rem stock of an article */
  def remQty: Float = {
    var remQty = 0f
    phyQty.isNaN() match {
      case true => {
        remQty = (ordQty - distQty)
      }
      case _ => {
        remQty = (phyQty - distQty)
      }
    } //end of null check

    remQty
  }
    
  
  var filterEntySupNo: String = ""
  var filterEntySupName: String = ""

  def isOrdQtyUpdated: Boolean = !(_ordQty == orgOrdQty)

  def isPriceUpdated: Boolean  = !(_price == orgPrice)
  
  def isSelectable: Boolean = (!(List(STATUS_PRE_DEL, STATUS_DEL, STATUS_CLO).contains(artStatus)) &&  
                               !(List(StateChangeType.CLOSE, StateChangeType.DELETE).contains(changeType)))
  
  def isGRExists = (artStatus != null && artStatus.equalsIgnoreCase(STATUS_GRE))
  
  def isCLOExists = (artStatus != null && artStatus.equalsIgnoreCase(STATUS_CLO))
    
  def isOnlyPriceUpdated:Boolean  = ((artStatus.equalsIgnoreCase(STATUS_EXP) || artStatus.equalsIgnoreCase(STATUS_PR_UPD)|| artStatus.isEmpty()|| artStatus.equalsIgnoreCase(STATUS_NOTIFY))&& isPriceUpdated && !isOrdQtyUpdated)
  def isOnlyOrdQtyUpdated:Boolean = ((artStatus.equalsIgnoreCase(STATUS_EXP) || artStatus.equalsIgnoreCase(STATUS_QU_UPD) || artStatus.isEmpty()|| artStatus.equalsIgnoreCase(STATUS_NOTIFY)) && isOrdQtyUpdated && !isPriceUpdated)
  def isPrQtyUpdated:Boolean      = ((artStatus.equalsIgnoreCase(STATUS_EXP) && isPriceUpdated && isOrdQtyUpdated) || 
		  							 (artStatus.equalsIgnoreCase(STATUS_PR_UPD) && isOrdQtyUpdated) || (artStatus.isEmpty() && isOrdQtyUpdated && isPriceUpdated)||
		  							 (artStatus.equalsIgnoreCase(STATUS_QU_UPD) && isPriceUpdated)  || (artStatus.equalsIgnoreCase(STATUS_NOTIFY)&& isOrdQtyUpdated && isPriceUpdated)||
		  							 (artStatus.equalsIgnoreCase(STATUS_PR_QU_UPD) )    ) 
}//end of OMSOArticleEntity