package net.metrosystems.ufm.ordermaintenance.stocord

import scala.annotation.serializable
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants.STATUS_ADD
import net.metrosystems.base.web.RootAppConstants.STATUS_GRE
import net.metrosystems.base.web.RootAppConstants.STATUS_PRE_DEL
import net.metrosystems.base.web.RootAppConstants.STATUS_DEL
import net.metrosystems.base.web.RootAppConstants.STATUS_PR_UPD
import net.metrosystems.base.web.RootAppConstants.STATUS_QU_UPD
import net.metrosystems.base.web.RootAppConstants.STATUS_PR_QU_UPD
import net.metrosystems.base.web.RootAppConstants.STATUS_UPD
import net.metrosystems.base.web.RootAppConstants.UPDATE_MODE_OM
import net.metrosystems.base.web.RootAppConstants.UPDATE_MODE_PRICE
import net.metrosystems.base.web.RootAppConstants.UPDATE_MODE_QUANTITY
import net.metrosystems.base.web.RootAppConstants.UPDATE_MODE_PRICE_QUANTITY
import net.metrosystems.base.web.RootAppConstants.STATUS_DAT_UPD
import net.metrosystems.base.web.RootAppConstants.SEND_ORDER_MODE_OM
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOArticleEntity
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOCUDGlue
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.ufm.stockorder.entity.StkOrdSelectedFilterEntity
import net.metrosystems.ufm.ordermaintenance.stocord.comp.OMSOPanel
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity

/**
 * A util class which holds all the validations related to Order Maintenance.
 */
@serializable
class OMSOValidation(ms: OMScreen) {
  //val panel = panel
  val cudGlue = new OMSOCUDGlue()

  /**
   * If any article is in closed change type, first save the data to DB instead of calling supplier communication screen.
   */
  def isSendUpdRequired(omOrdEntyLi: ListBuffer[OMSOOrderEntity]): Boolean = {
    var isRequired: Boolean = true

    omOrdEntyLi.foreach(ordEle => {
      if (isRequired && ordEle.articles.filter(_.changeType == StateChangeType.CLOSE).size > 0) isRequired = false
    })

    isRequired
  } //end of isSendUpdRequired

  /**
   * To check whether the added article is having order qty or not, for zero qty add article save is not possible.
   */
  def isValidForSave(omOrdEntyLi: ListBuffer[OMSOOrderEntity]): Boolean = {
    var isRequired: Boolean = true
    omOrdEntyLi.foreach(ordEle => {
      if (isRequired && ordEle.articles.filter(art => ((art.changeType == StateChangeType.ADD || (art.artStatus != null && art.artStatus.equalsIgnoreCase(STATUS_ADD))) && art.ordQty <= 0)).size > 0) isRequired = false
    })

    isRequired
  } //end of isSendUpdRequired

  /**
   * To check whether any article is having GRE status for a given lis of orders
   * If GRE exists it is not valid for delete.
   */
  def isValidForDelete(omOrdEntyLi: ListBuffer[OMSOOrderEntity]): Boolean = {
    var isRequired: Boolean = true
    omOrdEntyLi.foreach(ordEle => {
      if (isRequired && ordEle.articles.filter(art => (art.isSelected && art.artStatus != null && art.artStatus.equalsIgnoreCase(STATUS_GRE))).size > 0) isRequired = false
    })

    isRequired
  } //end of isSendUpdRequired

  /**
   * To get the updated mode STATUS_PR_UPD/STATUS_QU_UPD/UPDATE_MODE_OM , based on the given list of orders
   * Note:- STATUS_PRE_DEL or STATUS_ADD will be considered as UPDATE_MODE_OM
   * If non of the modes are exists it will return empty string ("").
   */
  def getUpdateMode(omOrdEntyLi: ListBuffer[OMSOOrderEntity]): String = {
    var mode: String = ""
    omOrdEntyLi.foreach(ordEle => {
      val prUpdLi = ordEle.articles.filter(ele => ele.artStatus != null && !ele.artStatus.equals("") && ele.artStatus.equalsIgnoreCase(STATUS_PR_UPD))
      if (mode.trim.isEmpty && !prUpdLi.isEmpty) {
        mode = UPDATE_MODE_PRICE
      }

      val quUpdLi = ordEle.articles.filter(ele => ele.artStatus != null && !ele.artStatus.equals("") && ele.artStatus.equalsIgnoreCase(STATUS_QU_UPD))
      if (mode.trim.isEmpty && !quUpdLi.isEmpty) {
        mode = UPDATE_MODE_QUANTITY
      }

      val prQuUpdLi = ordEle.articles.filter(ele => ele.artStatus != null && !ele.artStatus.equals("") && ele.artStatus.equalsIgnoreCase(STATUS_PR_QU_UPD))
      if (mode.trim.isEmpty && !prQuUpdLi.isEmpty) {
        mode = UPDATE_MODE_PRICE_QUANTITY
      }

      val updLi = ordEle.articles.filter(ele => ele.artStatus != null && !ele.artStatus.equals("") && (ele.artStatus.equalsIgnoreCase(STATUS_PRE_DEL) || ele.artStatus.equalsIgnoreCase(STATUS_ADD)))
      if (mode.trim.isEmpty && !updLi.isEmpty) {
        mode = UPDATE_MODE_OM
      }
               

    })
         

    val delDayList = (omOrdEntyLi.filter(ord => ord.ordStatus.equals(STATUS_DAT_UPD)).size > 0)
    if (mode.trim.isEmpty && delDayList) mode = STATUS_DAT_UPD

    (List(UPDATE_MODE_PRICE, UPDATE_MODE_QUANTITY, UPDATE_MODE_OM, UPDATE_MODE_PRICE_QUANTITY, STATUS_DAT_UPD).contains(mode)) match {
      case true => mode = UPDATE_MODE_PRICE_QUANTITY
      case _ => /* Do Nothing*/
    }
    
    var ordList = omOrdEntyLi.filter(ord => (ord.articles.filter(ele=>ele.artStatus=="EXP" && ele.newOrdNr>0 && ele.suppNo>0).size > 0))
    
    if(ordList.size>0&&mode.equals("")){
      mode = SEND_ORDER_MODE_OM
    }

    mode
  } //end of getUpdateMode

  /**
   * Prepare the required orders  for the supplier communication screen
   */
  def prepareOrders(ordEntLi: ListBuffer[OMSOOrderEntity], selFLEnty: Option[OMFilterEntity]): ListBuffer[String] = {
    ordEntLi.foreach(ord => {
      log.debug("************ Ord No: " + ord.ordNo + " ***************************")
      ord.articles.foreach(artEnty => {
        log.debug("    art no:" + artEnty.avg + " --> " + artEnty.changeType)
      })
      log.debug("                                                               ")
    })

    val dtFmt = RootApp.dateFormat
    val liResult = new ListBuffer[String]
    val head = new StringBuffer()
    val orders = new StringBuffer()

    /* 
     * Prepare the orders for the multiple DC's.
     * If more than one dc exists set the dc parameter as blank
     * other wise set the dc number  as parameter.
     */

    head.append(selFLEnty.get.puar).append(",")
    head.append(RootApp.vl_HierLfd).append(",")
    head.append(RootApp.vl).append(",")
    head.append(selFLEnty.get.dcNo).append(",")
    if (selFLEnty.get.ordDay != null)
      head.append(dtFmt.format(selFLEnty.get.ordDay)).append(",")
    else head.append("EMPTY").append(",")

    if (selFLEnty.get.delDayFrom != null)
      head.append(dtFmt.format(selFLEnty.get.delDayFrom)).append(",")
    else head.append("EMPTY").append(",")

    if (selFLEnty.get.delDayUntil != null)
      head.append(dtFmt.format(selFLEnty.get.delDayUntil)).append(",")
    else head.append("EMPTY").append(",")

    if (selFLEnty.get.ordType != null)
      head.append(selFLEnty.get.ordType).append(",")
    else head.append("EMPTY").append(",")

    ordEntLi.foreach(ordEle => {
      orders.append(ordEle.ordNo).append(",")
    })

    /* deleting last character "," from the 	orders StringBuffer */
    if (orders != null && orders.length() > 0) { orders.deleteCharAt(orders.lastIndexOf(",")) }
    liResult.append(head.toString())
    liResult.append(orders.toString())

    liResult
  } // end of prepareOrders

  /**
   * To check whether the selected articles can be closed or not.
   * If the article is distributed and not yet exported that article cann't be closed.
   */
  def canCloseArticles(ordLi: ListBuffer[OMSOOrderEntity], target: AjaxRequestTarget): Boolean = {
    var result = true
    var hmOrdIdTid = HashMap[Int, Int]()
    /* Get the required mses from property files. */
    val ordNoMsg = ms.getKeyVal("omOrderNo"); val artNoMsg = ms.getKeyVal("omArtNo"); val msgTail = ms.getKeyVal("omCanNotClose")

    var prams: (ListBuffer[Int], ListBuffer[Int]) = (ListBuffer(), ListBuffer())
    ordLi.foreach(ord => {
      val cloArts = ord.articles.filter(art => { art.isSelected && (art.artStatus != null && art.artStatus != "EXP") && art.changeType != StateChangeType.ADD && art.distQty > 0 })
      if (!cloArts.isEmpty) {
        prams._1.append(ord.tid)
        prams._2.appendAll(cloArts.map(_.projArtId))
        hmOrdIdTid.put(ord.tid, ord.ordNo)
      }
    })

    prams._1.isEmpty match {
      case false => {
        var sbMsg = new StringBuffer("")
        val notExpArts = cudGlue.canDoOperationsOnArticles(prams, cudGlue.checkCloseQueryHead)
        var notExpMap = notExpArts.groupBy(_.tid_lief)
        notExpMap.foreach(ele => {
          val ordNoOpt = hmOrdIdTid.get(ele._1)
          if (ordNoOpt != None) {
            sbMsg.append(" " + ordNoMsg + ordNoOpt.get + " " + artNoMsg + " [" + ele._2.map(_.avg).mkString(", ") + "] ")
          }
        })

        if (sbMsg.length() > 0) {
          result = false
          sbMsg.append(" " + msgTail)
          ms.showInfoMsg(sbMsg.toString(), target)
        }
      }

      case true => /* Nothing to do.*/
    }

    result
  } //end of canCloseArticles

  /**
   * To check whether the  articles can be deleted/Pr_Upd/Qu_Upd or not.
   * If a GI exists for the article, then no Del/Pr_upd/Qu_upd allowed
   */
  def canDoDelPriceQtyUpdateOnArticles(ordLi: ListBuffer[OMSOOrderEntity], target: AjaxRequestTarget, mode: String): Boolean = {
    var result = true
    var hmOrdIdTid = HashMap[Int, Int]()
    /* Get the required mses from property files. */
    val ordNoMsg = ms.getKeyVal("omOrderNo"); val artNoMsg = ms.getKeyVal("omArtNo"); val msgTail = ms.getKeyVal("omCanNotDelPrQtyUpd")

    var prams: (ListBuffer[Int], ListBuffer[Int]) = (ListBuffer(), ListBuffer())
    ordLi.foreach(ord => {

      var reqArts: ListBuffer[OMSOArticleEntity] = ListBuffer()

      mode match {
        case STATUS_DEL => reqArts = ord.articles.filter(art => { art.isSelected && art.changeType != StateChangeType.ADD })
        case STATUS_PR_UPD => reqArts = ord.articles.filter(art => { art.changeType != StateChangeType.ADD && art.isPriceUpdated })
        case STATUS_QU_UPD => reqArts = ord.articles.filter(art => { art.changeType != StateChangeType.ADD && art.isOrdQtyUpdated })
      }

      if (!reqArts.isEmpty) {
        prams._1.append(ord.tid)
        prams._2.appendAll(reqArts.map(_.projArtId))
        hmOrdIdTid.put(ord.tid, ord.ordNo)
      }
    })

    prams._1.isEmpty match {
      case false => {
        var sbMsg = new StringBuffer("")
        val notExpArts = cudGlue.canDoOperationsOnArticles(prams, cudGlue.checkDelPrQtyUpdQueryHead)
        var notExpMap = notExpArts.groupBy(_.tid_lief)
        notExpMap.foreach(ele => {
          val ordNoOpt = hmOrdIdTid.get(ele._1)
          if (ordNoOpt != None) {
            sbMsg.append(" " + ordNoMsg + ordNoOpt.get + artNoMsg + " [" + ele._2.map(_.avg).mkString(", ") + "] ")
          }
        })

        if (sbMsg.length() > 0) {
          result = false
          sbMsg.append(" " + msgTail)
          ms.showInfoMsg(sbMsg.toString(), target)
        }
      }

      case true => /* Nothing to do.*/
    }

    result
  } //end of canDoDelPriceQtyUpdateOnArticles

  /**
   * To print the existing orders.
   */
  def printArts(artLi: ListBuffer[OMSOArticleEntity]) = artLi.foreach(art => log.debug("    art no:" + art.avg + " --> " + art.changeType))

  def isDeliveryDateUpdate(omOrdEntyLi: ListBuffer[OMSOOrderEntity]): Boolean = {
   val isDeliveryDateUpdate = (omOrdEntyLi.filter(ord => ord.ordStatus.equals(STATUS_DAT_UPD) || ord.isDelDateUpdated).size > 0)
   isDeliveryDateUpdate
  }
}//end class