package net.metrosystems.ufm.ordermaintenance.xdock

import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import net.metrosystems.ufm.ordermaintenance.OMScreen
import org.apache.wicket.ajax.AjaxRequestTarget
import scala.collection.mutable.HashMap
import java.util.Date

/**
 *  A util class which holds all the validations related to Order Maintenance stock distribution.
 */

@serializable
class OMXDValidation(ms: OMScreen) {

  /**
   * To get the updated mode STATUS_QU_UPD/UPDATE_MODE_OM , based on the given list of orders
   * Note:- STATUS_PRE_DEL or STATUS_ADD will be considered as UPDATE_MODE_OM
   * If non of the modes are exists it will return empty string ("").
   * !ele.distUpdStatus.equals("") &&
   * && !ele.distUpdStatus.equals("")
   */
  def getUpdateMode(omArtEntyLi: ListBuffer[OMXDArticleEntity]): String = {
    var mode: String = ""

    (omArtEntyLi.filter(ele => ele.distUpdStatus != null &&
      !ele.isAddEprStatus &&
      ((ele.isPriceChanged() && ele.distUpdStatus.equalsIgnoreCase(STATUS_PR_UPD)) ||
        ms.xdBtnPnl.btn_status_mode.equalsIgnoreCase(STATUS_PR_UPD))).headOption != None) match {
      case true => mode = UPDATE_MODE_PRICE
      case false => {
        (omArtEntyLi.filter(ele => ele.distUpdStatus != null &&
          ((ele.isQtyChanged_TEST() && (ms.xdBtnPnl.btn_status_mode.equalsIgnoreCase(STATUS_QU_UPD) || ms.xdBtnPnl.btn_status_mode.equalsIgnoreCase(STATUS_UPD))) ||
            ele.changeType == StateChangeType.DELETE ||
            ele.distUpdStatus.equalsIgnoreCase(STATUS_QU_UPD) ||
            ele.distUpdStatus.equalsIgnoreCase(STATUS_UPD) ||
            ele.distUpdStatus.equalsIgnoreCase(STATUS_PRE_DEL) ||
            ele.distUpdStatus.equalsIgnoreCase(STATUS_ADD))).headOption != None) match {
          case true => mode = UPDATE_MODE_QUANTITY
          case false => /* Nothing to do */
        }
      }
    }

    log.info("******************************** Get UPDATED MODE: Result:" + mode)

    /*omArtEntyLi.foreach(ele => {
      log.debug("ele.distUpdStatus != null :" + (ele.distUpdStatus != null))
      log.debug("ele.isQtyChanged() :" + (ele.isQtyChanged_TEST()))
      log.debug("ms.xdBtnPnl.btn_status_mode.equalsIgnoreCase(STATUS_QU_UPD) :" + (ms.xdBtnPnl.btn_status_mode.equalsIgnoreCase(STATUS_QU_UPD)))
      log.debug("(ele.isQtyChanged() && ms.xdBtnPnl.btn_status_mode.equalsIgnoreCase(STATUS_QU_UPD) : " + (ele.isQtyChanged_TEST() && ms.xdBtnPnl.btn_status_mode.equalsIgnoreCase(STATUS_QU_UPD)))
      log.debug ("ele.distUpdStatus.equalsIgnoreCase(STATUS_QU_UPD):" + ele.distUpdStatus.equalsIgnoreCase(STATUS_QU_UPD))
      log.debug ("ele.distUpdStatus.equalsIgnoreCase(STATUS_ADD):" + ele.distUpdStatus.equalsIgnoreCase(STATUS_ADD))
    })*/

    mode
  } //end of getUpdateMode

  /**
   * Prepare the required orders  for the supplier communication screen
   */
  def prepareOrders(artEntLi: ListBuffer[OMXDArticleEntity], selFLEnty: Option[OMFilterEntity]): ListBuffer[String] = {
    artEntLi.foreach(art => {
      log.debug("    art no:" + art.avg + " --> " + art.changeType + "  order No:" + art.ordNo)
      log.debug("                                                               ")
    })

    val dtFmt = RootApp.dateFormat
    val liResult = new ListBuffer[String]
    val head = new StringBuffer()
    val orders = new StringBuffer()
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

    if (selFLEnty.get.supNo != null)
      head.append(selFLEnty.get.supNo).append(",")
    else head.append("EMPTY").append(",")

    artEntLi.distinct.foreach(artEle => {
      orders.append(artEle.ordNo).append(",")
    })
    if (orders != null && orders.length() > 0) { orders.deleteCharAt(orders.lastIndexOf(",")) }
    liResult.append(head.toString())
    liResult.append(orders.toString())
    liResult
  }

  /**
   * If any article is in change the state change is not none
   */
  def isValidOperation(omOrdEntyLi: ListBuffer[OMXDArticleEntity]): Boolean = {
    val isRequired = if (omOrdEntyLi.filter(_.changeType != StateChangeType.NONE).size > 0) true else false
    isRequired
  } //end of isValidOperation

  /**
   * Get the existing status based on each orders articles status
   * [STATUS_ADD, STATUS_PRE_DEL, STATUS_DEL, STATUS_CLO, STATUS_QU_UPD, STATUS_PR_UPD]
   */
  def getCurrentStatus(omxdArtEntyLi: ListBuffer[OMXDArticleEntity]): String = {
    var result = ""; var noneMode = "NONE"; val artPnl = ms.xdArtPnl
    if (artPnl != null) {
      /* First check the selected order status whether it is having deleted status.
	  if(btnPnl.selectedOrd != null && btnPnl.selectedOrd.isDELStatus()) {
		if(btnPnl.selectedOrd.ordStatus.equalsIgnoreCase(STATUS_PRE_DEL)) return btnPnl.STATUS_ORD_PRE_DEL
		else if(btnPnl.selectedOrd.ordStatus.equalsIgnoreCase(STATUS_DEL)) return btnPnl.STATUS_ORD_DEL
	  }//end of order status check.*/

      //      val prUpdLi = omxdArtEntyLi.filter(ele => (artPnl.canEditPrice) || (ele.distUpdStatus != null && !ele.distUpdStatus.equals("") && ele.distUpdStatus.equalsIgnoreCase(STATUS_PR_UPD)))
      //      if (!prUpdLi.isEmpty) result = STATUS_PR_UPD

      val quUpdLi = omxdArtEntyLi.flatMap(_.dcEntities).filter(ele => (artPnl.canEditPrOrdQty) || (ele.getUpdStatus != null && !ele.getUpdStatus.equals("") && (ele.getUpdStatus.equalsIgnoreCase(STATUS_QU_UPD) || ele.getUpdStatus.equalsIgnoreCase(STATUS_PR_UPD) || ele.getUpdStatus.equalsIgnoreCase(STATUS_PR_QU_UPD) || ele.getUpdStatus.equalsIgnoreCase(STATUS_UPD))))
      if (result.trim.isEmpty && !quUpdLi.isEmpty) result = STATUS_PR_QU_UPD

      val addLi = omxdArtEntyLi.flatMap(_.dcEntities).filter(ele => (ele.changeType == StateChangeType.ADD) || (ele.getUpdStatus != null && !ele.getUpdStatus.equals("") && ele.getUpdStatus.equalsIgnoreCase(STATUS_ADD)))
      if (result.trim.isEmpty && !addLi.isEmpty) result = STATUS_ADD

      val delLi = omxdArtEntyLi.flatMap(_.dcEntities).filter(ele => (ele.changeType == StateChangeType.DELETE) || (ele.getUpdStatus != null && !ele.getUpdStatus.equals("") && ele.getUpdStatus.equalsIgnoreCase(STATUS_PRE_DEL)))
      if (result.trim.isEmpty && !delLi.isEmpty) result = STATUS_PRE_DEL
    }
    result.trim.isEmpty match { case true => result = noneMode; case false => /* Do Nothing */ }

    result
  } //end of getCurrentStatus

  /**
   * To check whether the added article is having order qty or not, for zero qty add article save is not possible.
   */
  def isValidForSave(arts: ListBuffer[OMXDArticleEntity]): StringBuffer = {
    var sb = new StringBuffer()
    if (arts.filter(art => ((art.changeType == StateChangeType.ADD || (art.distUpdStatus != null && art.distUpdStatus.equalsIgnoreCase(STATUS_ADD))) && art.ordQty <= 0)).headOption != None) {
      sb.append(ms.getKeyVal("omNoQtyForAddedArtMSg"))
    } else if (!ms.xdPnl.articlePnl.selFLEnty.get.isNewDist && arts.filter(_.isDelDayChanged).size > 0 && (ms.xdPnl.articlePnl.selFLEnty.get.isArtAddlFilterCriteriaExists || isStoreFilterApplied)) {
      sb.append(ms.getKeyVal("adlFilterExists"))
    }
    sb
  } //end of isValidForSave 

  def checkDelDayExist(arts: ListBuffer[OMXDArticleEntity], target: AjaxRequestTarget):ListBuffer[(Long,Long,Date)]= {
    var result = ListBuffer[(Long,Long,Date)]()
    val delDayChangedArtLi = arts.filter(_.isDelDayChanged)
    if (ms.xdPnl.articlePnl.selFLEnty.get.isBbxdType && delDayChangedArtLi.size > 0 && !ms.xdPnl.articlePnl.selFLEnty.get.isNewDist) {
       result = ms.xdArtPnl.readGlue.sdCUDGlue.checkExistingBBSUOrds(ms.xdPnl.articlePnl.selFLEnty.get, delDayChangedArtLi.groupBy(ele => ele.ordNo))
    }
    result
  }

  def isDelDayChanged(omOrdEntyLi: ListBuffer[OMXDArticleEntity]): Boolean = {
    val isDelDateChanged = (omOrdEntyLi.filter(ord => ord.ordStatus.equals(STATUS_DAT_UPD) || ord.isDelDayChanged).size > 0)
    isDelDateChanged
  }
  
  def isStoreFilterApplied = ms.allStores.size != ms.getFilterEntity.get.selStIdLi.size
}