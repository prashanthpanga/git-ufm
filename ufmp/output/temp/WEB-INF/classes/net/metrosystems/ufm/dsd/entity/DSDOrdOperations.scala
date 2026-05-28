package net.metrosystems.ufm.dsd.entity

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.dsd.DSDOrdScreen
import java.util.Date
import java.text.DecimalFormat
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.suppliercommunication.SCScreen
import net.metrosystems.base.util.DateUtil.{ getLogTime, getLogDuration }

@serializable
class DSDOrdOperations(ms: DSDOrdScreen) {

  /**
   * To respond to the button panel save button action
   */
  def doSave(target: AjaxRequestTarget): Unit = {
    log.info("Start: DSD Order save clicked"); val startTime = getLogTime
    ms.removeMsg(target)
    if (isValidPrice(ms.ordPanel.masterList)) {
      if (isValidOperation(ms.ordPanel.masterList)||(isValidSave(ms.ordPanel.masterList)&&ms.selFLEnty.orderNo.toLong != 0)) {
        val saveStrtTime = System.currentTimeMillis()
        if (!isExpOrder(target)) {
          if (hasValidSL(target)) {
            try {
              ms.selFLEnty.isAddParamExist_=(ms.filterImg)
              val result = ms.getDsdGlue.doSync(ms.ordPanel.masterList)
              log.debug("DSD Order doSave() result:" + result)
              result match {
                case 0 => { log.debug("Orders saved/updated successfully "); doRefresh(target) }
                case -1 => ms.showErrorMsg("Save is aborted", target)
                case -2 => ms.showErrorMsg("Save/update are failed", target)
                case -3 => ms.showInfoMsg("Order is already Processed by someone with the same criteria", target)
                case _ => log.error("No matching condition occuring in doSave method")
              } // end of match

              log.info("End: DSD Order save clicked" + getLogDuration(startTime))
            } catch {
              case e: Exception => {
                log.debug(" doSave() save failed " ,e)
                ms.showErrorMsg("Save Operation Aborted " + e, target)
              }
            }
          }
        }
        log.info("Total time taken to save DSD order is : " + new DecimalFormat("#0.00").format((System.currentTimeMillis() - saveStrtTime) / 1000d) + " Seconds")
      } else {
        /** to set buttons status in button panel based on order status*/
        ms.buttonPanel.enableSaveStatus = false
        ms.buttonPanel.enableNotifySuppStatus = false
        ms.buttonPanel.enableSendOrdStatus = false
        target.add(ms.buttonPanel)
        ms.showInfoMsg("You have not maintained any order quantities! ", target)
      }
    } else {
      ms.showError("ufm.dsd.panel.pricesMessage.err", target)
    }
  } //end of doSave

  /**
   * updates order panel and yellow panel
   * called when save button is clicked on button panel
   */
  def doRefresh(target: AjaxRequestTarget) = {
    log.debug("DSD Order doRefresh() called......")
    log.info("Start: DSD Order Refresh clicked"); val startTime = getLogTime
    ms.lbDsdArtList.clear()
    //update with database data.
    ms.lbDsdArtList.++=(ms.getDsdGlue.getDsdOrdEntitiesByFilterParams())
    if (ms.lbDsdArtList.isEmpty) ms.lbDsdArtList.++=(UFMUtils.deepCopy(ms.tempDsdArtLb))
    /** to set buttons status in button panel based on order status*/
    ms.buttonPanel.enableSaveStatus = false
    ms.buttonPanel.setButtonStatus(ms.validate.getCurrentStatus(ms.lbDsdArtList)); target.add(ms.buttonPanel.wmc)
    if (!ms.lbDsdArtList.isEmpty) {
      log.info("doRefresh() with Order No: " + ms.selFLEnty.orderNo)
      ms.ordPanel.artList = Nil
      ms.ordPanel.artList.++=(ms.lbDsdArtList)
      /** Update the DSD order panel before that apply sorting*/
      ms.ordPanel.sortingEntities
      ms.ordPanel.isEditable
      target.add(ms.ordPanel.mainwmc)
      /** Update the DSD yellow panel before set the order no */
      ms.setOrdNoInYellowPanel
      ms.yellowPanel.modalpanel.initializeOrdList()
      target.add(ms.yellowPanel.ordNoWmc)
    }

    log.info("End: DSD Order Refresh clicked" + getLogDuration(startTime))
  } //end of doRefresh

  /** Responds to the button panel export button action */
  def doExport(target: AjaxRequestTarget): Unit = {
    log.info("DSD Order doExport() called for  order no: " + ms.selFLEnty.orderNo)
    log.info("Start: DSD Order Export clicked"); val startTime = getLogTime
    ms.removeMsg(target)
    try {
      val result = ms.getDsdGlue.exportDsdOrder()
      log.debug("DSD Order doExport() result:" + result)
      if (result == null) {
        ms.showInfoMsg("Export successfull!", target)
        log.debug("Orders Exported successfully ")
      } else if (result != null && result.equalsIgnoreCase("PRICE/RECORD NOT FOUND")) {
        ms.showInfoMsg("Export successfull!", target)
        log.warn("PRICE/RECORD NOT FOUND")
      } else ms.showErrorMsg("Export failed", target)
      log.info("End: DSD Order Refresh clicked" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.debug(" doExport() export failed " ,e)
        ms.showErrorMsg("export Operation Aborted " + e, target)
      }
    }
  } //end of doExport

  /** Responds to the button panel notify button action */
  def doNotifyOrder(target: AjaxRequestTarget) {
    log.info("DSD Order doNotifyOrders called for  order no: " + ms.selFLEnty.orderNo)
    log.info("Start:DSD Order Notified clicked"); val startTime = getLogTime
    ms.removeMsg(target)
    if (isValidPrice(ms.ordPanel.masterList)) {
      if (!isExpOrder(target)) {
        if (isValidSave(ms.ordPanel.masterList)) ms.getDsdGlue.doSync(ms.ordPanel.masterList)
        if (isValidOperation(ms.ordPanel.masterList)) callSupplierComm(RootAppConstants.NOTIFY_MODE)
        else ms.showInfoMsg("You have not maintained any order quantities!", target)
      }
    } else {
      ms.showError("ufm.dsd.panel.pricesMessage.err", target)
    }
    log.info("End: DSD Order Notified  clicked" + getLogDuration(startTime))
  } //end of doNotifyOrders

  /** Responds to the button panel send order button action */
  def doSendOrder(target: AjaxRequestTarget) {
    log.info("DSD Orders doSendOrder called order no: " + ms.selFLEnty.orderNo)
    log.info("Start:DSD Send Order  clicked"); val startTime = getLogTime
    ms.removeMsg(target)
    if (isValidPrice(ms.ordPanel.masterList)) {
      if (!isExpOrder(target)) {
        if (isValidSave(ms.ordPanel.masterList)) ms.getDsdGlue.doSync(ms.ordPanel.masterList)
        if (isValidOperation(ms.ordPanel.masterList)) callSupplierComm(RootAppConstants.SEND_ORDER_MODE)
        else ms.showInfoMsg("You have not maintained any order quantities!", target)
      }
    } else {
      ms.showError("ufm.dsd.panel.pricesMessage.err", target)
    }
    log.info("End: DSD Send Order  clicked" + getLogDuration(startTime))
  } //end of doSendOrders
  
  
   /** Responds to the button panel send order button action */
  def doReSendOrder(target: AjaxRequestTarget) {
    log.info("DSD Orders doSendOrder called order no: " + ms.selFLEnty.orderNo)
    log.info("Start:DSD Send Order  clicked"); val startTime = getLogTime
    ms.removeMsg(target)
       if (isValidOperation(ms.ordPanel.masterList)) callSupplierComm(RootAppConstants.SEND_ORDER_MODE, true)
        else ms.showInfoMsg("You have not maintained any order quantities!", target)
   
    log.info("End: DSD doReSendOrder   clicked" + getLogDuration(startTime))
  } //end of doReSendOrder

  /**
   * Send the orders to the supplier communication screen.
   * mode: Notify/Order
   */
  def callSupplierComm(mode: String, isResendOnly: Boolean = false) = {
    /*var scHead = "" //  "puar,salesLineHierId,salesLineNr,dcNr,dtFmt.format(orderDate),dtFmt.format(delDate),dtFmt.format(delDateUntil)"
    var scOrders = "" //"orderNr"
    log.info("DSD Orders callSupplierComm() called......")
    */
    /** Prepare the required orders  for the supplier communication screen */ /*
    val lbHeadAndOrds = prepareOrder()
    if (lbHeadAndOrds.size >= 2) { scHead = lbHeadAndOrds(0); scOrders = lbHeadAndOrds(1) }

    log.debug(" scHead:" + scHead)
    log.debug(" scOrders:" + scOrders)

    */
    /** Call the supplier communication notify screen here.*/ /*
    val utils = new UFMUtils()
    //Set the header data as given below
    */
    /**Set the required data*/ /*
    utils.postCommunicationData(scHead, scOrders, mode, ms.rootSession.userId())
    */
    /**Set the selected filter entity*/ /*
    utils.setDSDAssignFilter(ms.rootSession.userId(), ms.selFLEnty)*/

    //Call Supplier Communication
    var submitParameters: PageParameters = new PageParameters
    val dtFmt = RootApp.dateFormat
    submitParameters.set("paramOrdType", RootAppConstants.DSD_TYP)
    submitParameters.set("paramSupNo", ms.selFLEnty.supNo)
    submitParameters.set("paramdelDate", dtFmt.format(ms.selFLEnty.delDay))
    submitParameters.set("paramOrdDate", dtFmt.format(DateUtil.getCurrentDate()))
    submitParameters.set("paramDelDateUntil", dtFmt.format(DateUtil.getCurrentDate()))
    submitParameters.set("paramSlHierNo", RootApp.vl_HierLfd)
    submitParameters.set("paramPuar", ms.selFLEnty.puar)
    submitParameters.set("paramStoreHierNo", ms.selFLEnty.stHierLfd)
    submitParameters.set("paramSid", ms.selFLEnty.sid)
    submitParameters.set("paramSidName", ms.selFLEnty.sidName)
    submitParameters.set("paramOrdNoInCondition", ms.selFLEnty.orderNo.toLong)
    submitParameters.set("paramSlNo", RootApp.vl)
    submitParameters.set("paramMode", mode)
    submitParameters.set("paramView", RootAppConstants.DSD_ORDER_VIEW)
    ms.pageParameters.set("paramMode", mode)
    ms.pageParameters.set("paramResend", isResendOnly)

    log.info("Submit parameters for nagavation to supplier communication screen in DSD Order" + submitParameters)
    log.info("Start:call supplier communication notify  "); val startTime = getLogTime

    ms.setResponsePage(classOf[SCScreen], ms.pageParameters.mergeWith(submitParameters))
    // ms.getRequestCycle().scheduleRequestHandlerAfterCurrent(new RedirectRequestHandler(url))
    log.info("End:call supplier communication notify" + getLogDuration(startTime))
  } //end of callSupplierComm

  /**
   * Prepare the required orders  for the supplier communication screen
   */
  def prepareOrder(): ListBuffer[String] = {

    val dtFmt = RootApp.dateFormat
    val liResult = new ListBuffer[String]
    val head = new StringBuffer()
    val orders = new StringBuffer()
    log.debug("DSD Orders prepareOrders called......")
    log.info("Start:Prepare Order"); val startTime = getLogTime
    head.append(ms.selFLEnty.puar).append(",")
    head.append(RootApp.vl_HierLfd).append(",")
    head.append(RootApp.vl).append(",")
    // for DSD order type 2, in place of DC number set the send order type
    head.append(2).append(",")
    head.append(dtFmt.format(DateUtil.getCurrentDate())).append(",")
    head.append(dtFmt.format(ms.selFLEnty.delDay)).append(",")
    head.append(dtFmt.format(DateUtil.getCurrentDate())).append(",")
    head.append(ms.selFLEnty.supNo).append(",")
    head.append(ms.selFLEnty.stHierLfd).append(",")
    head.append(ms.selFLEnty.sid).append(",")
    head.append(ms.selFLEnty.sidName)

    if (ms.selFLEnty.orderNo != null) {
      orders.append(ms.selFLEnty.orderNo.toLong)
    }
    liResult.append(head.toString())
    liResult.append(orders.toString())
    log.info("End:call Prepare Order" + getLogDuration(startTime))
    liResult
  } // end of prepareOrders 
  /**
   * check the order is already exported
   * (In case of  two persons working on the same order). if already exported then it shows message to user
   */
  def isExpOrder(target: AjaxRequestTarget) = {
    val isExp = ms.getDsdGlue.findIsExpOrder()
    if (isExp) { ms.showInfoMsg("Already order has been Exported, you can't do any operation", target); doRefresh(target) }
    isExp
  }
  /**
   * This method will validate the sales line hier_lfd.
   * it returns true if the sale line is valid otherwise false.
   */
  def hasValidSL(target: AjaxRequestTarget): Boolean = {
    val isValidSL = ms.getDsdGlue.validSalesLine()
    if (!isValidSL) {
      ms.showErrorMsg("Saving aborted as the Sales line is incorrect.  Please contact UFM administrators in order to execute the container restart.", target); doRefresh(target)
    }
    isValidSL
  }
  /**check the ordered articles status*/
  def getCurrentStatus: String = ms.validate.getCurrentStatus(ms.lbDsdArtList)
  /**Before notify or send order this method check any unsaved data is exist or not*/
  def isValidSave(artList: ListBuffer[DSDOrdEntity]): Boolean = if (!artList.filter(_.getChangeType == StateChangeType.UPDATE).isEmpty) true else false
  /**Before notify or send order this method check order quantities are exist or not*/
  def isValidOperation(artList: ListBuffer[DSDOrdEntity]): Boolean = artList.exists(x => x.ordQty > 0)
  def isValidPrice(artList: ListBuffer[DSDOrdEntity]): Boolean = !artList.exists(x => x.price < 0)
  def doPrintInfo() {
    ms.ordPanel.masterList.map(ele => {
      log.debug("ArticleNR: " + ele.artNr + " Var:" + ele.varNr + " GebiMr:" + ele.gebiNr + " price:" + ele._price + " Qty:" + ele._ordQty + " /tStateChange:" + ele.getChangeType)
    })
  } //end of doPrintInfo
}//end class