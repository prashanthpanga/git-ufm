package net.metrosystems.ufm.suppliercommunication

import net.metrosystems.base.web.component.panel.MSButtonPanel
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.suppliercommunication.entity.SCOperations
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.suppliercommunication.entity.SCFilterEntity
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel

class SCButtonPanel(id: String, ms: SCScreen) extends MSSaveCancelButtonPanel(id) {

  /** Button form */

  val btnPanelForm = new Form("SCButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  /** Container to hold the button components for DSD */

  val wmc = new WebMarkupContainer("btnwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isBtnPanelVisiable)
    }
  } //end of btnwmc  
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)

  var enableNotifySuppStatus: Boolean = _
  var enableSendOrdStatus: Boolean = _
  var enableSplitOrdStatus: Boolean = _

  var enableSendOrdUpdStatus: Boolean = _
  var enableSendOrdUpd4AllArtsStatus: Boolean = _
  var enableSaveStatus: Boolean = true
  var enableSAExpStatus: Int = 0

  var isBtnPanelVisiable = true
  var operation = new SCOperations(ms)

  setButtonStatus(ms.scFilterEnty)

  val doSaveFunc = (target: AjaxRequestTarget) => {
    log.debug("Save order comment operation triggered")
    ms.removeMsg(target)
    operation.doSave(target)
  }

  val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Refresh Ord triggered")
    ms.removeMsg(target)

    //operation.doRefresh(target)
  }

  val doNotifySuppFunc = (target: AjaxRequestTarget) => {
    log.info("Notify Ord triggered")
    //ms.scOpeHandler.doSendNotifyMessageToSuppliers
    operation.doNotifyOrder(target)
  }

  val doSendOrderFunc = (target: AjaxRequestTarget) => {
    log.info("SendOrder triggered")
    /* UFM-789 exported Notified order */
    if(ms.omStockOrderConfirmNotify){
    ms.scFilterEnty.isReportForAllArticles_=(false)
   val result= operation.exportStocOrdersFromOM(target)
    if(result!= -1)
    operation.doSendOrdUpd(target)
    }
    else{  
      operation.doSendOrder(target)
    session.hasUserExportedStockFromSupplierCommunication = true
    if(!target.getComponents().contains(backToStockAssignment)){
      target.add(backToStockAssignment)
    }}}

  val doSplitOrderFunc = (target: AjaxRequestTarget) => {
    log.info("SplitOrder triggered ")
    operation.doSendOrder(target, true)
  }

  val doSendOrdUpdFunc = (target: AjaxRequestTarget) => {
    log.debug("Supplier Communication Send Order Update triggered")
    ms.scFilterEnty.isReportForAllArticles_=(false)
   val result= operation.exportStocOrdersFromOM(target)
    if(result!= -1)
    operation.doSendOrdUpd(target)
  }

  val doSendOrdUpdForAllFunc = (target: AjaxRequestTarget) => {
    log.debug("Supplier Communication Send Order Update for All Articles triggered")
    ms.scFilterEnty.isReportForAllArticles_=(true)
    val result= operation.exportStocOrdersFromOM(target)
    if(result!= -1)
    operation.doSendOrdUpd(target)
  }

  val doBacktoParentView = (target: AjaxRequestTarget) => {
    log.debug("Supplier Communication doBacktoParentView triggered")
    operation.doBacktoparentView(target)
  }

  val doBacktoStockAssignment = (target: AjaxRequestTarget) => {
    log.debug("Supplier Communication doBacktoStockAssignment triggered")
    //reset
    session.hasUserNavigatedToStockOrderFromStockAssignment = false
    session.hasUserSentStockOrder = false
    session.hasUserExportedStockFromSupplierCommunication = false

    operation.doBacktoStockAssignmentView(target)
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  var notifySuppDisable = MSAjaxLink("notifySuppDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Notify")(MSCompSettings(() => !enableNotifySuppStatus, () => false))
  var notifySupp = MSAjaxLink("notifySupp", doNotifySuppFunc, doErrorFunc, wmc, toolTip = "Notify")(MSCompSettings(() => enableNotifySuppStatus, () => enableNotifySuppStatus))
  val session = getSession().asInstanceOf[RootSession]

  var sendOrderDisable = MSAjaxLink("sendOrderDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Send order")(MSCompSettings(() => !enableSendOrdStatus, () => false))
  var sendOrder = MSAjaxLink("sendOrder", doSendOrderFunc, doErrorFunc, wmc, toolTip = "Send order")(MSCompSettings(() => enableSendOrdStatus, () => enableSendOrdStatus))

  var splitOrderDisable = MSAjaxLink("splitOrderDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Split order")(MSCompSettings(() => !enableSplitOrdStatus, () => false))
  var splitOrder = MSAjaxLink("splitOrder", doSplitOrderFunc, doErrorFunc, wmc, toolTip = "Split order")(MSCompSettings(() => enableSplitOrdStatus, () => enableSplitOrdStatus))

  var sendOrdUpdDisable = MSAjaxLink("exportDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Send Update")(MSCompSettings(() => !enableSendOrdUpdStatus, () => false))
  var sendOrdUpd = MSAjaxLink("export", doSendOrdUpdFunc, doErrorFunc, wmc, toolTip = "Send Update")(MSCompSettings(() => enableSendOrdUpdStatus, () => enableSendOrdUpdStatus))

  var sendOrdUpdAllDisable = MSAjaxLink("exportAllDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Send Update For All Articles")(MSCompSettings(() => !enableSendOrdUpd4AllArtsStatus, () => false))
  var sendOrdUpdAll = MSAjaxLink("exportAll", doSendOrdUpdForAllFunc, doErrorFunc, wmc, toolTip = "Send Update For All Articles")(MSCompSettings(() => enableSendOrdUpd4AllArtsStatus, () => enableSendOrdUpd4AllArtsStatus))

  var save = MSAjaxLink("save", doSaveFunc, doErrorFunc, wmc, toolTip = "Save order-info")(MSCompSettings(() => enableSaveStatus, () => enableSaveStatus))
  var saveDisable = MSAjaxLink("saveDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Save order-info")(MSCompSettings(() => !enableSaveStatus, () => false))

  var backToDsd = MSAjaxLink("backToDsd", doBacktoParentView, doErrorFunc, wmc, toolTip = ms.backBtnTooltip)(MSCompSettings(() => true, () => true))
  //to display the back to stock assignment button only when order was sent :&&session.hasUserExportedStockFromSupplierCommunication
  def showBackToStockAssignment = session.hasUserNavigatedToStockOrderFromStockAssignment && session.hasUserSentStockOrder
  var backToStockAssignment = MSAjaxLink("backToStockAssignment", doBacktoStockAssignment, doErrorFunc, wmc, toolTip = ms.backBtnStockAssignmentTooltip)(MSCompSettings(() => showBackToStockAssignment, () => showBackToStockAssignment))
  
  var saExpStatusRed = MSAjaxLink("saExpRed", doDisableFunc, doErrorFunc, wmc, toolTip = "Export In-Progress")(MSCompSettings(() => (enableSAExpStatus == 1), () => false))
  var saExpStatusGreen = MSAjaxLink("saExpGreen", doDisableFunc, doErrorFunc, wmc, toolTip = "Export done")(MSCompSettings(() => (enableSAExpStatus == 2), () => false))

  /** Set markup ids to the components */

  notifySuppDisable.setOutputMarkupId(true)
  notifySupp.setOutputMarkupId(true)
  sendOrderDisable.setOutputMarkupId(true)
  sendOrder.setOutputMarkupId(true)
  sendOrdUpdDisable.setOutputMarkupId(true)
  sendOrdUpd.setOutputMarkupId(true)
  sendOrdUpdAllDisable.setOutputMarkupId(true)
  sendOrdUpdAll.setOutputMarkupId(true)
  save.setOutputMarkupId(true)
  saveDisable.setOutputMarkupId(true)
  backToDsd.setOutputMarkupId(true)
  backToStockAssignment.setOutputMarkupId(true)

  /** Function to set enable/disable status for a button depending on the order status */

  def setButtonStatus(scfEnty: SCFilterEntity): Unit = {
    log.debug("Supplier Communication setButtonStatus called..")
    scfEnty.mode match {
      case RootAppConstants.NOTIFY_MODE => {
        enableNotifySuppStatus = true
        enableSendOrdStatus = false
        enableSendOrdUpdStatus = false
        enableSendOrdUpd4AllArtsStatus = false
        enableSplitOrdStatus = false
      }
      case RootAppConstants.SEND_ORDER_MODE => {
        enableNotifySuppStatus = false
        enableSendOrdStatus = true
        enableSendOrdUpdStatus = false
        enableSendOrdUpd4AllArtsStatus = false
		//QC28386:Split needed only for rush orders
        enableSplitOrdStatus = if(scfEnty.ordType == RootAppConstants.RUSH_TYP) scfEnty.isSplitAllowed else false
      }
      case RootAppConstants.UPDATE_MODE_PRICE | RootAppConstants.UPDATE_MODE_QUANTITY | RootAppConstants.UPDATE_MODE_OM | RootAppConstants.UPDATE_MODE_PRICE_QUANTITY => {
       /* To Enable only Send Order button when exporting Notified order  */ 
        if(ms.omStockOrderConfirmNotify){
         enableNotifySuppStatus = false
        enableSendOrdStatus = true
        enableSendOrdUpdStatus = false
        enableSendOrdUpd4AllArtsStatus = false
         enableSplitOrdStatus = false 
        }else{
        enableNotifySuppStatus = false
        enableSendOrdStatus = false
        enableSendOrdUpdStatus = true
        enableSplitOrdStatus = false
        enableSendOrdUpd4AllArtsStatus = if (scfEnty.ordType == RootAppConstants.PRED_TYP || scfEnty.ordType == RootAppConstants.SSSO_TYP) false else true
        if (scfEnty.isDeliveryDateUpdate || scfEnty.isResendOnly ) {
          enableSendOrdUpdStatus = false
          enableSendOrdUpd4AllArtsStatus = true
        }}
      }
       case RootAppConstants.SEND_ORDER_MODE_OM => { 
         enableNotifySuppStatus = false
       
        enableSendOrdStatus = false
        enableSendOrdUpdStatus = true
        enableSplitOrdStatus = false
        enableSendOrdUpd4AllArtsStatus = if (scfEnty.ordType == RootAppConstants.PRED_TYP || scfEnty.ordType == RootAppConstants.SSSO_TYP) false else true
        if (scfEnty.isDeliveryDateUpdate || scfEnty.isResendOnly ) {
          enableSendOrdUpdStatus = false
          enableSendOrdUpd4AllArtsStatus = true
          }
       }
      case _ => {
        log.error(scfEnty.mode + " - Doesn't match any mode")
        enableNotifySuppStatus = false
        enableSendOrdStatus = false
        enableSendOrdUpdStatus = false
        enableSplitOrdStatus = false
        enableSendOrdUpd4AllArtsStatus = false
      }
    } //end of match

  } //end of setButtonStatus

  def buttonSave = {
    if (save.isEnabled() && save.isVisible()) save else saveDisable
  }
}