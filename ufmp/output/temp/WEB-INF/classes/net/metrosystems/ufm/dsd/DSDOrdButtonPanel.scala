package net.metrosystems.ufm.dsd

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.panel.MSButtonPanel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.Component
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.dsd.entity.DSDOrdOperations
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel
import net.metrosystems.base.web.RootAppConstants

/**
 * Class to maintain the button panel actions related to DSD Order
 */
class DSDOrdButtonPanel(id: String, ms: DSDOrdScreen) extends MSSaveCancelButtonPanel(id) {

  /** Button form */
  val btnPanelForm = new Form("DSDButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  /** Container to hold the button components of DSD */
  val wmc = new WebMarkupContainer("btnwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isBtnPanelVisiable)
    }
  } //end of btnwmc  
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)

  var enableSaveStatus: Boolean = _
  var enableNotifySuppStatus: Boolean = _
  var enableSendOrdStatus: Boolean = _
  var enableExportStatus: Boolean = _
  var enableResendStatus: Boolean = _

  var operation = new DSDOrdOperations(ms)
  var isBtnPanelVisiable = false
  def buttonSave= { if(enableSaveStatus) save else saveDisable}

  /** to set button panel according to order status*/
  setButtonStatus(operation.getCurrentStatus)
  
  val doSaveFunc = (target: AjaxRequestTarget) => {
    log.debug("DSD Ord save triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} DSD Ord save process started")
    operation.doSave(target)
    log.info(s"${RootAppConstants.TRANS_END} DSD Ord save process ended")
  }
  
  val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("DSD Ord refresh triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} DSD Ord refresh process started")
    ms.removeMsg(target)
    operation.doRefresh(target)
    log.info(s"${RootAppConstants.TRANS_END} DSD Ord refresh process ended")
  }

  val doNotifySuppFunc = (target: AjaxRequestTarget) => {
    log.debug("DSD Ord Notify triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} DSD Ord Notify process started")
    operation.doNotifyOrder(target)
    log.info(s"${RootAppConstants.TRANS_END} DSD Ord Notify process ended")
  }

  val doSendOrderFunc = (target: AjaxRequestTarget) => {
    log.debug("DSD Ord send update triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} DSD Ord send update process started")
    operation.doSendOrder(target)
    log.info(s"${RootAppConstants.TRANS_END} DSD Ord send update process ended")
  }

  val doExportFunc = (target: AjaxRequestTarget) => {
    log.debug("DSD Ord export triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} DSD Ord export process started")
    operation.doExport(target)
    log.info(s"${RootAppConstants.TRANS_END} DSD Ord export process ended")
  }
  
  val doResendFunc = (target: AjaxRequestTarget) => {
    log.debug("DSD Ord resend triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} DSD Ord resend process started")
    operation.doReSendOrder(target)
    log.info(s"${RootAppConstants.TRANS_END} DSD Ord resend process ended")
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  var saveDisable = MSAjaxLink("saveDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Save")(MSCompSettings(() => !enableSaveStatus, () => false))
  var save = MSAjaxLink("save", doSaveFunc, doErrorFunc, wmc, toolTip = "Save")(MSCompSettings(() => enableSaveStatus, () => enableSaveStatus))

  var notifySuppDisable = MSAjaxLink("notifySuppDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Notify supplier")(MSCompSettings(() => !enableNotifySuppStatus, () => false))
  var notifySupp = MSAjaxLink("notifySupp", doNotifySuppFunc, doErrorFunc, wmc, toolTip = "Notify supplier")(MSCompSettings(() => enableNotifySuppStatus, () => enableNotifySuppStatus))

  var sendOrderDisable = MSAjaxLink("sendOrderDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Send order")(MSCompSettings(() => !enableSendOrdStatus, () => false))
  var sendOrder = MSAjaxLink("sendOrder", doSendOrderFunc, doErrorFunc, wmc, toolTip = "Send order")(MSCompSettings(() => enableSendOrdStatus, () => enableSendOrdStatus))

  var exportDisable = MSAjaxLink("exportDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Export (update)")(MSCompSettings(() => !enableExportStatus, () => false))
  var export = MSAjaxLink("export", doExportFunc, doErrorFunc, wmc, toolTip = "Export (update)")(MSCompSettings(() => enableExportStatus, () => enableExportStatus))

  var refresh = MSAjaxLink("refresh", doRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))

  val resendDisable = MSAjaxLink("resendDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Resend")(MSCompSettings(() => !enableResendStatus, () => false))
  val resend = MSAjaxLink("resend", doResendFunc, doErrorFunc, wmc, toolTip = "Resend")(MSCompSettings(() => enableResendStatus, () => enableResendStatus))
  
  /** Set markup ids to the components */
  saveDisable.setOutputMarkupId(true)
  save.setOutputMarkupId(true)
  notifySuppDisable.setOutputMarkupId(true)
  notifySupp.setOutputMarkupId(true)
  sendOrderDisable.setOutputMarkupId(true)
  sendOrder.setOutputMarkupId(true)
  exportDisable.setOutputMarkupId(true)
  export.setOutputMarkupId(true)
  refresh.setOutputMarkupId(true)
  resendDisable.setOutputMarkupId(true)
  resend.setOutputMarkupId(true)

  /** Function to set enable/disable status for a button depending on the order status */
  def setButtonStatus(status: String): Unit = {
    log.debug("DSD Ord setButtonStatus called ...")
    status match {

      case DSD_ORD_OPEN => {
        enableSaveStatus = false
        enableNotifySuppStatus = true; enableSendOrdStatus = true;
        enableExportStatus = false
        enableResendStatus =false
      }
      case DSD_ORD_NOTIFIED => {
        enableSaveStatus = false
        enableNotifySuppStatus = true; enableSendOrdStatus = true;
        enableExportStatus = false
        enableResendStatus =false
      }

      case DSD_ORD_EXPORTED => {
        enableSaveStatus = false
        enableNotifySuppStatus = false; enableSendOrdStatus = false;
        enableExportStatus = true
        enableResendStatus =true
      }
      case _ => {
        enableSaveStatus = false
        enableNotifySuppStatus = false; enableSendOrdStatus = false;
        enableExportStatus = false
        enableResendStatus =false
      }
    } //end of match

    /* user roles implementation*/
    if (!ms.isFullAccess) {
      enableSaveStatus = false
      enableNotifySuppStatus = false; enableSendOrdStatus = false;
      enableExportStatus = false
    }
  } //end of setButtonStatus

}//end of class.