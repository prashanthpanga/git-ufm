package net.metrosystems.ufm.vkpricemaintenance

import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.link.MSAjaxLink

class VKPMButtonPanel(id: String, ms: VKPMScreen) extends MSSaveCancelButtonPanel(id) {
  var enableSaveStatus: Boolean = _
  var enableExportStatus: Boolean = _
  var enableResendStatus: Boolean = _
  var enableStoregroupReq = true
  var enableSAScreenReq=ms.isSAFilter
  var enableSTASScreenReq=ms.isSTASFilter
  var operation = new VKPMOperations(ms)
  def buttonSave = { if (enableSaveStatus) save else saveDisable }

  enableExportStatus = ms.mdArtLb.flatMap(_.dcList).flatMap(_.storeList).filter(ele => ele.status == "NEW").size > 0 
  
  /** Button form */
  val btnPanelForm = new Form("SAButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  var isDataExists = (ms.mdArtLb != null && ms.mdArtLb.size > 0)
  var isArtBlockVisible = true

  /** Container to hold the button components of SA */
  val artWmc = new WebMarkupContainer("artwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDataExists && isArtBlockVisible)
    }
  } //end of btnwmc  
  artWmc.setOutputMarkupId(true)
  artWmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(artWmc)

  /** to set button panel according to order status*/
  val doSaveFunc = (target: AjaxRequestTarget) => {
    log.debug("VK Price maintenance save triggered")
    operation.doSave(target)
  }

  val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("VK Price maintenance refresh triggered")
    ms.removeMsg(target)
    operation.doArtRefresh(target)
  }

  val doExportFunc = (target: AjaxRequestTarget) => {
    log.debug("VK Price maintenance export triggered")
    operation.doExport1(target)
  }
  
 val doResendFunc = (target: AjaxRequestTarget) => {
    log.debug("VK Price maintenance resend triggered")
    //operation.doExport(target)
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  val saveDisable = MSAjaxLink("ArtSaveDisable", doDisableFunc, doErrorFunc, artWmc, toolTip = "Save")(MSCompSettings(() => !enableSaveStatus, () => false))
  val save = MSAjaxLink("ArtSave", doSaveFunc, doErrorFunc, artWmc, toolTip = "Save")(MSCompSettings(() => enableSaveStatus, () => enableSaveStatus))

  val refresh = MSAjaxLink("ArtRefresh", doRefreshFunc, doErrorFunc, artWmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))

  var exportDisable = MSAjaxLink("exportDisable", doDisableFunc, doErrorFunc, artWmc, toolTip = "Export (update)")(MSCompSettings(() => !enableExportStatus, () => false))
  var export = MSAjaxLink("export", doExportFunc, doErrorFunc, artWmc, toolTip = "Export (update)")(MSCompSettings(() => enableExportStatus, () => enableExportStatus))
  
  val resendDisable = MSAjaxLink("resendDisable", doDisableFunc, doErrorFunc, artWmc, toolTip = "Resend")(MSCompSettings(() => !enableResendStatus, () => false))
  val resend = MSAjaxLink("resend", doResendFunc, doErrorFunc, artWmc, toolTip = "Resend")(MSCompSettings(() => enableResendStatus, () => enableResendStatus))
  
  
 
  artWmc.add( MSAjaxLink("storegroup",
    (target: AjaxRequestTarget) => {
      log.debug("Show Storegroup Screen")
      operation.doShowStoreGroup(target)
    },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },artWmc,toolTip=ms.getKeyVal("STGScreen"))(MSCompSettings(() => enableStoregroupReq, () => true)))
    
    
   artWmc.add( MSAjaxLink("SAScreen",
    (target: AjaxRequestTarget) => {
      log.debug("Show SAScreen Screen")
     operation.doShowSAScreen(target)
    },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },artWmc,toolTip=ms.getKeyVal("backToSAScreen"))(MSCompSettings(() => enableSAScreenReq, () => enableSAScreenReq)))
    
    artWmc.add( MSAjaxLink("STASScreen",
    (target: AjaxRequestTarget) => {
      log.debug("Show STAS Screen")
     operation.doShowSTASScreen(target)
    },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },artWmc,toolTip=ms.getKeyVal("backToSTASScreen"))(MSCompSettings(() => enableSTASScreenReq, () => enableSTASScreenReq)))
  
  /** Set markup ids to the components */
  saveDisable.setOutputMarkupId(true)
  save.setOutputMarkupId(true)
  refresh.setOutputMarkupId(true)
  exportDisable.setOutputMarkupId(true)
  export.setOutputMarkupId(true)
  resendDisable.setOutputMarkupId(true)
  resend.setOutputMarkupId(true)
 
  
  /** Function to set enable/disable status for a button depending on the order status */

  def setSaveButtonStatus(status:Boolean,target:AjaxRequestTarget): Unit = {
    enableSaveStatus= status
    target add artWmc
  }
  
   def setExportButtonStatus(status:Boolean,target:AjaxRequestTarget): Unit = {
    enableExportStatus = status
     target add artWmc
  }

 /** Function to set enable/disable status for a button depending on the order status */
  def setResendButtonStatus(status: Boolean, target: AjaxRequestTarget): Unit = {
    enableResendStatus = status
    target add artWmc
  }
  
}