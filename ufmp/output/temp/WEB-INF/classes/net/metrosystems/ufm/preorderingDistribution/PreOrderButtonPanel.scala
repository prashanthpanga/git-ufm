package net.metrosystems.ufm.preorderingDistribution


import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.AttributeModifier
import org.apache.wicket.markup.html.link.PopupSettings
import org.apache.wicket.markup.html.link.Link

class PreOrderButtonPanel(id: String, mainPage: PreOrderingDistScreen) extends MSSaveCancelButtonPanel(id) {
 /** Button form */
  var btnPanelForm = new Form("PreOrderButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)
  
  val mainWmc = new WebMarkupContainer("mainwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(mainPage.isDefBlockVisible)
    }
  } //end of btnwmc  
  mainWmc.setOutputMarkupId(true)
  mainWmc.setOutputMarkupPlaceholderTag(true)
  
  btnPanelForm.add(mainWmc)
  
  def buttonSave1 = if (isSaveEnabled) buttonSave else buttonSaveDisabled
  
  def isArtModified = buttonSave.isVisible()
  def getArtSaveMarkupId = buttonSave.getMarkupId

  var isSaveEnabled = false
  //var isBtnPanelVisiable = false
  var enableSendOrdStatus = false
  var enableReportBtn = true
  
  var wmc = new WebMarkupContainer("buttonwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(mainPage.isArtBlcokVisible)
    }
  } //end of btnwmc  
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)
     var doDefRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("PreOrder Supplier Assignment Def refresh button triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} PreOrder Supplier Assignment  Refresh clicked started.")    
    
    target add mainWmc
    mainPage.removeMsg(target)
    mainPage.doDefRefresh(target)
    log.info(s"${RootAppConstants.TRANS_END} PreOrder Supplier Assignment Refresh clicked ended.")
  }
     var doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }
   /** Adding buttons to the button Panel */
  var refresh = MSAjaxLink("refresh", doDefRefreshFunc, doErrorFunc, mainWmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))
  refresh.setOutputMarkupId(true)

  val backToDef = (target: AjaxRequestTarget) => {
    doBackToDefScreen(target)
  }
  
    def doBackToDefScreen(target: AjaxRequestTarget): Unit = {
    mainPage.removeMsg(target)
    try {
      if (mainPage.buttonPanel.isArtModified && mainPage.isSelectedDef != null && mainPage.buttonPanel.isSaveEnabled) mainPage.doSync(target,false)
      mainPage.isDefBlockVisible = true
      mainPage.isArtBlcokVisible = false
      target.add(mainPage.showDataDefWmc)
      target.add(mainPage.showDataArtWmc)
      target.add(mainPage.buttonPanel.mainWmc)
      target.add(mainPage.buttonPanel.wmc)
      target.appendJavaScript("$('#storeDef').find('.selected').removeClass('selected');$('#storeDef #" + mainPage.selectedDefTabIndex + "').addClass('selected') ")
    } catch {
      case e: Exception => {
        log.error(" doBackToDefScreen() doBackToDefScreen failed , reason:", e)
        mainPage.showErrorMsg("doBackToDefScreen Operation Aborted " + e, target)
      }
    }
  }

  var doArtRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("PreOrder Supplier Assignment  refresh button triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} PreOrder Supplier Assignment  Refresh clicked started.")    
    isSaveEnabled = false
    target add wmc
    mainPage.removeMsg(target)
    mainPage.doArtRefresh(target)
    log.info(s"${RootAppConstants.TRANS_END} PreOrder Supplier Assignment Refresh clicked ended.")
  }
  


  var doSaveFunc = (target: AjaxRequestTarget) => {
    log.debug("PreOrder Supplier Assignment  back button triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} PreOrder Supplier Assignment  save clicked started.")
    mainPage.removeMsg(target)
    mainPage.doSync(target,false)
    isSaveEnabled = false;
    target add wmc
    log.info(s"${RootAppConstants.TRANS_END} PreOrder Supplier Assignment save clicked ended.")
  }
 
   val doSendOrderFunc = (target: AjaxRequestTarget) => {
    log.debug("Supplier Assignment send update triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} PreOrder Supplier Assignment  Send order clicked started.")
    mainPage.doSync(target,true)
    mainPage.doSendOrder(target)
    log.info(s"${RootAppConstants.TRANS_END}PreOrder Supplier Assignment  Send order clicked ended.")
  }

  val doExportFunc = (target: AjaxRequestTarget) => {
    log.debug("Supplier Assignment send update triggered")
  //  operation.doExport(target)
  }
  
   /* To enable/disable the save button */
   def setSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {
    this.isSaveEnabled = isSaveReq
    target.add(wmc)
  } //end of setSaveEnabled 
   
   /* To enable/disable the save button */
   def setSendOrderBtnStatus(isExportReq: Boolean, target: AjaxRequestTarget) = {
    this.enableSendOrdStatus = isExportReq
    target.add(wmc)
  } //end of setSaveEnabled 

  
 
  
  var doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  

  /** Adding buttons to the button Panel */
  var buttonSaveDisabled = MSAjaxLink("okbtnDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Save")(MSCompSettings(() => !isSaveEnabled, () => !isSaveEnabled))
  var buttonSave = MSAjaxLink("okbtn", doSaveFunc, doErrorFunc, wmc, toolTip = "Save")(MSCompSettings(() => isSaveEnabled, () => isSaveEnabled))
  var buttonRefresh = MSAjaxLink("cancelbtn", doArtRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))
 
  val sendOrderDisable = MSAjaxLink("ArtDcSendOrderDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Send order")(MSCompSettings(() => !enableSendOrdStatus, () => false))
  val sendOrder = MSAjaxLink("ArtDcSendOrder", doSendOrderFunc, doErrorFunc, wmc, toolTip = "Send order")(MSCompSettings(() => enableSendOrdStatus, () => enableSendOrdStatus))
  
  val preOrderDisableSetting = MSCompSettings(() => { !enableReportBtn }, () => {false})
  var preOrderDisable = MSAjaxLink("PreOrderAssignmentReportDisable", doDisableFunc, doErrorFunc,wmc,toolTip = "Report")(preOrderDisableSetting)
  preOrderDisable.setOutputMarkupId(true)
  wmc.add(preOrderDisable)
  
  val storeBackToArt = MSAjaxLink("artBackToDef", backToDef, doErrorFunc, wmc, mainPage.getKeyVal("doYouWantToSaveAndLeaveThePage"), getArtSaveMarkupId, toolTip = "Back to Definition")(MSCompSettings(() => true, () => true))
  
  
  /* Adding preOrder Assigenment report disable button to the button Panel */
/* Using the Link component, as AjaxLink does not opens a new window*/

  var PreOrderAssignmentReport = new Link("PreOrderAssignmentReport") {

    def onClick() {
      log.debug("Report button Clicked........")
      mainPage.doReport()
    }

    override def onConfigure() = {
      setVisibilityAllowed(enableReportBtn)
      setEnabled(true)
    }
  }

  /* Sets the pop up settings*/
  var popupSett = new PopupSettings("_storereport", PopupSettings.RESIZABLE | PopupSettings.SCROLLBARS)
  popupSett.setHeight(300)
  popupSett.setWidth(300)
  PreOrderAssignmentReport.setPopupSettings(popupSett)

  /* Sets the target as blank, so that it opens in a new window*/
  PreOrderAssignmentReport.add(AttributeModifier.replace("target", "_blank"));
  PreOrderAssignmentReport.setOutputMarkupId(true)
  wmc.add(PreOrderAssignmentReport)
  
  /** Set markup ids to the components */
  buttonRefresh.setOutputMarkupId(true)
  buttonSave.setOutputMarkupId(true)
  buttonSaveDisabled.setOutputMarkupId(true)
  sendOrderDisable.setOutputMarkupId(true)
  sendOrder.setOutputMarkupId(true)
  storeBackToArt.setOutputMarkupId(true)
}