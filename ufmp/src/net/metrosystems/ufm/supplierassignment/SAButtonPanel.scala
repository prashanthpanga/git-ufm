package net.metrosystems.ufm.supplierassignment

import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.supplierassignment.entity.SAOperations
import org.apache.wicket.ajax.attributes.AjaxCallListener
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.util.UFMLogger
import SAButtonPanel.log

object SAButtonPanel {
	val log = UFMLogger.namedLog(classOf[SAButtonPanel].getCanonicalName())	
}

/**
 * Class to maintain the button panel actions related to Supplier Assignment
 */
class SAButtonPanel(id: String, ms: SAScreen) extends MSSaveCancelButtonPanel(id) {

  /** Button form */
  val btnPanelForm = new Form("SAButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  var isDataExists = (ms.mdArtDcSaLb != null && ms.mdArtDcSaLb.size > 0)
  var isArtDCBlockVisible = true

  var enableAddArtStatus: Boolean = true
  var enableNotifySuppStatus: Boolean = _
  var enableSendToDSD: Boolean = true
  var enableSendOrdStatus: Boolean = _
  // var enableExportStatus: Boolean = _
  var enableCalculate: Boolean = _
  var enableArtDcSaveStatus: Boolean = _
  var enableStoreSaveStatus: Boolean = _
  var enableKeyDist:Boolean= _
  var operation = new SAOperations(ms)
  /** To Set buttons Status based on */
  setButtonStatus()

  /** Container to hold the button components of SA */
  val artWmc = new WebMarkupContainer("artwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDataExists && isArtDCBlockVisible)
    }
  } //end of btnwmc  
  artWmc.setOutputMarkupId(true)
  artWmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(artWmc)

  /** to set button panel according to order status*/
  //setButtonStatus(operation.getCurrentStatus)

  enableKeyDist=  (!ms.isHistoryData && ms.saArtList._masterList.filter (_.dcList.filter ( x => x.quantityGap>0 ).size>0).size>0) 
  
  val doSaveFunc = (target: AjaxRequestTarget) => {
    log.debug("Supplier Assignment save triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Supplier Assignment save clicked started.")
    operation.doSave4ArtLevel(target)
    log.info(s"${RootAppConstants.TRANS_END} Supplier Assignment save clicked ended.")
  }

  val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Supplier Assignment refresh triggered")
    ms.removeMsg(target)
    log.info(s"${RootAppConstants.TRANS_BEGIN} Supplier Assignment refresh clicked started.")
    operation.doArtDCRefresh(target,true)
    log.info(s"${RootAppConstants.TRANS_END} Supplier Assignment refresh clicked ended.")
  }

  val doAddArtFunc = (target: AjaxRequestTarget) => {
    log.debug("Add Project Article triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Supplier Assignment Addart clicked started.")
    operation.doAddArt(target)
    log.info(s"${RootAppConstants.TRANS_END} Supplier Assignment Addart clicked started.")
  }

  val doNotifySuppFunc = (target: AjaxRequestTarget) => {
    log.debug("Supplier Assignment Notify triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Supplier Assignment Notify clicked started.")
    operation.doNotifyOrder(target)
    log.info(s"${RootAppConstants.TRANS_END} Supplier Assignment Notify clicked ended.")
  }

  val doSendOrderFunc = (target: AjaxRequestTarget) => {
    log.debug("Supplier Assignment send update triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Supplier Assignment Send order clicked started.")
    operation.doSendOrder(target)
    log.info(s"${RootAppConstants.TRANS_END} Supplier Assignment Send order clicked ended.")
  }

  val doExportFunc = (target: AjaxRequestTarget) => {
    log.debug("Supplier Assignment send update triggered")
    operation.doExport(target)
  }

  val doCalcFunc = (target: AjaxRequestTarget) => {
    log.debug("SA Calculation triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Supplier Assignment calculation clicked started.")
    operation.doCalcuAtStrore(target)
    log.info(s"${RootAppConstants.TRANS_END} Supplier Assignment calculation clicked ended.")
  }

  val doSendToDSDFunc = (target: AjaxRequestTarget) => {
    log.debug("SA SendToDSD triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Supplier Assignment SendToDSD clicked started.")
    try {
      if (ms.buttonPanel.isStoreCalcDone) {
        val selDSDList = ms.saArtList.getCurrentIndexArticle.dcList.flatMap(_.stores).flatMap(_.supplierList).filter(ele => (ele.isDSDSelected && (ele.orderQuantity > 0f)))
        if (selDSDList.size > 0) {

          ms.callDsdModalPanel(target)

        } else {
          ms.showInfo("noDSDChkBxSelted", target)
        }
      } else {
        ms.showInfo("storesAssignQtyIsChanged", target)
      }
    } catch {
      case e: Exception => {
        log.error(" doSendToDSD() operation failed, reason: ", e)
        ms.showErrorMsg("Send to DSD Operation Aborted " + e, target)
      }
    }
   log.info(s"${RootAppConstants.TRANS_END} Supplier Assignment SendToDSD clicked ended.")
  }
/*condition checking for sendToDSD Alert BoX*/
  def sendToDSD = new AjaxCallListener {
    override def getPrecondition(comp: Component): CharSequence = {
      var conMsg = ms.getKeyVal("areYouSureDoYouWantToExportDSD")
      val entity = ms.getSelFilterEntity()
      if (entity.assortType == RootAppConstants.BBXDDSD) {
        "if(!confirm('" + conMsg + "')) {return false;}"
      } else ""
    }
  }
   
val sendtoDSD = MSCompSettings(() => enableSendToDSD, () => enableSendToDSD)

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  val saveDisable = MSAjaxLink("ArtDcSaveDisable", doDisableFunc, doErrorFunc, artWmc, toolTip = "Save")(MSCompSettings(() => !enableArtDcSaveStatus, () => false))
  val save = MSAjaxLink("ArtDcSave", doSaveFunc, doErrorFunc, artWmc, toolTip = "Save")(MSCompSettings(() => enableArtDcSaveStatus, () => enableArtDcSaveStatus))

  val addArtDisable = MSAjaxLink("addArtDisable", doDisableFunc, doErrorFunc, artWmc, toolTip = "Add Article")(MSCompSettings(() => !enableAddArtStatus, () => false))
  val addArt = MSAjaxLink("addArt", doAddArtFunc, doErrorFunc, artWmc, toolTip = "Add Article")(MSCompSettings(() => enableAddArtStatus, () => enableAddArtStatus))

  val notifySuppDisable = MSAjaxLink("ArtDcNotifyDisable", doDisableFunc, doErrorFunc, artWmc, toolTip = "Notify supplier")(MSCompSettings(() => !enableNotifySuppStatus, () => false))
  val notifySupp = MSAjaxLink("ArtDcNotify", doNotifySuppFunc, doErrorFunc, artWmc, toolTip = "Notify supplier")(MSCompSettings(() => enableNotifySuppStatus, () => enableNotifySuppStatus))

  /*val sendToDSDDisable = MSAjaxLink("ArtDcSendToDSDDisable", doDisableFunc, doErrorFunc, artWmc, toolTip = "Send To DSD")(MSCompSettings(() => !enableSendToDSD, () => false))
  val sendToDSD = MSAjaxLink("ArtDcSendToDSD", doSendToDSDFunc, doErrorFunc, artWmc, toolTip = "Send To DSD")(MSCompSettings(() => enableSendToDSD, () => enableSendToDSD))*/

  val sendOrderDisable = MSAjaxLink("ArtDcSendOrderDisable", doDisableFunc, doErrorFunc, artWmc, toolTip = "Send order")(MSCompSettings(() => !enableSendOrdStatus, () => false))
  val sendOrder = MSAjaxLink("ArtDcSendOrder", doSendOrderFunc, doErrorFunc, artWmc, toolTip = "Send order")(MSCompSettings(() => enableSendOrdStatus, () => enableSendOrdStatus))

  /* val exportDisable = MSAjaxLink("ExportDisable", doDisableFunc, doErrorFunc, artWmc, toolTip = "Export")(MSCompSettings(() => !enableExportStatus, () => false))
  val export = MSAjaxLink("Export", doExportFunc, doErrorFunc, artWmc, toolTip = "Export")(MSCompSettings(() => enableExportStatus, () => enableExportStatus))*/

  val refresh = MSAjaxLink("ArtDcRefresh", doRefreshFunc, doErrorFunc, artWmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))
 
  val saExpStatusRed = MSAjaxLink("saExpRed", doDisableFunc, doErrorFunc, artWmc, toolTip = "Export running")(MSCompSettings(() => (ms.selFLEnty.saAssortExpStatus == 1), () => false))
  val saExpStatusGreen = MSAjaxLink("saExpGreen", doSaveFunc, doErrorFunc, artWmc, toolTip = "Export done")(MSCompSettings(() => (ms.selFLEnty.saAssortExpStatus == 2), () => false))
  
  
     val doKeyDist = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} Key Dist. process started.")
    ms.doKeyDist(target)
    log.info(s"${RootAppConstants.TRANS_END} Key Dist. process end.")
  }
   
    val keyDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val keyErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }
  
  val keyDistDisable = MSAjaxLink("keyDistDisable", keyDisableFunc, keyErrorFunc, artWmc, toolTip = "KeyDist For All % Stores")(MSCompSettings(() => !enableKeyDist, () => false))
  val keyDist = MSAjaxLink("keyDist", doKeyDist, keyErrorFunc, artWmc, toolTip = "KeyDist For All % Stores")(MSCompSettings(() => enableKeyDist, () => enableKeyDist))
  keyDistDisable.setOutputMarkupId(true)
  keyDist.setOutputMarkupId(true)
    
     artWmc.add( MSAjaxLink("ShowVKPMDisable",
    (target: AjaxRequestTarget) => {
      log.debug("Show Stock Order Screen Disable")
    },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },artWmc,toolTip="Go To SPMS")(MSCompSettings(() => ms.isHistoryData, () => true)))
    
  
    
    
    
     artWmc.add( MSAjaxLink("ShowVKPM",
    (target: AjaxRequestTarget) => {
      log.debug("Show Stock Order Screen")      
     // operation.doSave4ArtLevel(target)
      ms.showVKPMScreen(target)
     /* mainPage.stockAssignArtList.isArtListChanged match {
        case true  => {
          mainPage.showInfo("stasSaveConfirmationMsg", target)
          if(mainPage.validate.isDataChangeAllowed(mainPage.getSelFilterEntity(), target)) {
            log.info("Data is changed in STAS to STOC operation and before moving to Stock Order Screen, the stas changes are saved successfully *******  ")
            if (mainPage.doSaveArtDc(target, true)) mainPage.doShowStockOrder(target)
            
          } 
        }
        case false =>  mainPage.doShowStockOrder(target)
               
      }   */   
    },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },artWmc,toolTip="Go To SPMS")(MSCompSettings(() => !ms.isHistoryData, () => true)))
    
  
  /** Set markup ids to the components */
  saveDisable.setOutputMarkupId(true)
  save.setOutputMarkupId(true)
  addArtDisable.setOutputMarkupId(true)
  addArt.setOutputMarkupId(true)
  notifySuppDisable.setOutputMarkupId(true)
  notifySupp.setOutputMarkupId(true)
  sendOrderDisable.setOutputMarkupId(true)
  sendOrder.setOutputMarkupId(true)
  /*  exportDisable.setOutputMarkupId(true)
  export.setOutputMarkupId(true)*/
  refresh.setOutputMarkupId(true)
  saExpStatusRed.setOutputMarkupId(true)
  saExpStatusGreen.setOutputMarkupId(true)
  /** Container to hold the button components of SA */
  val stWmc = new WebMarkupContainer("storewmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDataExists && !isArtDCBlockVisible)
    }
  } //end of btnwmc  
  stWmc.setOutputMarkupId(true)
  stWmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(stWmc)

  /** to set button panel according to order status*/
  //setButtonStatus(operation.getCurrentStatus)

  val doStoreSaveFunc = (target: AjaxRequestTarget) => {
    log.debug("Supplier Assignment store level save is triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Supplier Assignment store save clicked started.")
    operation.doSave4StoreLevel(target)
    log.info(s"${RootAppConstants.TRANS_END} Supplier Assignment store save clicked ended.")
  }

  val doStoreRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Supplier Assignment refresh triggered")
    ms.removeMsg(target)
    log.info(s"${RootAppConstants.TRANS_BEGIN} Supplier Assignment store refresh clicked started.")
    operation.doStoreRefresh(target)
    log.info(s"${RootAppConstants.TRANS_END} Supplier Assignment store refresh clicked ended.")
  }
  val doStoreSendToDSDFunc = (target: AjaxRequestTarget) => {
    log.debug("SA  SendToDSD triggered")
    //operation.doExport(target)
  }
  val doBackToArtFunc = (target: AjaxRequestTarget) => {
    log.debug("SA  SendToDSD triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Supplier Assignment backtoArt clicked started.")
    operation.doBackToArt(target)
    log.info(s"${RootAppConstants.TRANS_END} Supplier Assignment backtoArt clicked ended.")
  }


  /** Adding buttons to the button Panel */

  val storeSaveDisable = MSAjaxLink("storeSaveDisable", doDisableFunc, doErrorFunc, stWmc, toolTip = "Save")(MSCompSettings(() => !enableStoreSaveStatus, () => false))
  val storeSave = MSAjaxLink("storeSave", doStoreSaveFunc, doErrorFunc, stWmc, toolTip = "Save")(MSCompSettings(() => enableStoreSaveStatus, () => enableStoreSaveStatus))

  val storeCalcDisable = MSAjaxLink("storeCalcDisable", doDisableFunc, doErrorFunc, stWmc, toolTip = "Calculate")(MSCompSettings(() => !enableCalculate, () => false))
  val storeCalc = MSAjaxLink("storeCalc", doCalcFunc, doErrorFunc, stWmc, toolTip = "Calculate")(MSCompSettings(() => enableCalculate, () => enableCalculate))

  val storeSendToDSDDisable = MSAjaxLink("storeSendToDSDDisable", doDisableFunc, doErrorFunc, stWmc, toolTip = "Send To DSD")(MSCompSettings(() => !enableSendToDSD, () => false))
  val storeSendToDSD = MSAjaxLink("storeSendToDSD", doSendToDSDFunc, doErrorFunc, toolTip = "Send To DSD", stWmc)(MSAjaxSettings(sendToDSD,sendtoDSD))

  val storeRefresh = MSAjaxLink("storeRefresh", doStoreRefreshFunc, doErrorFunc, stWmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))
  val storeBackToArt = MSAjaxLink("storeBackToArt", doBackToArtFunc, doErrorFunc, stWmc, ms.getKeyVal("doYouWantToSaveAndLeaveThePage"),getStoreSaveMarkupId, "Back to Art Screen" )(MSCompSettings(() => true, () => true))

  /** Set markup ids to the components */
  storeSaveDisable.setOutputMarkupId(true)
  storeSave.setOutputMarkupId(true)
  storeCalcDisable.setOutputMarkupId(true)
  storeCalc.setOutputMarkupId(true)
  storeSendToDSDDisable.setOutputMarkupId(true)
  storeSendToDSD.setOutputMarkupId(true)
  storeRefresh.setOutputMarkupId(true)
  storeBackToArt.setOutputMarkupId(true)

  /* To enable/disable the save button */
  def setBtnVisibility(isArtDCView: Boolean, target: AjaxRequestTarget) = {
    this.isArtDCBlockVisible = isArtDCView
    target.add(artWmc)
    target.add(stWmc)
  } //end of setSaveEnabled

  /** Function to set enable/disable status for a button depending on the order status */
  def setButtonStatus(status: String = ""): Unit = {
    log.debug("Supplier Assignment setButtonStatus called ...")
    enableNotifySuppStatus = false; enableSendOrdStatus = false
    if (ms.selFLEnty != null && ms.getSAReadGlue != null) {
      val isNewOrdersExist = ms.getSAReadGlue.getOrderStatus("'NEW', 'NOTIFIED'")
      if (isNewOrdersExist) { enableNotifySuppStatus_=(true); enableSendOrdStatus_=(true) }
      else {
        val isOrderedOrdersExist = ms.getSAReadGlue.getOrderStatus("'ORDERED', 'EXP_TD','EXP_MDLS'")
        val isNewExpPreOrdersExist = ms.getSAReadGlue.getPreOrderStatus()

        if (isOrderedOrdersExist) { enableNotifySuppStatus_=(false); enableSendOrdStatus_=(true) }
        else if (isNewExpPreOrdersExist._1 && !isNewExpPreOrdersExist._2) { enableNotifySuppStatus_=(false); enableSendOrdStatus_=(true) }
        else if (isNewExpPreOrdersExist._2) { enableNotifySuppStatus_=(false); enableSendOrdStatus_=(false); }
        else {
          val isExpOrdersExist = ms.getSAReadGlue.getOrderStatus("'EXP'")
          if (isExpOrdersExist) { enableNotifySuppStatus_=(false); enableSendOrdStatus_=(false) ;this.enableKeyDist=false}
        }
      }
    }
    // user roles implementation
    if (ms.isHistoryData) {
      enableAddArtStatus = false; enableNotifySuppStatus = false; enableSendToDSD = false
      enableSendOrdStatus = false; enableCalculate = false
      enableArtDcSaveStatus = false; enableStoreSaveStatus = false
    }
  } //end of setButtonStatus

 
  /* To enable/disable the calc button */
  def setCalcBtnStatus(isCalcReq: Boolean, target: AjaxRequestTarget) = {
    this.enableCalculate = isCalcReq
    target.add(stWmc)
  } //end of setSaveEnabled
  /* To enable/disable the calc button */
  def setSendToDSDBtnStatus(isDSDReq: Boolean, target: AjaxRequestTarget) = {
    this.enableSendToDSD = isDSDReq
    target.add(stWmc)
  } //end of setSaveEnabled

  /* To enable/disable the art dc save button */
  def setArtDcSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {
    this.enableArtDcSaveStatus = isSaveReq
    this.enableKeyDist =ms.saArtList._masterList.filter (_.dcList.filter ( x => x.quantityGap>0 ).size>0).size>0
    target.add(artWmc)
  } //end of setSaveEnabled

  /* To enable/disable the store save button */
  def setStoreSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {
    this.enableStoreSaveStatus = isSaveReq
    target.add(stWmc)
  } //end of setSaveEnabled

  /* To enable/disable the add article button */
  def setAddArticleBtnStatus(isAddArtReq: Boolean, target: AjaxRequestTarget) = {
    this.enableAddArtStatus = isAddArtReq
    target.add(artWmc)
  } //end of setSaveEnabled

  def setArtDcKeyDist(isKey: Boolean, target: AjaxRequestTarget) = {
    this.enableKeyDist = (isKey && !ms.isHistoryData)
    target.add(artWmc)
    target.add(stWmc)
  }
  def isStoreModified(): Boolean = storeSave.isVisible()

  def isStoreCalcDone(): Boolean = !enableCalculate

  /**
   * To get he store panel save button markupid
   */
  def getStoreSaveMarkupId = { storeSave.getMarkupId() }
   
  /**
   * To get he store panel calculation button markupid
   */
  def getStoreCalcMarkupId = { storeCalc.getMarkupId() }

  override def buttonSave = {
    if (isArtDCBlockVisible) {
      if (save.isEnabled()) { save }
      else saveDisable
    } else if (storeSave.isEnabled()) { storeSave }
    else storeSaveDisable

  }

}//end of class.