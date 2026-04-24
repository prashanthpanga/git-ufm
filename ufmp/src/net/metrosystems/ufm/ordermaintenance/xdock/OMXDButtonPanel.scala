package net.metrosystems.ufm.ordermaintenance.xdock

import scala.annotation.implicitNotFound
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.ordermaintenance.OMBaseButtonPanel
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.ufm.ordermaintenance.comp.OMConfirmPanel
import java.util.Date
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.behavior.KeyBehavior
import net.metrosystems.base.web.RootAppConstants


/**
 * Class to maintain the button panel actions related to Order maintenance
 * each button panel class in order maintenance has to be extended this class.
 */
class OMXDButtonPanel(id:String, ms:OMScreen) extends OMBaseButtonPanel(id) {
  val panel = ms.xdPnl
  val artPnl = ms.xdArtPnl
  val dcPnl =ms.xdDcPanel
  /* Button form */
  val btnPanelForm = new Form("OMButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  val STATUS_NONE = "NONE"
  val ART_VIEW    = "ART_VIEW"
  val ST_VIEW     = "ST_VIEW"
  
  var restrictedButtons: Boolean = false 
    
  var artEnSaveStatus:Boolean   = _
  var artEnAddArtStatus:Boolean = _
  var artEnDelStatus:Boolean    = _
  
  var artEnPrQtyUpdStatus:Boolean = _
  //var artEnPrUpdStatus:Boolean = _
  
  var artEnNotifyStatus:Boolean = _
  var artEnExportStatus:Boolean = _
  var enableResendStatus:Boolean = _
  
  var stEnSaveStatus:Boolean   = _
  var stEnCalcStatus:Boolean   = _
  
  var showArticleView:Boolean  = panel.showArtView
  
  var operation = new OMXDOperations(ms)
  var btn_status_mode = ""
    
  setButtonStatus(operation.getCurrentStatus)
 if (ms.xdArtPnl._masterList.size > 0) {
    artEnAddArtStatus = ms.xdArtPnl._masterList.head.distDelDay.compareTo(new Date())>=0;
      artEnDelStatus = ms.xdArtPnl._masterList.head.distDelDay.compareTo(new Date())>=0;
    }

  /* Add the model window */
  val confirmModal: MSModalWindow = new MSModalWindow("confirmModal")
  btnPanelForm add confirmModal
  
  
  /* Container to hold the button components for Article and Dc block */
  val artwmc = MSWebMarkupContainer("artwmc") (MSCompSettings(() => (showArticleView && ms.isDataExists), () => true))
  artwmc.setOutputMarkupId(true)
  artwmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(artwmc)
  
  /* Container to hold the button components for Article and Dc block */
  val stwmc = MSWebMarkupContainer("storewmc") (MSCompSettings(() => (!showArticleView && ms.isDataExists), () => true))
  stwmc.setOutputMarkupId(true)
  stwmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(stwmc)

  val doArtSaveFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    log.info(s"${RootAppConstants.TRANS_BEGIN} OMXD art save process started")
    restrictedButtons = false
    operation.doArtSave(target)
    if (ms.xdArtPnl._masterList.size > 0) {
      artEnAddArtStatus = ms.xdArtPnl._masterList.head.distDelDay.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), ms.xdArtPnl._masterList.head.distDelDay) && !STATUS_GRE.equals(ms.xdArtPnl._masterList.head.distOrdStatus));
      artEnDelStatus = ms.xdArtPnl._masterList.head.distDelDay.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), ms.xdArtPnl._masterList.head.distDelDay) && !STATUS_GRE.equals(ms.xdArtPnl._masterList.head.distOrdStatus));
    }
    log.info(s"${RootAppConstants.TRANS_END} OMXD art save process ended")
  }

  val doArtRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Stoc Ord artRefresh triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} OMXD art refresh process started")
    restrictedButtons = false
    ms.removeMsg(target)
    operation.doArtRefresh(target)
     if (ms.xdArtPnl._masterList.size > 0) {
    artEnAddArtStatus =ms.xdArtPnl._masterList.head.distDelDay.compareTo(new Date())>=0|| (DateUtil.isSameDay(new Date(), ms.xdArtPnl._masterList.head.distDelDay) && !STATUS_GRE.equals(ms.xdArtPnl._masterList.head.distOrdStatus));
      artEnDelStatus = ms.xdArtPnl._masterList.head.distDelDay.compareTo(new Date())>=0|| (DateUtil.isSameDay(new Date(), ms.xdArtPnl._masterList.head.distDelDay) && !STATUS_GRE.equals(ms.xdArtPnl._masterList.head.distOrdStatus));
    }
   log.info(s"${RootAppConstants.TRANS_END} OMXD art refresh process ended")
  }

  val doArtAddArtFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    ms.openModalSearch(ms.articleSearch, target)
  }
  
  val doArtDeleteFunc = (target: AjaxRequestTarget) => {
    /* To open a model dialog */
    ms.removeMsg(target)
    operation.doArtDelete(target)
  }
  
  val doArtQtyUpdFunc = (target: AjaxRequestTarget) => {restrictedButtons = true; qtyOrPriceUpd(target)}
  val doArtPrUpdFunc  = (target: AjaxRequestTarget) => {restrictedButtons = true; qtyOrPriceUpd(target)}
  
  val doArtNotifyFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    /* DO NOTIFY OPERATIONS HERE */
    operation.doNotifyOrders(target)
    
  } 
  
  val doArtExportFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    /* DO SEND ORDERS HERE */
    operation.doSendOrder(target)
  }
  
    val doResendFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    operation.doResend(target) 
  }


  /* Store functions starts here */
  val doStSaveFunc = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} OMXD store save process started")
    ms.removeMsg(target)
    operation.doStSave(target)
    log.info(s"${RootAppConstants.TRANS_END} OMXD store save process ended")
  }

  val doStRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Stoc Ord artRefresh triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} OMXD store refresh process started")
    ms.removeMsg(target)
    restrictedButtons = false
    if(ms.isNewDist) operation.doStRefreshForRush(target)
    else operation.doStRefresh(target)
    if (ms.xdArtPnl._masterList.size > 0) {
      artEnAddArtStatus = ms.xdArtPnl._masterList.head.distDelDay.compareTo(new Date())>=0|| (DateUtil.isSameDay(new Date(), ms.xdArtPnl._masterList.head.distDelDay) && !STATUS_GRE.equals(ms.xdArtPnl._masterList.head.distOrdStatus));
      artEnDelStatus = ms.xdArtPnl._masterList.head.distDelDay.compareTo(new Date())>=0|| (DateUtil.isSameDay(new Date(), ms.xdArtPnl._masterList.head.distDelDay) && !STATUS_GRE.equals(ms.xdArtPnl._masterList.head.distOrdStatus));
    }
    log.info(s"${RootAppConstants.TRANS_END} OMXD store refresh process ended")
  }
  
  val doStCalcFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    operation.doStCalc(target)
  }

  val doStBackToArtViewFunc = (target: AjaxRequestTarget) => {
    log.debug("Stoc Ord artRefresh triggered")
    ms.removeMsg(target)
    operation.doStBackToArtView(target)
  }
  
  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc   = (target: AjaxRequestTarget) => { log.debug("********Error occurred**********") }
  
//  val openArtConfirmDialogFunc = (target: AjaxRequestTarget) => { 
//    val filterEnty = ms.getFilterEntity.get
//    (filterEnty.isRushUpd && operation.isArtViewSplitMsgRequired) match {
//      case true => openConfirmDialog(target, ART_VIEW)
//      case _    => doArtSaveFunc(target)
//    }  
//  }
//  
//  val openStConfirmDialogFunc = (target: AjaxRequestTarget) => { 
//    val filterEnty = ms.getFilterEntity.get
//    (filterEnty.isRushUpd && operation.isStViewSplitMsgRequired) match {
//      case true => openConfirmDialog(target, ST_VIEW)
//      case _    => doStSaveFunc(target)
//    }  
//  }
  
  /* Adding buttons to the button Panel*/
  var artSaveDisable = MSAjaxLink("artSaveDisable", doDisableFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("save"))(MSCompSettings(() => !artEnSaveStatus, () => false))
  
  //var artSave = MSAjaxLink("artSave", doArtSaveFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("save")) (MSCompSettings(() => artEnSaveStatus, () => artEnSaveStatus))
//  var artSave = MSAjaxLink("artSave", doArtSaveFunc, doErrorFunc, artwmc, ms.getKeyVal("omxdMixStoreConfirm"), operation.isArtSaveMsgReq , toolTip=ms.getKeyVal("save")) (MSCompSettings(() => artEnSaveStatus, () => artEnSaveStatus))
  val artSaveASettings = MSAjaxSettings(ConfirmationListener(ms,"omxdMixStoreConfirm", operation.isArtSaveMsgReq), MSCompSettings(() => artEnSaveStatus, () => artEnSaveStatus))
  val artSave = MSAjaxLink("artSave", doArtSaveFunc, doErrorFunc, artwmc,ms.getKeyVal("save"))(artSaveASettings)
  
  
  var artRefresh = MSAjaxLink("artRefresh", doArtRefreshFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("refresh"))(MSCompSettings(() => true, () => true))
  var artAddArtDisable = MSAjaxLink("artAddArtDisable", doDisableFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("add"))(MSCompSettings(() => (!artEnAddArtStatus && !ms.isNewDist), () => false))
  var artAddArt = MSAjaxLink("artAddArt", doArtAddArtFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("add"))(MSCompSettings(() => (artEnAddArtStatus && !ms.isNewDist), () => artEnAddArtStatus))
  var artDelDisable = MSAjaxLink("artDelDisable", doDisableFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("delete"))(MSCompSettings(() => (!artEnDelStatus && !ms.isNewDist), () => false))
  var artDel = MSAjaxLink("artDel", doArtDeleteFunc, doErrorFunc, artwmc, ms.getKeyVal("omDeleteMsg"), toolTip=ms.getKeyVal("delete"))(MSCompSettings(() => (artEnDelStatus&& !ms.isNewDist), () => artEnDelStatus))
  //var artQtyUpdDisable = MSAjaxLink("artQtyUpdDisable", doDisableFunc, doErrorFunc, artwmc)(MSCompSettings(() => (!artEnQtyUpdStatus && !ms.isNewDist), () => false))
  //var artQtyUpd = MSAjaxLink("artQtyUpd", doArtQtyUpdFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("qtyUpdate"))(MSCompSettings(() => (artEnQtyUpdStatus && !ms.isNewDist), () => artEnQtyUpdStatus))
  var artPrQtyUpdDisable = MSAjaxLink("artPrQtyUpdDisable", doDisableFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("qtypriceUpdate"))(MSCompSettings(() => (!artEnPrQtyUpdStatus && !ms.isNewDist), () => false))
  var artPrQtyUpd = MSAjaxLink("artPrQtyUpd", doArtPrUpdFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("qtypriceUpdate"))(MSCompSettings(() => (artEnPrQtyUpdStatus && !ms.isNewDist), () => artEnPrQtyUpdStatus))
  
  var artNotifyDisable = MSAjaxLink("artNotifyDisable", doDisableFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("notify"))(MSCompSettings(() => (!artEnNotifyStatus && ms.isNewDist), () => false))
  var artNotifyUpd = MSAjaxLink("artNotify", doArtNotifyFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("notify"))(MSCompSettings(() => (artEnNotifyStatus && ms.isNewDist), () => artEnNotifyStatus))
  
//  var artExpDisable = MSAjaxLink("artExpDisable", doDisableFunc, doErrorFunc, artwmc)(MSCompSettings(() => (!artEnExportStatus && ms.isNewDist), () => false)) 
//  var artExp = MSAjaxLink("artExp", doArtExportFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("order"))(MSCompSettings(() => (artEnExportStatus && ms.isNewDist), () => artEnExportStatus))
  
  var artExpDisable = MSAjaxLink("artExpDisable", doDisableFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("orderMentenance.tooltip.sendOrder"))(MSCompSettings(() => (!artEnExportStatus), () => false))
  var artExp = MSAjaxLink("artExp", doArtExportFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("orderMentenance.tooltip.sendOrder"))(MSCompSettings(() => (artEnExportStatus), () => artEnExportStatus))
  
  var resendDisable = MSAjaxLink("resendDisable", doDisableFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("resend"))(MSCompSettings(() => (!enableResendStatus && !ms.isNewDist), () => false))
  var resend = MSAjaxLink("resend", doResendFunc, doErrorFunc, artwmc, toolTip=ms.getKeyVal("resend"))(MSCompSettings(() => (enableResendStatus && !ms.isNewDist), () => enableResendStatus))
  
  
  
  /* Set markup ids to the components */
  artSaveDisable.setOutputMarkupId(true)
  artSave.setOutputMarkupId(true)
  artRefresh.setOutputMarkupId(true)
  artAddArtDisable.setOutputMarkupId(true)
  artAddArt.setOutputMarkupId(true)
  artDelDisable.setOutputMarkupId(true)
  artDel.setOutputMarkupId(true)
  //artQtyUpdDisable.setOutputMarkupId(true)
  //artQtyUpd.setOutputMarkupId(true)
  
  artPrQtyUpdDisable.setOutputMarkupId(true)
  artPrQtyUpd.setOutputMarkupId(true)
  artNotifyDisable.setOutputMarkupId(true)
  artNotifyUpd.setOutputMarkupId(true)
  
  artExpDisable.setOutputMarkupId(true)
  artExp.setOutputMarkupId(true)
  
  resendDisable.setOutputMarkupId(true)
  resend.setOutputMarkupId(true)
  
  
  /* Adding buttons to the button Panel */
  var stSaveDisable = MSAjaxLink("stSaveDisable", doDisableFunc, doErrorFunc, stwmc)(MSCompSettings(() => !stEnSaveStatus, () => false))
//  var stSave = MSAjaxLink("stSave", doStSaveFunc, doErrorFunc, stwmc, ms.getKeyVal("omxdMixStoreConfirm"), operation.isStSaveMsgReq, toolTip=ms.getKeyVal("save"))(MSCompSettings(() => stEnSaveStatus, () => stEnSaveStatus))
  val stSaveASettings = MSAjaxSettings(ConfirmationListener(ms, "omxdMixStoreConfirm", operation.isStSaveMsgReq), MSCompSettings(() => stEnSaveStatus, () => stEnSaveStatus))
  val stSave = MSAjaxLink("stSave", doStSaveFunc, doErrorFunc, stwmc, ms.getKeyVal("save"))(stSaveASettings)
  var stRefresh = MSAjaxLink("stRefresh", doStRefreshFunc, doErrorFunc, stwmc, toolTip=ms.getKeyVal("refresh"))(MSCompSettings(() => true, () => true))
  var stCalcDisable = MSAjaxLink("stCalcDisable", doDisableFunc, doErrorFunc, stwmc)(MSCompSettings(() => !stEnCalcStatus, () => false))
  var stCalc = MSAjaxLink("stCalc", doStCalcFunc, doErrorFunc, stwmc, toolTip=ms.getKeyVal("calculate"))(MSCompSettings(() => stEnCalcStatus, () => stEnCalcStatus))
  var getStoreSaveMarkupId = stSave.getMarkupId()
  var stBackToArtView = MSAjaxLink("stBackToArtView", doStBackToArtViewFunc, doErrorFunc, stwmc, ms.getKeyVal("doYouWantToSaveAndLeaveThePage"), getStoreSaveMarkupId, ms.getKeyVal("back"))(MSCompSettings(() => true, () => true))
  
  stSaveDisable.setOutputMarkupId(true)
  stSave.setOutputMarkupId(true)
  stRefresh.setOutputMarkupId(true)
  stCalcDisable.setOutputMarkupId(true)
  stCalc.setOutputMarkupId(true)
  stBackToArtView.setOutputMarkupId(true)
    
  def isStoreModified(): Boolean = stEnSaveStatus
  
  def isStoreCalcDone(): Boolean = !stEnCalcStatus
  
  def setArtSavebtnStatus(b: Boolean) = {
    artEnSaveStatus_=(b)
    if(b) artEnExportStatus_=(b)
  }

  val qtyOrPriceUpd = (target:AjaxRequestTarget) => {
//    isQtyUpd match {
//      case true  => {artPnl.canEditOrdQty = true; artPnl.canEditPrice = false; setButtonStatus(STATUS_QU_UPD, true)}
//      case false => {artPnl.canEditOrdQty = false; artPnl.canEditPrice = true; setButtonStatus(STATUS_PR_UPD, true)}
//    }
    
    artPnl.canEditPrOrdQty = true; setButtonStatus(STATUS_QU_UPD, true)
    dcPnl.canEditPrOrdQty = true
    target.add(artwmc)
    target.add(panel.artWmc)
  }
  
  /**
   * To set the button status by taking the result status and is from button confirmation.
   * @param: status: Result status which is fetched from article list (OMXDOperations.getCurrentStatus)
   *         isFromBtnOp: true, if operation is triggered from button panel, false otherwise      
   */
  def setButtonStatus(status: String, isFromBtnOp:Boolean = false):Unit = {
    log.debug("######################## BTN status:" + status)
    this.btn_status_mode = status
    ms.isNewDist match {
      case true => {
        artEnSaveStatus = false //false
        artEnAddArtStatus = false
        artEnDelStatus = panel.isNewStatusExists()
        artEnPrQtyUpdStatus = false
        //artEnQtyUpdStatus = false
        artEnNotifyStatus = panel.isNewStatusExistsForRush()
        artEnExportStatus = panel.isNewStatusExistsForRush()

        stEnSaveStatus = false
        stEnCalcStatus = false
      }
      
      case _ => {
        status match {
          case STATUS_ADD => {
            //-if(!isFromBtnOp) artEnSaveStatus = true
            artEnAddArtStatus = !panel.isEPRStatusExists(); 
            artEnDelStatus = !panel.isAllRecsWithEPRStaus() //true
            //artEnQtyUpdStatus = false; artEnPrUpdStatus = false 
            artEnPrQtyUpdStatus = true; artEnExportStatus_=(true)
          }

          case STATUS_PRE_DEL => {
            //-if(!isFromBtnOp) artEnSaveStatus = true
            artEnAddArtStatus = !panel.isEPRStatusExists(); 
            artEnDelStatus = !panel.isAllRecsWithEPRStaus() //true
            //artEnQtyUpdStatus = false; artEnPrUpdStatus = false 
            artEnPrQtyUpdStatus = true; artEnExportStatus_=(true)
          }

          case (STATUS_QU_UPD | STATUS_UPD) => {
            //-if(!isFromBtnOp) artEnSaveStatus = true 
            artEnAddArtStatus = true; artEnDelStatus = true
            //artEnQtyUpdStatus = !panel.isAllRecsWithEPRStaus() //true  
            //artEnPrUpdStatus = false
            artEnPrQtyUpdStatus = (!panel.isAllRecsWithEPRStaus() || panel.isDATUPDStatusExists()); artEnExportStatus_=(false)
          }

          case STATUS_PR_UPD => {
            //-if(!isFromBtnOp) artEnSaveStatus = true 
            artEnAddArtStatus = true; artEnDelStatus = true
            //artEnQtyUpdStatus = false 
            //artEnPrUpdStatus = !panel.isAllRecsWithEPRStaus() //true 
            artEnPrQtyUpdStatus = (!panel.isAllRecsWithEPRStaus() || panel.isDATUPDStatusExists()); artEnExportStatus_=(true)
          }
          
          case STATUS_PR_QU_UPD => {
            //-if(!isFromBtnOp) artEnSaveStatus = true 
            artEnAddArtStatus = true; artEnDelStatus = true
            //artEnQtyUpdStatus = false 
            //artEnPrUpdStatus = !panel.isAllRecsWithEPRStaus() //true 
            artEnPrQtyUpdStatus = (!panel.isAllRecsWithEPRStaus() || panel.isDATUPDStatusExists()); artEnExportStatus_=(true)
          }

          case _ => {
            artEnSaveStatus = false; artEnExportStatus_=(panel.isDATUPDStatusExists())
            artEnAddArtStatus = !panel.isEPRStatusExists(); 
            artEnDelStatus    = !panel.isAllRecsWithEPRStaus() //true
            //artEnQtyUpdStatus = !panel.isAllRecsWithEPRStaus() //true 
            //artEnPrUpdStatus  = !panel.isAllRecsWithEPRStaus() //true
            artEnPrQtyUpdStatus = (!panel.isAllRecsWithEPRStaus() || panel.isDATUPDStatusExists())
            
            
          if(panel.isAllRecWithEXPStatus){
              artEnSaveStatus = false ; artEnAddArtStatus = false ; artEnDelStatus = false; artEnExportStatus_=(true)  
    //artEnQtyUpdStatus =false ; artEnPrUpdStatus = false; 
    artEnExportStatus =false ; stEnSaveStatus = false; stEnCalcStatus = false
    artEnPrQtyUpdStatus = false
              
            }
          }
        }//end of status match
      }//end of not new check.
    }//end of new check.
    
    /* user roles implementation*/
  if (!ms.isValiduser) {
    artEnSaveStatus = false ; artEnAddArtStatus = false ; artEnDelStatus = false; artEnExportStatus_=(true)  
    //artEnQtyUpdStatus =false ; artEnPrUpdStatus = false; 
    artEnExportStatus =false ; stEnSaveStatus = false; stEnCalcStatus = false
    artEnPrQtyUpdStatus = false
  }
  }//end of setButtonStatus
  
//  /**
//   * To open the confirmation dialog (Yes/No/Cancel)
//   */
//  val openConfirmDialog = (target: AjaxRequestTarget, mode:String)  => {
//    try {
//      ms.getFilterEntity.get.splitOrdAllowed_=(false)
//      val confirmPanel = new OMConfirmPanel(confirmModal.getContentId, confirmModal, OMXDButtonPanel.this, mode)
//      confirmModal.setContent(confirmPanel)
//      confirmModal.setInitialWidth(400)
//      confirmModal.setInitialHeight(200)      
//       
//      /* To set the focus component */
//      target.focusComponent(confirmPanel.yesButton)
//
//      /* To avoid the Warning "Do you want to navigate away from this page */
//      target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
//      confirmModal.show(target)
//    } catch { case e: Throwable => log.error("",e) }
//  }//end of openConfirmDialog 
  
  def setSplitOrderAllowedStatus(confirm:Boolean) = ms.xdArtPnl.readGlue.setSplitOrdAllowed(confirm)//ms.getFilterEntity.get.splitOrdAllowed_=(confirm)
  
    override def onInitialize() {
    super.onInitialize()
    add(KeyBehavior(120, f10callbackFN))
  }

  def f10callbackFN = (target: AjaxRequestTarget) => {
    log.trace("f10 called ...")
    target.focusComponent(artSave)
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    artSave.onClick(target)
  }
}//end of class.