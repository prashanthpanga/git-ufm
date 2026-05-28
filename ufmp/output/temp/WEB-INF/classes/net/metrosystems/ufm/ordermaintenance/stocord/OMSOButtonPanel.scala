package net.metrosystems.ufm.ordermaintenance.stocord

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.Component
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.ordermaintenance.stocord.comp.OMSOPanel
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.OMBaseButtonPanel
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.behavior.KeyBehavior
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import net.metrosystems.base.web.behavior.KeyBehavior
import net.metrosystems.base.web.RootAppConstants
import scala.collection.mutable.ListBuffer
/**
 * Class to maintain the button panel actions related to Order maintenance
 * each button panel class in order maintenance has to be extended this class.
 */
class OMSOButtonPanel(id:String, ms:OMScreen) extends OMBaseButtonPanel(id) {
  
  val panel = ms.soPnl

  /* Button form */
  val btnPanelForm = new Form("OMButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  val STATUS_NONE = "NONE"
  
  var enableSaveStatus:Boolean = _
  var enableSendUpdStatus      = false
  
  var enableAddArtStatus:Boolean = _
  var enableDelStatus:Boolean    = _
  
  var enableCloseStatus:Boolean  = _
  
  var enablePrQtyUpdStatus:Boolean   = _
  //var enablePriceUpdStatus:Boolean = _
  var enableExportStatus:Boolean = _
  var enableResendStatus:Boolean = _
  var enableNotifyBtn :Boolean = _
  var enableSTASScreenReq = ms.isFromSTAScreen
  var enableSAScreenReq = ms.isFomSAScreen
  
  var operation = new OMSOOperations(ms)
  setButtonStatus("NONE")
  if (ms.soPnl.ordList.size > 0) {
    setUpdateDelAddButtons(ms.soPnl.ordList.head)
  }

  /* Container to hold the button components for Article and Dc block */
  val wmc = MSWebMarkupContainer("btnwmc") (MSCompSettings(() => ms.isDataExists, () => true)) 
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)

  val doSaveFunc = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} OMSO Save operation process started.")
    ms.removeMsg(target)
    operation.doSave(target)
    log.info(s"${RootAppConstants.TRANS_END} OMSO Save operation process ended.")
    ()
  }

  val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Stoc Ord refresh triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} OMSO Refresh process started.")
    ms.removeMsg(target)
    operation.doRefresh(target)
    if (ms.soPnl.ordList.size > 0) {
      setUpdateDelAddButtons(ms.soPnl.ordList.head)
    }
    log.info(s"${RootAppConstants.TRANS_END} OMSO Refresh process ended.")
  }

  val doAddArtFunc = (target: AjaxRequestTarget) => {
    /* To open a model dialog */
    ms.removeMsg(target)
    /* If GRE exists Add article is not possible, for selected order */
    (panel.selectedOrd.isGREArtExists()) match {
      case true => ms.showInfo("omCanNotAddArt", target)
      case false => ms.openModalSearch(ms.articleSearch, target)
    }
  }
  
  val doDeleteFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    operation.doDelete(target,ListBuffer.empty)
  }

  val doCloseFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    operation.doClose(target) 
  }

  val doQtyUpdFunc   = (target: AjaxRequestTarget) => {qtyOrPriceUpd(target, true)}
  val doPriceUpdFunc = (target: AjaxRequestTarget) => {qtyOrPriceUpd(target, false)}

  val doExportFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    operation.doExport(target) 
  }
  
   val doResendFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    operation.doResend(target) 
  }
   
   val doStockOrdNotifyFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    operation.doNotiyOrds(target) 
  }
   /**
   *   STAS screen Button
   */
   wmc.add( MSAjaxLink("STASScreen",
    (target: AjaxRequestTarget) => {
      log.debug("Show STAS Screen")
     operation.doShowSTASScreen(target)
    },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },wmc,toolTip=ms.getKeyVal("backToSTASScreen"))(MSCompSettings(() => enableSTASScreenReq, () => enableSTASScreenReq)))
    
    
    /**
   *   SA screen Button
   */
   wmc.add( MSAjaxLink("SAScreen",
    (target: AjaxRequestTarget) => {
      log.debug("Show SA Screen")
     operation.doShowSAScreen(target)
    },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },wmc,toolTip=ms.getKeyVal("backToSAScreen"))(MSCompSettings(() => enableSAScreenReq, () => enableSAScreenReq)))

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }
  
  /* Adding buttons to the button Panel */
  var saveDisable = MSAjaxLink("saveDisable", doDisableFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("save"))(MSCompSettings(() => !enableSaveStatus, () => false))
  var save = MSAjaxLink("save", doSaveFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("save"))(MSCompSettings(() => enableSaveStatus, () => enableSaveStatus))
  var refresh = MSAjaxLink("refresh", doRefreshFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("refresh"))(MSCompSettings(() => true, () => true))
    
  var addArtDisable = MSAjaxLink("addArtDisable", doDisableFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("add"))(MSCompSettings(() => !enableAddArtStatus, () => false))
  var addArt = MSAjaxLink("addArt", doAddArtFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("add"))(MSCompSettings(() => enableAddArtStatus, () => enableAddArtStatus))
  
  var deleteDisable = MSAjaxLink("deleteDisable", doDisableFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("delete"))(MSCompSettings(() => !enableDelStatus, () => false))
  var delete = MSAjaxLink("delete", doDeleteFunc, doErrorFunc, wmc, ms.getKeyVal("omDeleteMsg"),toolTip=ms.getKeyVal("delete"))(MSCompSettings(() => enableDelStatus, () => enableDelStatus))
  
  var qtyUpdDisable = MSAjaxLink("qtyUpdDisable", doDisableFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("qtypriceUpdate"))(MSCompSettings(() => !enablePrQtyUpdStatus, () => false))
  var qtyUpd = MSAjaxLink("qtyUpd", doQtyUpdFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("qtypriceUpdate"))(MSCompSettings(() => enablePrQtyUpdStatus, () => enablePrQtyUpdStatus))
  
  //var priceUpdDisable = MSAjaxLink("priceUpdDisable", doDisableFunc, doErrorFunc, wmc)(MSCompSettings(() => !enablePriceUpdStatus, () => false))
  //var priceUpd = MSAjaxLink("priceUpd", doPriceUpdFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("priceUpdate"))(MSCompSettings(() => enablePriceUpdStatus, () => enablePriceUpdStatus))
 
  var exportDisable = MSAjaxLink("exportDisable", doDisableFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("orderMentenance.tooltip.sendOrder"))(MSCompSettings(() => !enableExportStatus, () => false))
  var export = MSAjaxLink("export", doExportFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("orderMentenance.tooltip.sendOrder"))(MSCompSettings(() => enableExportStatus, () => enableExportStatus))
  
  var closeDisable = MSAjaxLink("closeDisable", doDisableFunc, doErrorFunc, wmc)(MSCompSettings(() => !enableCloseStatus, () => false))
  var close = MSAjaxLink("close", doCloseFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("close"))(MSCompSettings(() => enableCloseStatus, () => enableCloseStatus))
  
  var resendDisable = MSAjaxLink("resendDisable", doDisableFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("resend"))(MSCompSettings(() => !enableResendStatus, () => false))
  var resend = MSAjaxLink("resend", doResendFunc, doErrorFunc, wmc, toolTip=ms.getKeyVal("resend"))(MSCompSettings(() => enableResendStatus, () => enableResendStatus))
  
  /* UFM-789 Add a notified button to send notify report for supplier  */
  var stockOrderNotifyDisable = MSAjaxLink("StkOrdNotifyDisable", doDisableFunc, doErrorFunc, wmc, toolTip="Notifcation")(MSCompSettings(() => !enableNotifyBtn , () => false))
  var stockOrderNotify = MSAjaxLink("StkOrdNotify", doStockOrdNotifyFunc, doErrorFunc, wmc, toolTip="Notifcation")(MSCompSettings(() => enableNotifyBtn , () => enableNotifyBtn ))
  
  
  
  /* Set markup ids to the components */
  saveDisable.setOutputMarkupId(true)
  save.setOutputMarkupId(true)
  refresh.setOutputMarkupId(true)
  addArtDisable.setOutputMarkupId(true)
  addArt.setOutputMarkupId(true)
  deleteDisable.setOutputMarkupId(true)
  delete.setOutputMarkupId(true)
  qtyUpdDisable.setOutputMarkupId(true)
  qtyUpd.setOutputMarkupId(true)
  //priceUpdDisable.setOutputMarkupId(true)
  //priceUpd.setOutputMarkupId(true)
  exportDisable.setOutputMarkupId(true)
  export.setOutputMarkupId(true)
  closeDisable.setOutputMarkupId(true)
  close.setOutputMarkupId(true)
  resendDisable.setOutputMarkupId(true)
  resend.setOutputMarkupId(true)
  stockOrderNotifyDisable.setOutputMarkupId(true)
  stockOrderNotify.setOutputMarkupId(true)

  val qtyOrPriceUpd = (target: AjaxRequestTarget, isQtyUpd: Boolean) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} QTY/PRICE Update process started.")
    isQtyUpd match {
      case true  => { panel.canEditPriceOrdQty = true; setButtonStatus(STATUS_QU_UPD) }
      case false => { panel.canEditPriceOrdQty = true; setButtonStatus(STATUS_PR_UPD) }
    }

    target.add(wmc)
    target.add(panel.artWmc)
    log.info(s"${RootAppConstants.TRANS_END} QTY/PRICE Update process ended.")
  }
  
  /**
   * To set the button status based on the operation mode.
   * {STATUS_ADD, STATUS_PRE_DEL, STATUS_DEL, STATUS_CLO, STATUS_QU_UPD, STATUS_PR_UPD}
   */
  def setButtonStatus(status: String):Unit = {
    
    val mode = panel.validate.getUpdateMode(panel.ordList)
    
    /* UFM-789 Enabling Notify button if any notified order is modified */
    var isNotify =if(panel.ordList.filter { ele => ele._articles.filter { ele => (ele.artStatus.equalsIgnoreCase(RootAppConstants.STATUS_NOTIFY)) || (ele.artStatus.equalsIgnoreCase(RootAppConstants.STATUS_NOTIFY_ADD)) || (ele.artStatus.equalsIgnoreCase(RootAppConstants.STATUS_NOTIFY_DEL))}.size > 0}.size > 0 && panel.ordList.filter { ele => (ele.delDay.compareTo(new Date()) >= 0) || (DateUtil.isSameDay(new Date(), ele.delDay))}.size > 0)true else false
   
    log.debug("mode in callSupplierComm: " + mode)
    var isExpReq = (panel.ordList.size > 0 && !(mode.trim().equals(""))) 
    log.debug("isExpReq in callSupplierComm: " + isExpReq) 
    
    status match {
      case panel.STATUS_ORD_PRE_DEL => {
		enableSaveStatus   = true
        enableAddArtStatus = true; enableDelStatus = true;        
        enablePrQtyUpdStatus = true        
        enableCloseStatus  = false
        enableExportStatus = isExpReq
      }
      
      case panel.STATUS_ORD_DEL => {
        enableAddArtStatus = true; enableDelStatus = true;        
        enablePrQtyUpdStatus = true
        enableCloseStatus  = false
        enableExportStatus = isExpReq
      }
      
      case STATUS_ADD => {
        enableSaveStatus   = true
        enableAddArtStatus = true; enableDelStatus = true;        
        enablePrQtyUpdStatus = true
        enableCloseStatus  = false
        enableExportStatus = isExpReq
      }
      
      case STATUS_PRE_DEL => {
        enableSaveStatus   = true
        enableAddArtStatus = true; enableDelStatus = true;        
        enablePrQtyUpdStatus = true
        enableCloseStatus  = false
        enableExportStatus = isExpReq
      }
      
      case STATUS_CLO => {
        enableSaveStatus   = true
        enableAddArtStatus = false; enableDelStatus = false;
        enableCloseStatus  = true
        enablePrQtyUpdStatus = false
        enableExportStatus = isExpReq
      }
      
      case STATUS_QU_UPD => {
        enableSaveStatus   = true
        enableAddArtStatus = true; enableDelStatus = true;
        enablePrQtyUpdStatus = true
        enableCloseStatus  = false
        enableExportStatus = isExpReq
      }
      
      case STATUS_PR_UPD => {
        enableSaveStatus   = true
        enableAddArtStatus = true; enableDelStatus = true        
        enablePrQtyUpdStatus = true
        enableCloseStatus  = false
        enableExportStatus = isExpReq
      }
      
      case STATUS_PR_QU_UPD => {
        enableSaveStatus   = true
        enableAddArtStatus = true; enableDelStatus = true        
        enablePrQtyUpdStatus = true
        enableCloseStatus  = false
        enableExportStatus = isExpReq
      }
      
      case _ => {
        enableSaveStatus   = false
        enableAddArtStatus = true; enableDelStatus = true;        
        enablePrQtyUpdStatus = true
        /* UFM-789 disabled closed button if only notified orders launched from om stock order */
        enableCloseStatus  = if(ms.getFilterEntity().get.isNotifiedOrders)false else true 
        enableExportStatus = isExpReq
        enableNotifyBtn = isNotify
        
      }
    } //end of match
    
      //UFM-531 supplier Exchange for OMSO for new generated stock orders
    var ordList = panel.ordList.filter(ord => (ord.articles.filter(ele=>ele.artStatus=="EXP" && ele.newOrdNr>0 && ele.suppNo>0).size > 0))
    if (ordList.size > 0) {
      enableAddArtStatus = true; enableDelStatus = true;
      enablePrQtyUpdStatus = true
      enableCloseStatus = false
      enableExportStatus = true
    }
    if (!ms.isValiduser) {
      /* user roles implementation*/
      enableSaveStatus = false
      enableAddArtStatus = false
      enableCloseStatus = ms.isValiduser
      enablePrQtyUpdStatus = false
      enableSendUpdStatus = false
      enableDelStatus = false
      enableExportStatus = false
    }
  } //end of setButtonStatus

  def setUpdateDelAddButtons(selectedOrder: OMSOOrderEntity) = {
	/* buttons will be disabled when the vto supplier data/orders are in wait status*/
   //   val isWWS =selectedOrder.articles.filter(_.artStatus=="WWS").size>0 
    enableDelStatus = (selectedOrder.delDay.compareTo(new Date()) >= 0 )|| (DateUtil.isSameDay(new Date(), selectedOrder.delDay) && !selectedOrder.isGREArtExists );
    enableAddArtStatus = (selectedOrder.delDay.compareTo(new Date()) >= 0 )|| (DateUtil.isSameDay(new Date(), selectedOrder.delDay) && !selectedOrder.isGREArtExists );
    enablePrQtyUpdStatus = (selectedOrder.delDay.compareTo(new Date()) >= 0 )|| (DateUtil.isSameDay(new Date(), selectedOrder.delDay) && !selectedOrder.isGREArtExists );
    if(ms.getFilterEntity().get.isNotifiedOrders)enableCloseStatus = selectedOrder.ordStatus.equalsIgnoreCase(RootAppConstants.STATUS_NOTIFIED)&& DateUtil.isPastDate(selectedOrder.delDay)
    if (STATUS_DEL.equals(panel.selectedOrd.ordStatus) || STATUS_WWS.equals(selectedOrder.ordStatus) ){
      enableAddArtStatus = false
      enablePrQtyUpdStatus = false
      enableDelStatus = false
  }
        if(STATUS_WWS.equals(selectedOrder.ordStatus))enableCloseStatus=false
  }
  override def onInitialize() {
    super.onInitialize()
    ms add KeyBehavior(121, f10callbackFN)
    super.onInitialize()
  }
  
  def f10callbackFN = (target: AjaxRequestTarget) => {
    log.trace("f10 called ...")
    target.focusComponent(save)
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    save.onClick(target)
  }
   
}//end of class.