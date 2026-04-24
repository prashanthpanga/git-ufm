package net.metrosystems.ufm.ordermaintenance.stocdist

import scala.annotation.implicitNotFound
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.ordermaintenance.OMBaseButtonPanel
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.stocdist.comp.OMSDPanel
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import java.util.Date
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.behavior.KeyBehavior

/**
 * Class to maintain the button panel actions related to Order maintenance
 * each button panel class in order maintenance has to be extended this class.
 */
class OMSDButtonPanel(id: String, ms: OMScreen) extends OMBaseButtonPanel(id) {
  val panel = ms.sdPnl
  var canEditCurrDist = false;
  /* Button form */
  val btnPanelForm = new Form("OMButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  val STATUS_NONE = "NONE"

  var artEnSaveStatus: Boolean = _
  var artEnAddArtStatus: Boolean = _
  var artEnDelStatus: Boolean = _
  var artEnQtyUpdStatus: Boolean = _
  var artEnExportStatus: Boolean = _

  var stEnSaveStatus: Boolean = _
  var stEnCalcStatus: Boolean = _
  var backToStockOrdStatus: Boolean = _

  var showArticleView: Boolean = panel.showArtView
  var restrictedButtons = false;

  var operation = new OMSDOperations(ms)

  setButtonStatus(if (panel.articlePnl._masterList.size > 0 && panel.articlePnl._masterList.head != null) panel.articlePnl._masterList.head.distDelDay else null,
    if (panel.articlePnl._masterList.size > 0 && panel.articlePnl._masterList.head != null) panel.articlePnl._masterList.head.distOrdStatus else null)

  /* Container to hold the button components for Article and Dc block */
  val artwmc = MSWebMarkupContainer("artwmc")(MSCompSettings(() => (showArticleView && ms.isDataExists), () => true))
  artwmc.setOutputMarkupId(true)
  artwmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(artwmc)

  /* Container to hold the button components for Article and Dc block */
  val stwmc = MSWebMarkupContainer("storewmc")(MSCompSettings(() => !showArticleView && ms.isDataExists, () => true))
  stwmc.setOutputMarkupId(true)
  stwmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(stwmc)

  val doArtSaveFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    restrictedButtons = false;
    operation.doArtSave(target)
  }

  val doArtRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Stoc Ord artRefresh triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} OMSD Article refresh process started")
    restrictedButtons = false;
    ms.removeMsg(target)
    operation.doArtRefresh(target)
    log.info(s"${RootAppConstants.TRANS_END} OMSD Article refresh process ended")
  }

  val doArtAddArtFunc = (target: AjaxRequestTarget) => {
    /* To open a model dialog */
    ms.removeMsg(target)
    ms.openModalSearch(ms.articleSearch, target)
  }

  val doArtDeleteFunc = (target: AjaxRequestTarget) => {
    /* To open a model dialog */
    ms.removeMsg(target)
    operation.doArtDelete(target)
  }

  val doArtQtyUpdFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    restrictedButtons = true;
    artEnAddArtStatus = false
    artEnDelStatus = false
    operation.doArtQtyUpd(target)
    target.add(this)
  }

  val doArtExportFunc = (target: AjaxRequestTarget) => {
    ms.removeMsg(target)
    operation.doArtExport(target)
  }

  /* Store functions starts here */
  val doStSaveFunc = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} OMSD Store save process started")
    ms.removeMsg(target)
    operation.doStSave(target)
    log.info(s"${RootAppConstants.TRANS_END} OMSD Store save process ended")
  }

  val doStRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Stoc Ord artRefresh triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} OMSD Store refresh process started")
    ms.removeMsg(target)
    operation.doStRefresh(target)
    log.info(s"${RootAppConstants.TRANS_END} OMSD Store refresh process ended")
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

  val doBackToStockOrdFunc = (target: AjaxRequestTarget) => {
    log.debug("stock order back was triggered")
    ms.removeMsg(target)
    backToStockOrdStatus = false
    operation.doBackToStockOrderView()
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /* Adding buttons to the button Panel*/
  var artSaveDisable = MSAjaxLink("artSaveDisable", doDisableFunc, doErrorFunc, artwmc,toolTip = ms.getKeyVal("save"))(MSCompSettings(() => !artEnSaveStatus, () => false))
  var artSave = MSAjaxLink("artSave", doArtSaveFunc, doErrorFunc, artwmc, toolTip = ms.getKeyVal("save"))(MSCompSettings(() => artEnSaveStatus, () => artEnSaveStatus))
  var artRefresh = MSAjaxLink("artRefresh", doArtRefreshFunc, doErrorFunc, artwmc, toolTip = ms.getKeyVal("refresh"))(MSCompSettings(() => true, () => true))
  var artAddArtDisable = MSAjaxLink("artAddArtDisable", doDisableFunc, doErrorFunc, artwmc,toolTip = ms.getKeyVal("add"))(MSCompSettings(() => !artEnAddArtStatus, () => false))
  var artAddArt = MSAjaxLink("artAddArt", doArtAddArtFunc, doErrorFunc, artwmc, toolTip = ms.getKeyVal("add"))(MSCompSettings(() => artEnAddArtStatus, () => artEnAddArtStatus))
  var artDelDisable = MSAjaxLink("artDelDisable", doDisableFunc, doErrorFunc, artwmc,toolTip = ms.getKeyVal("delete"))(MSCompSettings(() => !artEnDelStatus, () => false))
  var artDel = MSAjaxLink("artDel", doArtDeleteFunc, doErrorFunc, artwmc, ms.getKeyVal("omDeleteMsg"), toolTip = ms.getKeyVal("delete"))(MSCompSettings(() => artEnDelStatus, () => artEnDelStatus))
  var artQtyUpdDisable = MSAjaxLink("artQtyUpdDisable", doDisableFunc, doErrorFunc, artwmc,toolTip = ms.getKeyVal("qtyUpdate"))(MSCompSettings(() => !artEnQtyUpdStatus, () => false))
  var artQtyUpd = MSAjaxLink("artQtyUpd", doArtQtyUpdFunc, doErrorFunc, artwmc, toolTip = ms.getKeyVal("qtyUpdate"))(MSCompSettings(() => artEnQtyUpdStatus, () => artEnQtyUpdStatus))
  var artExpDisable = MSAjaxLink("artExpDisable", doDisableFunc, doErrorFunc, artwmc,toolTip = ms.getKeyVal("export"))(MSCompSettings(() => !artEnExportStatus, () => false))
  var artExp = MSAjaxLink("artExp", doArtExportFunc, doErrorFunc, artwmc, toolTip = ms.getKeyVal("export"))(MSCompSettings(() => artEnExportStatus, () => artEnExportStatus))
  var backToStockView = MSAjaxLink("backToStockView", doBackToStockOrdFunc, doErrorFunc, artwmc, toolTip = ms.getKeyVal("backToStoreView"))(MSCompSettings(() => backToStockOrdStatus, () => backToStockOrdStatus))

  /* Set markup ids to the components */
  artSaveDisable.setOutputMarkupId(true)
  artSave.setOutputMarkupId(true)
  artRefresh.setOutputMarkupId(true)
  artAddArtDisable.setOutputMarkupId(true)
  artAddArt.setOutputMarkupId(true)
  artDelDisable.setOutputMarkupId(true)
  artDel.setOutputMarkupId(true)
  artQtyUpdDisable.setOutputMarkupId(true)
  artQtyUpd.setOutputMarkupId(true)
  artExpDisable.setOutputMarkupId(true)
  artExp.setOutputMarkupId(true)
  backToStockView.setOutputMarkupId(true)

  /* Adding buttons to the button Panel */
  var stSaveDisable = MSAjaxLink("stSaveDisable", doDisableFunc, doErrorFunc, stwmc,toolTip = ms.getKeyVal("save"))(MSCompSettings(() => !stEnSaveStatus, () => false))
  var stSave = MSAjaxLink("stSave", doStSaveFunc, doErrorFunc, stwmc, toolTip = ms.getKeyVal("save"))(MSCompSettings(() => stEnSaveStatus, () => stEnSaveStatus))
  var stRefresh = MSAjaxLink("stRefresh", doStRefreshFunc, doErrorFunc, stwmc, toolTip = ms.getKeyVal("refresh"))(MSCompSettings(() => true, () => true))
  var stCalcDisable = MSAjaxLink("stCalcDisable", doDisableFunc, doErrorFunc, stwmc,toolTip = ms.getKeyVal("calculate"))(MSCompSettings(() => !stEnCalcStatus, () => false))
  var stCalc = MSAjaxLink("stCalc", doStCalcFunc, doErrorFunc, stwmc, toolTip = ms.getKeyVal("calculate"))(MSCompSettings(() => stEnCalcStatus, () => stEnCalcStatus))
  var getStoreSaveMarkupId = stSave.getMarkupId()
  //  var stBackToArtView = MSAjaxLink("stBackToArtView", doStBackToArtViewFunc, doErrorFunc, stwmc, toolTip=ms.getKeyVal("back"), cmsg=ms.getKeyVal("doYouWantToSaveAndLeaveThePage"), saveId=getStoreSaveMarkupId)(MSCompSettings(() => true, () => true))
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
    if(RootAppConstants.STOC_DIST_TYP_UI.equals(ms.getSelOrdType) &&
        RootAppConstants.SELF_SERVICE_STOCK_ORDER_AND_STOC_DIST_UI.equals(ms.getSelectedOrderView)) {
      artEnSaveStatus_=(false)
    }
  }

  def setButtonStatus(delDay: Date, selOrdStatus: String): Unit = {
    log.debug("Selected OrdType:")
    val a = delDay != null && delDay.compareTo(new Date()) >= 0 || DateUtil.isSameDay(new Date(), delDay)
    if (ms.isNewDist) {
      artEnSaveStatus = panel.canEnableNewModeSave() //false
      artEnAddArtStatus = false
      artEnDelStatus = false //panel.isNewStatusExists()
      artEnQtyUpdStatus = false
      artEnExportStatus = panel.isNewStatusExists()

      stEnSaveStatus = false
      stEnCalcStatus = false
      /**find the back to stock order button visibility*/
      backToStockOrdStatus = false
    } else if(ms.isBacktoStockView) {
      backToStockOrdStatus =true
      artEnSaveStatus = if(( panel.articlePnl != null && panel.articlePnl.isBBSTQtyReset) ||  panel.canEnableExpModeSave()) true else false 
      artEnAddArtStatus = false
      artEnDelStatus = false
      artEnQtyUpdStatus = false
      artEnExportStatus = false
      stEnSaveStatus = false
      stEnCalcStatus = false
      
    } else{
        if(RootAppConstants.STOC_DIST_TYP_UI.equals(ms.getSelOrdType)){
      artEnAddArtStatus = !restrictedButtons && !panel.isEPRStatusExists() && (delDay != null && (delDay.compareTo(new Date()) >= 0) || (DateUtil.isSameDay(new Date(), delDay) && !RootAppConstants.STATUS_GRE.equals(selOrdStatus)))
      artEnDelStatus = !restrictedButtons && !panel.isAllRecsWithEPRStaus() && (delDay != null && (delDay.compareTo(new Date()) >= 0 || DateUtil.isSameDay(new Date(), delDay)))
      artEnQtyUpdStatus = !panel.isAllRecsWithEPRStaus() //true
      artEnExportStatus = false
      
      artEnSaveStatus = panel.canEnableExpModeSave()|| panel.canEnableNewModeSave()

      stEnSaveStatus = false
      stEnCalcStatus = false
      /**find the back to stock order button visibility*/
      backToStockOrdStatus = false
    }else{
     
      artEnAddArtStatus = !restrictedButtons && !panel.isEPRStatusExists() && (delDay != null && (delDay.compareTo(new Date()) >= 0) || (DateUtil.isSameDay(new Date(), delDay) && !RootAppConstants.STATUS_GRE.equals(selOrdStatus)))
      artEnDelStatus = !restrictedButtons && !panel.isAllRecsWithEPRStaus() && (delDay != null && (delDay.compareTo(new Date()) >= 0 || DateUtil.isSameDay(new Date(), delDay)))
      artEnQtyUpdStatus = !panel.isAllRecsWithEPRStaus() //true
      artEnExportStatus = false
      
      artEnSaveStatus = panel.canEnableExpModeSave()

      stEnSaveStatus = false
      stEnCalcStatus = false
      /**find the back to stock order button visibility*/
      backToStockOrdStatus = false
    }
    }
    /* user roles implementation*/
    if (!ms.isValiduser) {
      artEnSaveStatus = false; artEnAddArtStatus = false; artEnDelStatus = false
      artEnQtyUpdStatus = false; artEnExportStatus = false; stEnSaveStatus = false; stEnCalcStatus = false
    }
    
    if(RootAppConstants.STOC_DIST_TYP_UI.equals(ms.getSelOrdType) &&
        RootAppConstants.SELF_SERVICE_STOCK_ORDER_AND_STOC_DIST_UI.equals(ms.getSelectedOrderView)) {
      artEnSaveStatus = false;
      artEnAddArtStatus = false;
      artEnDelStatus = false;
      artEnQtyUpdStatus = false;
      artEnExportStatus = false;
      stEnSaveStatus = false;
      stEnCalcStatus = false;
      
    }
    if(RootAppConstants.STOC_DIST_TYP_UI.equals(ms.getSelOrdType) &&
        RootAppConstants.SELF_SERVICE_STOCK_ORDER_UI.equals(ms.getSelectedOrderView)) {
      artEnAddArtStatus = false;
    }
  } //end of setButtonStatus

  override def onInitialize() {
    super.onInitialize()
    //    add(new F10Behavior(f10callbackFN))
    add(KeyBehavior(120, f10callbackFN))
  }

  def f10callbackFN = (target: AjaxRequestTarget) => {
    log.trace("f10 called ...")
    target.focusComponent(artSave)
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    artSave.onClick(target)
  }

}//end of class.