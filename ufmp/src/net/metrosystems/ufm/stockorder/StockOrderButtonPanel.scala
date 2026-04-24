package net.metrosystems.ufm.stockorder

import scala.annotation.serializable
import scala.util.control.Breaks.{ break, breakable }
import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.link.PopupSettings
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.markup.html.link.Link
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.ajax.attributes.AjaxCallListener
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.behavior.KeyBehavior
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.UFMLogger
import StockOrderButtonPanel.log

object StockOrderButtonPanel {
  val log = UFMLogger.namedLog(classOf[StockOrderButtonPanel].getCanonicalName()) 
}
class StockOrderButtonPanel(id: String, mainPage: StockOrderScreen) extends StockOrderButtonAction(id) {

  /* Button form */
  val btnPanelForm = new Form("StockOrderButtonForm")
  this.add(btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)
  /* To set the visibility of the button panel and  
	 * if required individual buttons  
	 */
  var isDataExists = (mainPage.masterArtDcStList != null && mainPage.masterArtDcStList.size > 0)
  var isArtBlockVisible = true

  var enableSaveBtn = mainPage.isFromSTAS //false
  var enableNotifyBtn = true
  var enableOrderBtn = true
  var enableRefreshBtn = true
  var enableReportBtn = true
  var isOrdersExists = false
  breakable {
    mainPage.masterArtDcStList.foreach(eleArt => {
      if (eleArt.isOrderExists) {
        isOrdersExists = true
        break
      }
    })
  } //end of breakable

  /* Container to hold the button components for stock order */
  val stkOrdWMC = new WebMarkupContainer("stkordwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDataExists)
    }
  } //end of stkOrdWMC  
  override def onInitialize() {
    super.onInitialize()
    add(KeyBehavior(121, f10callbackFN))
  }
  override def f10callbackFN = (target: AjaxRequestTarget) => {
    log.trace("f10 called ...")
    target.focusComponent(buttonSave)
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    buttonSave.onClick(target)
  }
  stkOrdWMC.setOutputMarkupId(true)
  stkOrdWMC.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(stkOrdWMC)

  /* Adding buttons to the button Panel */
  val stkOrdSaveDisableOnClick = (target: AjaxRequestTarget) => {}
  val stkOrdSaveDisable = MSAjaxLink("StkOrdSaveDisable", stkOrdSaveDisableOnClick,(target: AjaxRequestTarget) => {} ,stkOrdWMC,toolTip = "Save")(MSCompSettings(() => !enableSaveBtn, () => false))
  stkOrdSaveDisable.setOutputMarkupId(true)

  /* Adding buttons to the button Panel */
  val stkOrdSaveOnClick = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} Stock Order save clicked started.")
    mainPage.doSaveOrders(target)
    log.info(s"${RootAppConstants.TRANS_END} Stock Order save clicked ended.")
  }
  val stkOrdSave = MSAjaxLink("StkOrdSave", stkOrdSaveOnClick,(target: AjaxRequestTarget) => {} ,stkOrdWMC,toolTip = "Save")(MSCompSettings(() => enableSaveBtn, () => enableSaveBtn))
  stkOrdSave.setOutputMarkupId(true)
  def buttonSave = if (stkOrdSave.isEnabled()) stkOrdSave else stkOrdSaveDisable


  val stkOrdNotifyDisableOnClick = (target: AjaxRequestTarget) => {}
  val stkOrdNotifyDisableMSCS = MSCompSettings(() => if (mainPage.stkOrdUserRole == UserRole.FULLACCESS && isOrdersExists) !enableNotifyBtn else enableNotifyBtn, () => false)
  val stkOrdNotifyDisable = MSAjaxLink("StkOrdNotifyDisable", stkOrdNotifyDisableOnClick,(target: AjaxRequestTarget) => {} ,stkOrdWMC,toolTip = "Notifcation")(stkOrdNotifyDisableMSCS)
  stkOrdNotifyDisable.setOutputMarkupId(true)

  val stkOrdNotifyOnClick = (target: AjaxRequestTarget) => {
    log.debug("Stock Order Notify button Clicked........")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Stock Order Notify clicked started.")
    mainPage.doNotifyOrders(target)
    log.info(s"${RootAppConstants.TRANS_END} Stock Order Notify clicked ended.")
  }
  val stkOrdNotifyMSCS = MSCompSettings(() => {
    if (mainPage.stkOrdUserRole == UserRole.FULLACCESS && isOrdersExists) {
      enableNotifyBtn
    } else {
      !enableNotifyBtn
    }
  }, () => (mainPage.stkOrdUserRole == UserRole.FULLACCESS && isOrdersExists))
  val stkOrdNotify = MSAjaxLink("StkOrdNotify", stkOrdNotifyOnClick, (target: AjaxRequestTarget) => {} , stkOrdWMC, toolTip = "Notifcation")(stkOrdNotifyMSCS)
  stkOrdNotify.setOutputMarkupId(true)

  val stkOrdOrderDisableOnClick = (target: AjaxRequestTarget) => {}
  val stkOrdOrderDisableMSCS = MSCompSettings(() => {
    if (mainPage.stkOrdUserRole == UserRole.FULLACCESS && isOrdersExists) {
      !enableOrderBtn
    } else {
      enableOrderBtn
    }
  }, () => false)
  val stkOrdOrderDisable = MSAjaxLink("StkOrdOrderDisable", stkOrdOrderDisableOnClick, (target: AjaxRequestTarget) => {} , stkOrdWMC, toolTip = "Send Order")(stkOrdOrderDisableMSCS)
  stkOrdOrderDisable.setOutputMarkupId(true)

  val stkOrdOrderOnClick = (target: AjaxRequestTarget) => {
    log.debug("Stock Order Order button Clicked........")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Stock Order Order button clicked started.")
    mainPage.doSendOrders(target)
    log.info(s"${RootAppConstants.TRANS_END} Stock Order Order button clicked ended.")
  }
  val stkOrdOrderMSCS = MSCompSettings(() => {
    if (mainPage.stkOrdUserRole == UserRole.FULLACCESS && isOrdersExists) {
      enableOrderBtn
    } else {
      !enableOrderBtn
    }
  }, () => (mainPage.stkOrdUserRole == UserRole.FULLACCESS && isOrdersExists))
  //UFM-529 correction 
  val stkOrdOrder = MSAjaxLink("StkOrdOrder", stkOrdOrderOnClick, (target: AjaxRequestTarget) => {} , stkOrdWMC, toolTip = "Send Order")(stkOrdOrderMSCS)
  stkOrdOrder.setOutputMarkupId(true)

  val stkOrdRefreshOnClick = (target: AjaxRequestTarget) => {
    log.debug("Refresh button Clicked........")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Stock Order Refresh button clicked started.")
    mainPage.doRefresh(target)
    log.info(s"${RootAppConstants.TRANS_END} Stock Order Refresh button clicked ended.")
  }
  val stkOrdRefreshMSCS = MSCompSettings(() => enableRefreshBtn, () => (mainPage.stkOrdUserRole == UserRole.FULLACCESS))  
  val stkOrdRefreshAcl = new AjaxCallListener {
    var btnSaveMarkup = getSaveMarkupId
    val confirmMsg = mainPage.getKeyVal("doYouWantToContinue")
    override def getPrecondition(comp: Component): CharSequence = {
      " if(( document.getElementById('" + btnSaveMarkup + "')!= null " +
        "&& !document.getElementById('" + btnSaveMarkup + "').disabled " +
        " ) " +
        "&& !confirm('" + confirmMsg + "')" +
        " ) " +
        " {return false;}"
    }
  }
  val stkOrdRefresh = MSAjaxLink("StkOrdRefresh", stkOrdRefreshOnClick, (target: AjaxRequestTarget) => {}, stkOrdWMC, toolTip = "Refresh")(MSAjaxSettings(stkOrdRefreshAcl, stkOrdRefreshMSCS))
  stkOrdRefresh.setOutputMarkupId(true)

  val stkOrdReportDisableOnClick = (target: AjaxRequestTarget) => {}
  val stkOrdReportDisable = MSAjaxLink("StkOrdReportDisable", stkOrdReportDisableOnClick, (target: AjaxRequestTarget) => {},stkOrdWMC, toolTip = "Report")(MSCompSettings(() => !enableReportBtn, () => false))
  stkOrdReportDisable.setOutputMarkupId(true)

  /* Using the Link component, as AjaxLink does not opens a new window*/
  var stkOrdReport = new Link("StkOrdReport") {

    def onClick() {
      log.debug("Report button Clicked........")
      mainPage.launchStoreReport()
    }

    override def onConfigure() = {
      setVisibilityAllowed(enableReportBtn)
      setEnabled(true)
    }
  }

  /* Sets the pop up settings*/
  var popupSett = new PopupSettings("_storereport", PopupSettings.RESIZABLE | PopupSettings.SCROLLBARS)
  popupSett.setHeight(1200)
  popupSett.setWidth(1000)
  stkOrdReport.setPopupSettings(popupSett)

  /* Sets the target as blank, so that it opens in a new window*/
  stkOrdReport.add(AttributeModifier.replace("target", "_blank"));
  stkOrdReport.setOutputMarkupId(true)
  stkOrdWMC.add(stkOrdReport)

  /* To enable/disable the save button */
  override def setSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {
    this.enableSaveBtn = isSaveReq
    target.add(stkOrdWMC)
  } //end of setSaveEnabled	

  /* To enable/disable the notify button */
  override def setNotifyBtnStatus(isNotifyReq: Boolean, target: AjaxRequestTarget) = {
    this.enableNotifyBtn = isNotifyReq
    isOrdersExists = isNotifyReq
    target.add(stkOrdWMC)
  } //end of setNotifyBtnStatus

  /* To enable/disable the order button */
  override def setOrderBtnStatus(isOrderReq: Boolean, target: AjaxRequestTarget) = {
    this.enableOrderBtn = isOrderReq
    isOrdersExists = isOrderReq
    target.add(stkOrdWMC)
  } //end of setOrderBtnStatus

  /* To enable/disable the refresh button */
  override def setRefreshBtnStatus(isRefreshReq: Boolean, target: AjaxRequestTarget) = {
    this.enableRefreshBtn = isRefreshReq
    target.add(stkOrdWMC)
  } //end of setRefreshBtnStatus

  /* To enable/disable the store report button */
  override def setReportBtnStatus(isReportReq: Boolean, target: AjaxRequestTarget) = {
    this.enableReportBtn = isReportReq
    target.add(stkOrdWMC)
  } //end of setReportBtnStatus

  /* To enable/disable the save button */
  override def setBtnVisibility(isArtView: Boolean, target: AjaxRequestTarget) = {
    this.isArtBlockVisible = isArtView
    target.add(stkOrdWMC)

  } //end of setSaveEnabled

  /* To get he save button markupid*/
  override def getSaveMarkupId = { stkOrdSave.getMarkupId() }

}//end of StockAssignButtonPanel