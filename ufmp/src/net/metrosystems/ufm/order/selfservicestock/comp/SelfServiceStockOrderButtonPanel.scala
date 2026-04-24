package net.metrosystems.ufm.order.selfservicestock.comp

import net.metrosystems.base.web.component.panel.MSButtonPanel
import org.apache.wicket.markup.html.link.PopupSettings
import org.apache.wicket.ajax.attributes.AjaxCallListener
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.common.user.UserRole
import scala.collection.mutable.HashMap
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSAjaxSettings
import org.apache.wicket.Component
import org.apache.wicket.markup.html.link.Link
import net.metrosystems.base.util.UFMLogger._
import org.apache.wicket.request.IRequestHandler
import org.apache.wicket.request.IRequestCycle
import javax.servlet.http.HttpServletResponse
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import net.metrosystems.base.web.behavior.ConfirmationListener
import java.util.Calendar
import java.util.Date
import net.metrosystems.base.web.RootAppConstants

class SelfServiceStockOrderButtonPanel(id: String, mainPage: SelfServiceStockOrderScreen) extends MSButtonPanel(id) {

  /* Button form */
  val selfServiceStockOrderButtonForm = new Form("selfServiceStockOrderButtonForm")
  this add selfServiceStockOrderButtonForm
  selfServiceStockOrderButtonForm setOutputMarkupId (true)
  selfServiceStockOrderButtonForm setOutputMarkupPlaceholderTag (true)
  this setOutputMarkupId(true)
  this setOutputMarkupPlaceholderTag(true)
  selfServiceStockOrderButtonForm setOutputMarkupId(true)
  def operations = mainPage.operations


  var enableReleaseButton = false
  
  var enableReportButton = !mainPage.pageParameters.get("isFromfilter").isEmpty() && mainPage.pageParameters.get("isFromfilter").toString()=="true"
  var enableRefreshButton = true
  var releaseButtonClicked = false
  var enableAdjustButton = false
  /* Container to hold the button components for stock order */
  val selfServiceStockOrderWMC = new WebMarkupContainer("selfServiceStockOrderWMC")
  //end of selfServiceStockOrderWMC  
  this.add(selfServiceStockOrderButtonForm)
  selfServiceStockOrderWMC.setOutputMarkupId(true)
  selfServiceStockOrderWMC.setOutputMarkupPlaceholderTag(true)
  selfServiceStockOrderButtonForm.add(selfServiceStockOrderWMC)
 
  val releaseDisableOnClick = (target: AjaxRequestTarget) => {}
  val releaseDisableSettings = MSCompSettings(() => !enableReleaseButton || mainPage.selfServiceStockOrderCriteria.isHistoryMode || mainPage.listPanel.readOnly, () => false)
  var releaseDisableButton = MSAjaxLink("selfServiceStockOrderReleaseDisable", releaseDisableOnClick,(target: AjaxRequestTarget) => {} ,selfServiceStockOrderWMC,toolTip = "Release")(releaseDisableSettings)
  releaseDisableButton.setOutputMarkupId(true)
  selfServiceStockOrderWMC.add(releaseDisableButton)
  
  var releaseOnClick = (target: AjaxRequestTarget) => {
    log.debug("Store Quantity Release1 button Clicked........")
    log.info(s"${RootAppConstants.TRANS_BEGIN} SSSO Release1 process started")

    if (mainPage.yellowPanel.modalpanel.verifyTimeIntervalAndPermissionForSelfService()) {
      val result = operations.doRelease(target)
      if (result == 42) {
        setAdjustBtnStatus(true, target)
        mainPage.listPanel.readOnly = false
        target.add(mainPage.listPanel.mainWMC)
        mainPage.showError("net.metrosystems.selfservice.order.notEnoughStock", target)
      }
      if (result == -1) {
        mainPage.listPanel.readOnly = false
        mainPage.showError("net.metrosystems.selfservice.order.genericError", target)
        setAdjustBtnStatus(false, target)
      }
      if (result == 0) {
        mainPage.listPanel.readOnly = true
        target.add(mainPage.listPanel.mainWMC)
        mainPage.showInfo("net.metrosystems.selfservice.order.ordersSaved", target)
        mainPage.showInfo("net.metrosystems.selfservice.order.ordersExported", target)
        setRelease1BtnStatus(false, target)
        setAdjustBtnStatus(false, target)
      }
    } else {
      mainPage.listPanel.readOnly = true
      target.add(mainPage.listPanel.mainWMC)
      setRelease1BtnStatus(false, target)
      setAdjustBtnStatus(false, target)
      
      var messageParameters = HashMap[String, String]()
      messageParameters += ("purchaseArea" -> mainPage.selfServiceStockOrderCriteria.getPurchaseArea())
      messageParameters += ("storeNumber" -> mainPage.selfServiceStockOrderCriteria.storeId.get.toString())
      
      mainPage.showErrorMsg(mainPage.getKeyValue("masterData.ordering.selfservicestockorders.intervalNotValidOrStoreIsNotEnabled", messageParameters), target)
    }
    log.info(s"${RootAppConstants.TRANS_END} SSSO Release1 process ended")
  }
  var releaseSettings = MSCompSettings(() => enableReleaseButton && !mainPage.selfServiceStockOrderCriteria.isHistoryMode && !mainPage.listPanel.readOnly, () => true)
  var releaseButton = MSAjaxLink("selfServiceStockOrderRelease", releaseOnClick,(target: AjaxRequestTarget) => {} ,selfServiceStockOrderWMC,toolTip = "Release")(MSAjaxSettings(releaseSettings))
  
  releaseButton setOutputMarkupId(true)
  selfServiceStockOrderWMC add(releaseButton)
  val buttonSave = if (releaseButton.isEnabled()) releaseButton else releaseDisableButton

  var selfServiceStockOrderRefreshOnClick = (target: AjaxRequestTarget) => {
    log.debug("Refresh button Clicked........")
    log.info(s"${RootAppConstants.TRANS_BEGIN} SSSO refresh process started")
    setRelease1BtnStatus(false, target)
    setReportButtonStatus(true, target)
    setAdjustBtnStatus(false, target)
    operations.doRefresh(target)
    log.info(s"${RootAppConstants.TRANS_END} SSSO refresh process ended")
  }

  val selfServiceStockOrderRefreshSetting = MSCompSettings(() => enableRefreshButton, () => true)
  var selfServiceStockOrderRefresh = MSAjaxLink("selfServiceStockOrderRefresh", selfServiceStockOrderRefreshOnClick,(target: AjaxRequestTarget) => {},
      selfServiceStockOrderWMC,toolTip = "Refresh")(MSAjaxSettings(ConfirmationListener(mainPage, "navigateAwayConfirmation", () => enableReleaseButton),selfServiceStockOrderRefreshSetting))
  selfServiceStockOrderRefresh.setOutputMarkupId(true)
  selfServiceStockOrderWMC.add(selfServiceStockOrderRefresh)
  var selfServiceStockOrderReportDisableOnClick = (target: AjaxRequestTarget) => {}

  val selfServiceReportDisableSetting = MSCompSettings(() => !enableReportButton, () => false)
  var selfServiceStockOrderReportDisable = MSAjaxLink("selfServiceStockOrderReportDisable", selfServiceStockOrderReportDisableOnClick,(target: AjaxRequestTarget) => {} ,selfServiceStockOrderWMC,toolTip = "Report")(selfServiceReportDisableSetting)
  selfServiceStockOrderReportDisable.setOutputMarkupId(true)
  selfServiceStockOrderWMC.add(selfServiceStockOrderReportDisable)

  /* Adding store quantity report disable button to the button Panel */
  /* Using the Link component, as AjaxLink does not opens a new window*/
  var selfServiceStockOrderReport = new Link("selfServiceStockOrderReport") {
    

    def onClick() {
      log.debug("Report button Clicked........")
      log.info(s"${RootAppConstants.TRANS_BEGIN} SSSO Report process started")
          getRequestCycle().scheduleRequestHandlerAfterCurrent(new IRequestHandler() {

        override def detach(requestCycle: IRequestCycle) {}

        override def respond(requestCycle: IRequestCycle) {
          try {
            val today = Calendar.getInstance();
            val day = if (today.get(Calendar.DAY_OF_MONTH)<9) "0"+today.get(Calendar.DAY_OF_MONTH) else today.get(Calendar.DAY_OF_MONTH)
            val month = if (today.get(Calendar.MONTH)<9) "0"+today.get(Calendar.MONTH) else today.get(Calendar.MONTH)
            val year= today.get(Calendar.YEAR)
            val filename="SelfServiceOrders" + day + month +year+"Store"+mainPage.selfServiceStockOrderCriteria.getStoreId
            val httpResponse = requestCycle.getResponse().getContainerResponse().asInstanceOf[HttpServletResponse]
            httpResponse.setContentType("text/csv")
            httpResponse.setHeader("Content-disposition", "attachment; filename=" +filename +".csv")
            val res = httpResponse.getOutputStream()
            val bom = Array(239.toByte, 187.toByte, 191.toByte)
            res.write(bom)
            res.write(operations.createExportData(mainPage).toString().getBytes("UTF-8"))
          } catch {
            case e: IllegalStateException => log.error("")
            case _: Throwable => log.error("")
          }
        }
      });
      log.info(s"${RootAppConstants.TRANS_END} SSSO Report process ended")
    }
    

    override def onConfigure() = {
      setVisibilityAllowed(enableReportButton)
      setEnabled(true)
    }
  }
  selfServiceStockOrderReport.setOutputMarkupId(true)
  selfServiceStockOrderWMC add selfServiceStockOrderReport

  val adjustDisableOnClick = (target: AjaxRequestTarget) => {}
  val adjustDisableSettings = MSCompSettings(() => !enableAdjustButton || mainPage.selfServiceStockOrderCriteria.isHistoryMode, () => false)
  var adjustDisableButton = MSAjaxLink("selfServiceStockOrderAdjustDisable", adjustDisableOnClick, (target: AjaxRequestTarget) => {},selfServiceStockOrderWMC,toolTip = "Calculate")(adjustDisableSettings)
  adjustDisableButton.setOutputMarkupId(true)
  selfServiceStockOrderWMC.add(adjustDisableButton)
  var adjustOnClick = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} SSSO Adjust process started")
    setAdjustBtnStatus(false, target);
    mainPage.listPanel.masterList.foreach((selfServiceStockOrderArticleEntity: SelfServiceStockOrderArticleEntity) => {
      if(selfServiceStockOrderArticleEntity.orderQuantity > selfServiceStockOrderArticleEntity.availableQuantity) {
        selfServiceStockOrderArticleEntity.setOrderQuantity(selfServiceStockOrderArticleEntity.availableQuantity)
      }
    })
    mainPage.removeMsg(target)
    target.add(mainPage.listPanel)
    log.info(s"${RootAppConstants.TRANS_END} SSSO Adjust process ended")
  }
  
  var adjustSettings = MSCompSettings(() => enableAdjustButton && !mainPage.selfServiceStockOrderCriteria.isHistoryMode, () => true)
  var adjustButton = MSAjaxLink("selfServiceStockOrderAdjust", adjustOnClick, (target: AjaxRequestTarget) => {},selfServiceStockOrderWMC,toolTip = "Calculate")(MSAjaxSettings(adjustSettings))
  
  adjustButton setOutputMarkupId(true)
  selfServiceStockOrderWMC add(adjustButton)
  
  /* To enable/disable the order button */
  def setRelease1BtnStatus(isReleaseReq: Boolean, target: AjaxRequestTarget) = {
    this.enableReleaseButton = isReleaseReq
    target.add(selfServiceStockOrderWMC)
  } //end of setRelease1BtnStatus
 /* To enable/disable the order button */
  def setReportButtonStatus(isReleaseReq: Boolean, target: AjaxRequestTarget) = {
    this.enableReportButton = isReleaseReq
    target.add(selfServiceStockOrderWMC)
  } //end of setRelease1BtnStatus
  
  /* To enable/disable the order button */
  def setAdjustBtnStatus(isAdjustReq: Boolean, target: AjaxRequestTarget) = {
    this.enableAdjustButton = isAdjustReq
    target.add(selfServiceStockOrderWMC)
  } //end of setRelease1BtnStatus

  /* To enable/disable the refresh button */
  def setRefreshBtnStatus(isRefreshReq: Boolean, target: AjaxRequestTarget) = {
    this.enableRefreshButton = isRefreshReq
    target.add(selfServiceStockOrderWMC)
  } //end of setRefreshBtnStatus

  /* To enable/disable the save button */
  def setBtnVisibility(isArtView: Boolean, target: AjaxRequestTarget) = {
    target.add(selfServiceStockOrderWMC)

  } //end of setSaveEnabled

  /*  set save btn click status to true/false to avoid multiple click event action  */
  def setSaveBtnClickStatus(isSaveClickReq: Boolean) = {
    this.releaseButtonClicked = isSaveClickReq
    // target.add(selfServiceStockOrderWMC)
  } //end of setSaveEnabled		

  /* To get he save button markupid*/
  def releaseMarkupId = { releaseButton.getMarkupId() }

}