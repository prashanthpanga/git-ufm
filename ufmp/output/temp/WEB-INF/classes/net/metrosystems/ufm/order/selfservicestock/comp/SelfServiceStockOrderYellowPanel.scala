package net.metrosystems.ufm.order.selfservicestock.comp

import java.util.Date

import scala.annotation.serializable
import scala.collection.JavaConversions.asScalaBuffer

import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.panel.MSYellowPanel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession

class SelfServiceStockOrderYellowPanel(id: String, var pageParam: PageParameters, mainPage: SelfServiceStockOrderScreen) extends MSYellowPanel(id) {

  /* Create a modal window component and add it to the Panel */
  /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
  // val modalpanel: SelfServiceStockOrderFilterPanel = new SelfServiceStockOrderFilterPanel(modal.getContentId, modal, pageParam, mainPage)
  var isModalEnabled = true
  val modalpanel = new SelfServiceStockOrderFilterPanel(modal.getContentId, modal, pageParam, mainPage) {
      override protected def onConfigure() = {
        setEnabled(isModalEnabled)
      } 
  }  
  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat

  val yellowPanelForm = new Form("YellowPanelForm")
  this add (yellowPanelForm)
  this.setOutputMarkupId(true)
  yellowPanelForm.setOutputMarkupId(true)

  val wmc = new WebMarkupContainer("yellowwmc")
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)

  val modalLinkPurchaseArea = MSAjaxLink("showModalPurchaseArea",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.purchaseAreaField, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call modallink purchase area")
    })
  modalLinkPurchaseArea.setOutputMarkupId(true)

  val modalLinkSalesLine = MSAjaxLink("showModalSalesLine",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.salesLineField, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call modallink sales line")
    })

  val modalLinkStoreID = MSAjaxLink("showModalSID",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.storeIdField, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call modallink SID")
    })

  val modalLinkOrderDay = MSAjaxLink("showModalOrderDay",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.orderDayField, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call modallink orderday")
    })

  def openModal(component: Component, target: AjaxRequestTarget) {
    target.focusComponent(component)
    /*
     * The Reason for:
     * 		target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  }

  var purchaseAreaParameter = if (pageParam.getNamedKeys().contains(SelfServiceStockOrderOperations.PARAMETER_PURCHASE_AREA)) pageParam.getValues(SelfServiceStockOrderOperations.PARAMETER_PURCHASE_AREA).head.toString else ""
  mainPage.selfServiceStockOrderCriteria.setPurchaseArea(purchaseAreaParameter)

  val session = getSession().asInstanceOf[RootSession]

  val salesLineParameter = if (pageParam.getNamedKeys().contains(SelfServiceStockOrderOperations.PARAMETER_SALES_LINE)) pageParam.getValues(SelfServiceStockOrderOperations.PARAMETER_SALES_LINE).head.toString else ""
  log.debug("SalesLine " + salesLineParameter)

  val storeIDParameter = if (pageParam.getNamedKeys().contains(SelfServiceStockOrderOperations.PARAMETER_STORE_ID)) pageParam.getValues(SelfServiceStockOrderOperations.PARAMETER_STORE_ID).head.toString else ""
  log.debug("StoreID " + storeIDParameter)

  val isFromFilter = pageParam.get("isFromfilter").toString
  var orderDayParameter = pageParam.get(SelfServiceStockOrderOperations.PARAMETER_ORDER_DAY).toString

  if (isFromFilter != null && isFromFilter.equals("true")) {
    orderDayParameter = if (pageParam.getNamedKeys().contains(SelfServiceStockOrderOperations.PARAMETER_ORDER_DAY)) pageParam.getValues(SelfServiceStockOrderOperations.PARAMETER_ORDER_DAY).head.toString else ""
  } else {
    orderDayParameter = session.dateFormat format new Date(System.currentTimeMillis())
  }
  var deliveryDayParameter = ""
  if (isFromFilter != null && isFromFilter.equals("true")) {
    if(mainPage.selfServiceStockOrderCriteria.isHistoryMode) {
      if(!mainPage.listPanel._masterList.isEmpty) {
        deliveryDayParameter = session.dateFormat.format(mainPage.listPanel._masterList.head.stockDeliveryDay)
      }
    } else {
	  deliveryDayParameter = session.dateFormat.format(mainPage.selfServiceStockOrderCriteria.getDeliveryDay())
    }
  }

  var vSID = storeIDParameter
  var vSL = salesLineParameter

  modalLinkPurchaseArea.add(new MSLabel("parameterPurchaseArea", VarModel(purchaseAreaParameter,purchaseAreaParameter_=)))
  modalLinkSalesLine.add(new MSLabel("parameterSalesLine", VarModel(salesLineParameter)))
  modalLinkStoreID.add(new MSLabel("parameterStoreID", VarModel(vSID,vSID_=)))
  modalLinkOrderDay.add(new MSLabel("parameterOrderDay", VarModel(orderDayParameter)))
  

  /**
   * Add all the AjaxLink's components to the Panel
   */
  wmc.add(modalLinkPurchaseArea)
  wmc.add(modalLinkSalesLine)
  wmc.add(modalLinkStoreID)
  wmc.add(modalLinkOrderDay)
  wmc.add(new MSLabel("parameterDeliveryDay", VarModel(deliveryDayParameter)))
  yellowPanelForm.add(wmc)

  /* This method is over ridden to set the  width and height of the modal window.
   * Callback method that will be called from javascript on F7 - see F7Behavior for binding
   * overwrite this method to change the action that will take place in response to f7 keystroke
   */
  override def onInitialize() {
    super.onInitialize()
    /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(800)
    modal.setInitialHeight(600)
    modal.setContent(modalpanel)
    add(modal)
  }
}