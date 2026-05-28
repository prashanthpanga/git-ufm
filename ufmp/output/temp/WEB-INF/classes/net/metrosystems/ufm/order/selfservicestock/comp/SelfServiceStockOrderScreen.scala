package net.metrosystems.ufm.order.selfservicestock.comp

import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.EmptyPanel
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.request.resource.ContextRelativeResource
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.spring.injection.annot.SpringBean
import net.metrosystems.ufm.order.dao.OrderService
import net.metrosystems.base.web.RootApp
import java.util.Date
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderFilter
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import net.metrosystems.ufm.generalparameter.entity.PurchaseAreaTabGlue
import org.joda.time.DateTime
import org.joda.time.MutableDateTime
import net.metrosystems.ufm.generalparameter.entity.PuarCutOffTimeEntity
import org.apache.wicket.ajax.AjaxRequestTarget

class SelfServiceStockOrderScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage {
  @SpringBean
  var orderService: OrderService = _
  var tranEnd = ""
  val comsOrdNUm = RootApp.comsOrderBy
  lazy val pageParams = determinePageParam

  def determinePageParam = {

    if (Option(pageParameters.get("userid")) != None) {
      /* Initial values assigned to Stock Order */
      val sdf = RootApp.dateFormat

      /* The Order day is set to current date */
      val parameterOrderDay = rootSession.dateFormat format new Date(System.currentTimeMillis())

      if (pageParameters.get(SelfServiceStockOrderOperations.PARAMETER_PURCHASE_AREA).isEmpty()) {
    	val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
        pageParameters.set(SelfServiceStockOrderOperations.PARAMETER_PURCHASE_AREA, if (selPuarOpt != None) checkEksg(selPuarOpt.get.asInstanceOf[Int]) else rootSession.getEksg())
      }

      /* The Assortment is null */
      if (pageParameters.get(SelfServiceStockOrderOperations.PARAMETER_ORDER_DAY).isEmpty()) {
        pageParameters.set(SelfServiceStockOrderOperations.PARAMETER_ORDER_DAY, parameterOrderDay)
      }

      pageParameters.set(SelfServiceStockOrderOperations.PARAMETER_SALES_LINE, RootApp.vl)
      //pageParameters.set(SelfServiceStockOrderOperations.PARAMETER_STORE_ID, "")


      pageParameters
    } else {
      log.debug("got pageParameters: " + pageParameters)
      val selPuarStrValue = pageParameters.get(SelfServiceStockOrderOperations.PARAMETER_PURCHASE_AREA)
      rootSession.capture.put(rootSession.sel_puar, if(selPuarStrValue.isNull()) rootSession.getEksg() else (selPuarStrValue.toString().toInt))

      pageParameters
    }
  } 

  var selfServiceStockOrderCriteria = SelfServiceStockOrderFilter()
  val storeMemoryData = RootApp.proxyMD.getStoreInfoMap()

  def updateSearchCriteriaFromParameters(pageParameters: PageParameters) {
    if (pageParameters.getNamedKeys().contains(SelfServiceStockOrderOperations.PARAMETER_SALES_LINE)) {
      selfServiceStockOrderCriteria.salesLine = Option(pageParameters.get(SelfServiceStockOrderOperations.PARAMETER_SALES_LINE).toInt)
    }
    if (pageParameters.getNamedKeys().contains(SelfServiceStockOrderOperations.PARAMETER_PURCHASE_AREA) && Option(pageParameters.get(SelfServiceStockOrderOperations.PARAMETER_PURCHASE_AREA)) != None) {
      selfServiceStockOrderCriteria.purchaseArea = Option(pageParameters.get(SelfServiceStockOrderOperations.PARAMETER_PURCHASE_AREA).toInt)
    }
    if (pageParameters.getNamedKeys().contains(SelfServiceStockOrderOperations.PARAMETER_STORE_ID) && Option(pageParameters.get(SelfServiceStockOrderOperations.PARAMETER_STORE_ID)) != None) {
      selfServiceStockOrderCriteria.storeId = Option(pageParameters.get(SelfServiceStockOrderOperations.PARAMETER_STORE_ID).toString)
    }
    if (pageParameters.getNamedKeys().contains(SelfServiceStockOrderOperations.PARAMETER_ORDER_DAY) && Option(pageParameters.get(SelfServiceStockOrderOperations.PARAMETER_ORDER_DAY)) != None) {
      selfServiceStockOrderCriteria.orderDay = Option(RootApp.dateFormat.parse(pageParameters.get(SelfServiceStockOrderOperations.PARAMETER_ORDER_DAY).toString()))
    }
    
    if (pageParameters.getNamedKeys().contains(SelfServiceStockOrderOperations.PARAM_MERCH_GRP) && pageParameters.get(SelfServiceStockOrderOperations.PARAM_MERCH_GRP) != null  && pageParameters.get(SelfServiceStockOrderOperations.PARAM_MERCH_GRP) != "" ) {
      selfServiceStockOrderCriteria.merchGrp = pageParameters.get(SelfServiceStockOrderOperations.PARAM_MERCH_GRP).toString()
    }
    /*  get store info based on the store ID from the form */

    /*storeMemoryData.foreach(ele => {
      var paramSID = selfServiceStockOrderCriteria.storeId.get

      if (ele._2.stNr == paramSID.toInt) selfServiceStockOrderCriteria.storeHierLfd = Option(ele._2.stHierLfd.toString)
    }) // end of foreach
*/
    if (selfServiceStockOrderCriteria.storeId != None) {
      val optionStore = storeMemoryData.find(ele => ele._2.stNr == selfServiceStockOrderCriteria.storeId.get.split("-").head.trim().toInt)
      if (optionStore != None) {
        selfServiceStockOrderCriteria.storeHierLfd = Option(optionStore.get._2.stHierLfd)
      }
    }
    if(pageParameters.get("isFromfilter").toString() == "true") {
      selfServiceStockOrderCriteria.setDeliveryDay(orderService.calculateLeadTime(selfServiceStockOrderCriteria))
    }
    tranEnd = pageParameters.get("tranEnd").toString()
  }

  def loadMasterList(target:AjaxRequestTarget): List[SelfServiceStockOrderArticleEntity] = {
    //pageParams.mergeWith(pageParameters)
    updateSearchCriteriaFromParameters(pageParameters)
        
    orderService.loadSelfServiceOrders(selfServiceStockOrderCriteria, rootSession.userId())
  }
  
  def loadReportData(): List[SelfServiceStockOrderArticleEntity] = {
    orderService.loadReportData(selfServiceStockOrderCriteria, rootSession.userId())
  }
  
  
  //def yellowPanel = new SelfServiceStockOrderYellowPanel("yellowPanel", pageParams, this)
  def yellowPanel = getYellowPanel
  
  var yelPanel: SelfServiceStockOrderYellowPanel = null

  /**
   * To make the Yellow panel call singleton
   */
  def getYellowPanel(): SelfServiceStockOrderYellowPanel = {
    if (yelPanel == null) { yelPanel = new SelfServiceStockOrderYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  }
  
  
  def pageCaption: String = { getKeyVal("masterData.ordering.selfservicestockorders.main_menu") };
  override def title = getKeyVal("masterData.ordering.selfservicestockorders.main_menu")
  val buttonPanel = new SelfServiceStockOrderButtonPanel("buttonPanel", this)
  var target=getRequestCycle.find(classOf[AjaxRequestTarget])
  val listPanel = new SelfServiceStockOrderPanel("self_service_stock_order_panel", loadMasterList(target), this)
  listPanel setOutputMarkupId (true)

  val operations = new SelfServiceStockOrderOperations(this)

  /* Main WebMarkup Container */
  val wmcSelfServiceStockOrder = new WebMarkupContainer("mainWmcSelfServiceStockOrder") {
    override protected def onConfigure() = {
      setVisibilityAllowed(true)
    }
  } //end of artDcBlock wmc def

  wmcSelfServiceStockOrder.setOutputMarkupId(true)
  wmcSelfServiceStockOrder.setOutputMarkupPlaceholderTag(true)
  wmcSelfServiceStockOrder add listPanel
  add(wmcSelfServiceStockOrder)

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!listPanel.showData)
  add(img)

}