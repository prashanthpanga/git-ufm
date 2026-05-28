package net.metrosystems.ufm.orderinfo

import java.util.Calendar
import java.util.Date
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.EmptyPanel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.StoreInfoEntity
import net.metrosystems.ufm.common.masterdata.StoreInfoGlue
import net.metrosystems.ufm.orderinfo.comp.OrderInfoPanel
import net.metrosystems.ufm.orderinfo.comp.OrderInfoYellowPanel
import net.metrosystems.ufm.orderinfo.entity.OrderInfoEntity
import net.metrosystems.ufm.orderinfo.entity.OrderInfoFilterEntity
import net.metrosystems.ufm.orderinfo.entity.OrderInfoGlue
import net.metrosystems.ufm.orderinfo.entity.StoreSearchEntity
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.ufm.orderinfo.entity.OrderInfoFilterEntity

class OrderInfoScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage {

  val session = getSession().asInstanceOf[RootSession]
  var ordersList = List[OrderInfoEntity]()
  var dsdorderList = List[OrderInfoEntity]()
  var selectedStores = Array[String]()
  var showAllOrders = " "
  val dateFormat = DateUtil.dateFormat
  var showData = false;
  var filterImg = false
  var lbPMArtList = List[OrderInfoEntity]()
  var validate = new OrderInfoValidation(this)
  //def yellowPanel: WebMarkupContainer
  def pageCaption: String = "Order Information"
  override def title = { "UFM - Next Generation - " + pageCaption }

  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: OrderInfoYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): OrderInfoYellowPanel = {
    if (yelPanel == null) { yelPanel = new OrderInfoYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel

  //def buttonPanel: Panel = new EmptyPanel("buttonPanel")
  var btnPanel: OrderInfoButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: OrderInfoButtonPanel = {
    if (btnPanel == null) { btnPanel = new OrderInfoButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel
  val omArtFunc = (stInfoEnty: StoreInfoEntity) => StoreSearchEntity(stInfoEnty.stNr, stInfoEnty.stHierLfd, stInfoEnty.stName)
  var storeInfoGlue: StoreInfoGlue = new StoreInfoGlue()

  var allStores: ListBuffer[StoreSearchEntity] = null;
  if (true) { allStores = (ListBuffer().++=:(storeInfoGlue.getAllStoresInfoMap().values.toList.map(ele => omArtFunc(ele)))).sortBy(_.id).filter(ele => userSidList.contains(ele.id)) }
  else { allStores = (ListBuffer().++=:(RootApp.proxyMD.getStoreInfoMap().values.toList.map(ele => omArtFunc(ele)))).sortBy(_.id) }

  var stores = allStores.map(ele => ele.id).intersect(userSidList) mkString (",")
  var storesHid = allStores.map(ele => ele.hid) mkString (",")
  var dcDBList = RootApp.proxyMD.getDCInfoMap().keys.toList.map(s => s.toString())
  lazy val pageParams: PageParameters = loadPageParameters
  def caldate(nodays: Int, givendate: Date) = {
    var cal = Calendar.getInstance()
    cal.setTime(new Date(givendate.getTime))
    cal.add(Calendar.DATE, nodays)
    cal.getTime()
  }
  def loadPageParameters() = {
    var paramselectedStores = if (!pageParameters.get("paramStores").isNull() && !pageParameters.get("paramStores").equals("")) pageParameters.get("paramStores").toString()
    else stores
    var paramselectedStoresHid = if (!pageParameters.get("paramStoresHid").isNull() && !pageParameters.get("paramStoresHid").equals("")) pageParameters.get("paramStoresHid").toString()
    else storesHid
    //session
    var paramOrderDay = if (!pageParameters.get("paramOrderDay").isNull() && !pageParameters.get("paramOrderDay").equals("")) pageParameters.get("paramOrderDay").toString()
    else RootApp.dateFormat format new Date(System.currentTimeMillis())
    var paramODayUntil = if (!pageParameters.get("paramOrderDayUntil").isNull() && !pageParameters.get("paramOrderDayUntil").equals("")) pageParameters.get("paramOrderDayUntil").toString()
    else RootApp.dateFormat format caldate(-10, new Date(System.currentTimeMillis()))
    var paramDelDayFrom = if (!pageParameters.get("paramDelDayFrom").isNull() && !pageParameters.get("paramDelDayFrom").equals("")) pageParameters.get("paramDelDayFrom").toString()
    else RootApp.dateFormat format caldate(-10, new Date(System.currentTimeMillis()))
    var paramDeldayUntil = if (!pageParameters.get("paramDelDayUntil").isNull() && !pageParameters.get("paramDelDayUntil").equals("")) pageParameters.get("paramDelDayUntil").toString()
    else RootApp.dateFormat format caldate(10, new Date(System.currentTimeMillis()))
    pageParameters.set("paramStoresHid", paramselectedStoresHid)
    pageParameters.set("paramStores", paramselectedStores)
    pageParameters.set("paramOrderDay", paramOrderDay)
    pageParameters.set("paramOrderDayUntil", paramODayUntil)
    pageParameters.set("paramDelDayFrom", paramDelDayFrom)
    pageParameters.set("paramDelDayUntil", paramDeldayUntil)
    pageParameters.set("paramArtNr", pageParameters.get("paramArtNr").toString())
    pageParameters.set("paramSupNr", pageParameters.get("paramSupNr").toString())
    pageParameters.set("paramSubArtNr", pageParameters.get("paramSubArtNr").toString())
    var paramDCs = if (!pageParameters.get("paramDC").isNull() && !pageParameters.get("paramDC").equals("")) pageParameters.get("paramDC").toString()
    else if (dcDBList.size > 0) dcDBList.sorted.head else ""
    pageParameters.set("paramDC", paramDCs)
    pageParameters
  }

  def getSelFilterEntity(): Option[OrderInfoFilterEntity] = {
    var entity: Option[OrderInfoFilterEntity] = None

    val isFromFilter = pageParameters.get("isFromFilter").toString
    log.debug("isFromFilter:" + isFromFilter)
    if (isFromFilter != null && isFromFilter.equals("true")) {
      var paramValidFrom: Date = null
      /** main filter criteria */
      val prmOrderDay = pageParameters.get("paramOrderDay").toString
      val prmOrderDayUntil = pageParameters.get("paramOrderDayUntil").toString
      val prmDelDayFrom = pageParameters.get("paramDelDayFrom").toString
      val prmDelDayUntil = pageParameters.get("paramDelDayUntil").toString
      val DC = pageParameters.get("paramDC").toString
      val supplier = if (pageParameters.get("paramSupplier").isEmpty()) "" else pageParameters.get("paramSupplier").toString
      val supplierName = if (pageParameters.get("paramSupplierName").isEmpty()) "" else pageParameters.get("paramSupplierName").toString
      val artNr = if (pageParameters.get("paramArtNr").isEmpty()) "" else pageParameters.get("paramArtNr").toString
      val subArtNr = if (pageParameters.get("paramSubArtNr").isEmpty()) "" else pageParameters.get("paramSubArtNr").toString
      val supNr = if (pageParameters.get("paramSupNr").isEmpty()) "" else pageParameters.get("paramSupNr").toString
      val subsysNr = if (pageParameters.get("paramSubArtNr").isEmpty()) "" else pageParameters.get("paramSubArtNr").toString
      val StoresHid = pageParameters.get("paramStoresHid").toString
      val Stores = pageParameters.get("paramStores").toString
      var orderDay: Date = (prmOrderDay != null & !prmOrderDay.equals("")) match {
        case true => try {
          dateFormat.parse(prmOrderDay)
        } catch {
          case _: Throwable => { log.error("Unable to parse the date:" + prmOrderDay); null }
        } //end of try.
        case _ => null
      }
      var orderDayUntil: Date = (prmOrderDayUntil != null & !prmOrderDayUntil.equals("")) match {
        case true => try {
          dateFormat.parse(prmOrderDayUntil)
        } catch {
          case _: Throwable => { log.error("Unable to parse the date:" + prmOrderDay); null }
        } //end of try.
        case _ => null
      }
      var delDayFromDay: Date = (prmDelDayFrom != null & !prmDelDayFrom.equals("")) match {
        case true => try {
          dateFormat.parse(prmDelDayFrom)
        } catch {
          case _: Throwable => { log.error("Unable to parse the date:" + prmDelDayFrom); null }
        } //end of try. 
        case _ => null
      }

      var delDayUntilDay: Date = (prmDelDayUntil != null & !prmDelDayUntil.equals("")) match {
        case true => try {
          dateFormat.parse(prmDelDayUntil)
        } catch {
          case _: Throwable => { log.error("Unable to parse the date:" + prmDelDayUntil); null }
        } //end of try.
        case _ => null
      }

      /** create filter panel with selected data */
      entity = Some(OrderInfoFilterEntity(
        orderDay, orderDayUntil,
        delDayFromDay,
        delDayUntilDay,
        supplier, DC, artNr, subArtNr, Stores, StoresHid))
      entity.get.artNr_=(artNr)
      entity.get.orderDayFrom_=(orderDay)
      entity.get.orderDayUntil_=(orderDayUntil)
      entity.get.delDayFrom_=(delDayFromDay)
      entity.get.DelDayUntil_=(delDayUntilDay)
      entity.get.supplier_=(supplier)
      entity.get.dc_=(DC)
      entity.get.subArtNr_=(subArtNr)
      entity.get.selStId_=(stores)
      //entity.get.selhId_=(storesHid) 

    }
    entity
  } //end of getFilterEntity

  val selFLEnty = getSelFilterEntity

  if (selFLEnty != None) {
    doDBCall()
  }
  def doDBCall() {
    selectedStores = selFLEnty.get.selhId.split(",")
    // should call Glue and get Actual data
    ordersList = new OrderInfoGlue(selFLEnty.get).getOrdersList1.toList
    dsdorderList = new OrderInfoGlue(selFLEnty.get).getDsdOrdersList //dsdlist
    val storeMD = RootApp.proxyMD.getStoreInfoMap()
    if (!dsdorderList.isEmpty) {
      dsdorderList.foreach(artEle => {
        storeMD.foreach(stid =>
          if (stid._2.stHierLfd == artEle.Hid)
            artEle.storeId = stid._2.stNr)
      });
    }
    if (!ordersList.isEmpty) {
      ordersList.foreach(artEle => {
        storeMD.foreach(stid =>
          if (stid._2.stHierLfd == artEle.Hid)
            artEle.storeId = stid._2.stNr)
      });
    }
    if (rootSession.isStroreUser) {
      showAllOrders = "showAllOrders"
    } else {
      showAllOrders = "dontShowAllOrders"
    }

  }
  def doRefresh(target: AjaxRequestTarget) = {
    log.info("Price maintenance called doRefresh() method......")
    removeMsg(target)
    ordersPanel.totalOrders.clear()
    doDBCall()
    ordersPanel = new OrderInfoPanel("orderInfoPanel", ordersList.to[ListBuffer], dsdorderList.to[ListBuffer], showAllOrders, selectedStores, this) //add one more list(dsdlist)
    target add showDataWmc.replace(ordersPanel)

  } //end of doRefresh

  def callOrderInfoParameters() = {
    var submitParameters: PageParameters = new PageParameters

    submitParameters.set("paramOrderDay", rootPageParameters.get("paramOrderDay"))
    submitParameters.set("paramOrderDayUntil", rootPageParameters.get("paramOrderDayUntil"))
    submitParameters.set("paramDelDayFrom", rootPageParameters.get("paramDelDayFrom"))
    submitParameters.set("paramDelDayUntil", rootPageParameters.get("paramDelDayUntil"))
    submitParameters.set("paramSupplier", if (rootPageParameters.get("paramSupplier").isNull()) "" else rootPageParameters.get("paramSupplier"))
    submitParameters.set("paramDC", if (rootPageParameters.get("paramDC").isNull()) "" else rootPageParameters.get("paramDC"))
    submitParameters.set("paramDcList", if (rootPageParameters.get("paramDcList").isNull()) "" else rootPageParameters.get("paramDcList"))
    submitParameters.set("paramArtNr", if (rootPageParameters.get("paramArtNr").isNull()) "" else rootPageParameters.get("paramArtNr"))
    submitParameters.set("paramSubArtNr", if (rootPageParameters.get("paramSubArtNr").isNull()) "" else rootPageParameters.get("paramSubArtNr"))
    submitParameters.set("paramStoresHid", if (rootPageParameters.get("paramStoresHid").isNull()) "" else rootPageParameters.get("paramStoresHid"))
    submitParameters.set("paramStores", if (rootPageParameters.get("paramStores").isNull()) "" else rootPageParameters.get("paramStores"))

    //To differentiate whether it is from main screen or from filter 
    log.info("submitparameter for Project article: " + submitParameters)
    setResponsePage(classOf[OrderInfoScreen], submitParameters)
  }
  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!showData)
  this.add(img)

  /**create Glue object with selected filter entity*/

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    if (ordersList.size == 0 && dsdorderList.size == 0) {
      this.showData = false
      img.setVisible(true)
    } else {
      buttonPanel.isBtnPanelVisiable = true
      this.showData = true
      img.setVisible(false)
    }
  } //end of setVisibilityStatus

  setVisibilityStatus

  /**
   * creating the DIV Blocks, so one can address the Price Maintenance Block
   */
  val showDataWmc = new WebMarkupContainer("showDataWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showData)
    }
  } //end of showDataWmc  def   
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)
  this add showDataWmc

  var ordersPanel: OrderInfoPanel = getOrderInfoPanel

  def getOrderInfoPanel: OrderInfoPanel = {
    ordersPanel = new OrderInfoPanel("orderInfoPanel", ordersList.to[ListBuffer], dsdorderList.to[ListBuffer], showAllOrders, selectedStores, this) //add one more list(dsdlist)
    showDataWmc.add(ordersPanel)
    ordersPanel
  } //end of getPMPanel

  def showMsg(msg: String, msgType: String): Unit = {
    msgType match {
      case "info"  => info(msg)
      case "error" => error(msg)
      case _       => "Not supported type"
    } //end of match
    add(feedbackPanel)
  } //end of showMsg 

  override def onInitialize() {
    log.info("entering onInitialize()")
    super.onInitialize()
    this.menulv.setVisible(false)
    log.info("leaving onInitialize()")
  }

}