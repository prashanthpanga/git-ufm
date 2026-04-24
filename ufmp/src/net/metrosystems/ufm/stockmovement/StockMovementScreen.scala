package net.metrosystems.ufm.stockmovement

import java.sql.SQLException
import java.util.Date
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.stockmovement.entity.StockMovementFilterEntity
import net.metrosystems.ufm.stockmovement.comp.StockMovementButtonPanel
import net.metrosystems.ufm.stockmovement.comp.StockMovementYellowPanel
import net.metrosystems.ufm.stockmovement.comp.StockMovementArtPanel
import net.metrosystems.ufm.stockmovement.entity.StockMovementArticleEntity
import net.metrosystems.ufm.stockmovement.entity.StockMovementGlue
import scala.collection.mutable.ArrayBuffer
import net.metrosystems.ufm.stockmovement.entity.StockMovementGlue
import net.metrosystems.ufm.stockmovement.comp.StockMovementStorePanel

/**
 * Main screen for Stock Movement Screen, based on the selected or initial information the data  will be loaded.
 */
class StockMovementScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

 def pageCaption: String = getKeyVal("menu_stock_movement")
  def content(): String = { "Stock Movement Screen" }

  /** Variables which will be used in onConfigure */
  /** To decide whether the search results need to be shown or not */
  var isArtBlockVisible = false
  var isStoreBlockVisible = false

  var isArtRecentFilterApplied = true
  var isStoreRecentFilterApplied = true

  var tempFltrEnty: StockMovementFilterEntity = null
  var smGlue: StockMovementGlue = null

  /** Filter -- Yellow Panel */
  def yellowPanel = getYellowPanel

  var yelPanel: StockMovementYellowPanel = null

  /**
   * To make the Yellow panel call singleton
   */
  def getYellowPanel(): StockMovementYellowPanel = {
    if (yelPanel == null) { yelPanel = new StockMovementYellowPanel("yellowPanel", pageParam, this) }
    yelPanel
  }
  /** Button panel*/
  var btnPanel: StockMovementButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: StockMovementButtonPanel = {
    if (btnPanel == null) { btnPanel = new StockMovementButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel

  /** Empty Image*/
  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  //img.setVisible(false)
  add(img)


  /**
   * The lazy val is initialized on demand when first time they are used.
   * The pageParam variable calls loadPageParams method to set all the
   * parameters that are needed for Store Order Transfer. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method.
   */
  lazy val pageParam = loadPageParams

  def loadPageParams = {
    if (rootPageParameters.getValues("paramPUAR").isEmpty()) {
      //rootPageParameters.set("paramDcList", RootApp.vl)
      rootPageParameters.set("paramPUAR", rootSession.getEksg())
      rootPageParameters.set("paramFromDay", rootSession.dateFormat format (DateUtil.today))
      rootPageParameters.set("paramArtNr", if(rootPageParameters.get("paramArtNr").isEmpty())"" else rootPageParameters.get("paramArtNr").toString())
      rootPageParameters.set("paramSubSysNr", if(rootPageParameters.get("paramSubSysNr").isEmpty())"" else rootPageParameters.get("paramSubSysNr").toString())
      rootPageParameters.set("paramUntilDay", rootSession.dateFormat format (DateUtil.today))
      rootPageParameters.set("paramOrdType", if(rootPageParameters.get("paramOrdType").isEmpty())"" else rootPageParameters.get("paramOrdType").toString())
      log.debug("created rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } else {
      log.debug("got rootPageParameters: " + rootPageParameters)
      rootPageParameters
    }

    rootPageParameters
  } //end of loadPageParams

  /** Create an empty list and then re-assign the list with doInitialiye method*/
  var lbStockArtList = ListBuffer[StockMovementArticleEntity]()

  /** Main WebMarkup Container */
  val smArtWMC = new WebMarkupContainer("smArtWMC") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isArtBlockVisible)
    }
  } //end of store order transfer block smArtWMC def   
  smArtWMC.setOutputMarkupId(true)
  smArtWMC.setOutputMarkupPlaceholderTag(true)
  add(smArtWMC)
  
  val storeBlock = new WebMarkupContainer("smDCWMC") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isStoreBlockVisible)
    }
  } //end of storeBlock wmc def   
  storeBlock.setOutputMarkupId(true)
  storeBlock.setOutputMarkupPlaceholderTag(true)
  add(storeBlock)


  /**
   * To get the StrOrdTransFilterEntity, with the selected values in the set filter dialog
   */
  def getSelFilterEntity(): StockMovementFilterEntity = {
    var entity: StockMovementFilterEntity = null
    val isFromFilter = pageParameters.get("isFromfilter").toString
    log.debug("isFromFilter:" + isFromFilter)
    if (isFromFilter != null && isFromFilter.equals("true")) {
       var selectedVals = ArrayBuffer[String]()
      var paramFromDay: Date = null
      /** main filter criteria */
      var paramPUAR = pageParameters.get("paramPUAR").toString()
      var paramDcList = pageParameters.get("paramDcList").toString()
      if (pageParameters.get("paramFromDay").toString().trim().equals("")) paramFromDay = null
      else paramFromDay = DateUtil.dateFormat.parse(pageParameters.get("paramFromDay").toString())
      val artNr = if(rootPageParameters.get("paramArtNr").isEmpty())"" else rootPageParameters.get("paramArtNr").toString()
      val subSysNr =  if(rootPageParameters.get("paramSubSysNr").isEmpty())"" else rootPageParameters.get("paramSubSysNr").toString()
      val delDay =    DateUtil.dateFormat.parse(pageParameters.get("paramUntilDay").toString())
      val ordType = if(rootPageParameters.get("paramOrdType").isEmpty())"" else rootPageParameters.get("paramOrdType").toString()
      
       if (paramDcList != null && paramDcList.length() > 0) {
          selectedVals.clear()
          paramDcList.split(",").foreach((s: String) => selectedVals.append(s.trim))
        } else {
          selectedVals.clear()
        }
      /** Create the selected criteria, with selected information */
      entity = StockMovementFilterEntity(paramPUAR.toInt,selectedVals, artNr,subSysNr,"","","")
      entity.fromDay_=(paramFromDay); entity.untilDay_=(delDay); entity.ordType_=(ordType)
      log.debug("Selected Filter Criteria:" + entity)
    }
     entity
  } //end of getSelFilterEntity

  val selFLEnty = getSelFilterEntity
  
  /**Load the information form database*/
  getSelFlEntyInfo

  def getSelFlEntyInfo(): Unit = {
    if (selFLEnty != null) {
      try {
        lbStockArtList = getStockMovementGlue.getArticleStockInfo()
      } catch {
        case sqlE: SQLException => {
          log.error("Load all store order transfer failed:" ,sqlE)
        }
        case e: Exception => {
          log.error("Load all store order transfer failed:" ,e)
          showMsg("In memory data not loaded.Please wait for while...", "error")
        }
      }
    }
  }

  var smArtPanel: StockMovementArtPanel = getSMArtPanel

  def getSMArtPanel: StockMovementArtPanel = {
    if (lbStockArtList != null && !lbStockArtList.isEmpty && smArtPanel == null) {
      smArtPanel = new StockMovementArtPanel("smArtPanel", applyRecentDataFilter4Art(lbStockArtList), this)
      smArtWMC.add(smArtPanel)
    }
    smArtPanel
  } //end of getSMArtPanel
  
    /* Store table */
 // var smStorePanel: StockMovementStorePanel = getSMStorePanel
  
   val smStorePanel = new StockMovementStorePanel("smStorePanel",   ListBuffer[StockMovementArticleEntity](), this)
  storeBlock addOrReplace smStorePanel
   
  /** Set the visibility based on result taken */
  setVisibilityStatus

  /**
   * To refresh/sync the data with DB
   */
  def doRefresh(target: AjaxRequestTarget) = {
    log.info("Stock Movement screen doRefresh() called......")
    val stockArtList = ListBuffer[StockMovementArticleEntity]()
        stockArtList.++=(getStockMovementGlue.getArticleStockInfo())
    if (stockArtList.size > 0) {
      smArtPanel.masterList.clear()
      smArtPanel.masterList.++=:( if (isArtRecentFilterApplied) applyRecentDataFilter4Art(stockArtList) else stockArtList)
      smArtPanel.sortEntites(smArtPanel.masterList)
      target add smArtPanel.artWmc
      target add btnPanel.artWmc
    }

  } //end of doRefresh

  /**
   * To toggle between  only recent updates and show all records
   */
  def doArtPanelFilter(target: AjaxRequestTarget) = {
    log.info("Stock Movement screen doArtPanelFilter() called......")
    val stockArtList = if (!isArtRecentFilterApplied) applyRecentDataFilter4Art(lbStockArtList) else lbStockArtList
    if (stockArtList.size > 0) {
      //smArtPanel.masterList.clear()
      //smArtPanel.masterList.++=:(stockArtList)
      smArtPanel.sortEntites(stockArtList)
      target add smArtPanel.artWmc
      isArtRecentFilterApplied = (!isArtRecentFilterApplied)
      target add btnPanel.artWmc
    }

  } //end of doArtPanelFilter

  /**
   * To toggle between  only recent updates and show all records
   */
  def doStorePanelFilter(target: AjaxRequestTarget) = {
    log.info("Stock Movement screen doStorePanelFilter() called......")
    val stockStoreList = if (!isStoreRecentFilterApplied) applyRecentDataFilter4Store(smArtPanel.selArtEnty.storeEntityList) else smArtPanel.selArtEnty.storeEntityList
    if (stockStoreList.size > 0) {
      smStorePanel.setStoreData(stockStoreList)
      target add smStorePanel.wmc
      isStoreRecentFilterApplied = (!isStoreRecentFilterApplied)
      target add btnPanel.storeWmc
    }

  } //end of doStorePanelFilter

  /**Apply Filter to Show only Latest Transaction records*/
  def applyRecentDataFilter4Art(artStockList: ListBuffer[StockMovementArticleEntity]) = {

    var artStockFilterList = ListBuffer[StockMovementArticleEntity]()
    artStockList.groupBy(ele => (ele.artNr, ele.varNr, ele.gebiNr, ele.ordNo)).foreach(ordEle => {
      artStockFilterList.+=(ordEle._2.sortBy(_.id).reverse.head)
    })
    artStockFilterList
  }
  /**Apply Filter to Show only Latest Transaction records*/
  def applyRecentDataFilter4Store(storeEntityList: ListBuffer[StockMovementArticleEntity]) = {
    var storeStockFilterList = ListBuffer[StockMovementArticleEntity]()
    storeEntityList.groupBy(ele => (ele.artNr, ele.varNr, ele.gebiNr, ele.ordNo, ele.sid)).foreach(stEle => {
      storeStockFilterList.+=(stEle._2.sortBy(_.id).reverse.head)
    })
    storeStockFilterList
  }

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    if (lbStockArtList.size == 0) {
      this.isArtBlockVisible = false
      img.setVisible(true)
    } else {
      this.isArtBlockVisible = true
      img.setVisible(false)
    }
    this.isStoreBlockVisible = false
  } //end of setVisibilityStatus
  
  /**
   * Method to view the Article, DC info
   */
  def showArtDCView(target: AjaxRequestTarget) = {
    this.isArtBlockVisible = true
    this.isStoreBlockVisible = false

    target.add(smArtWMC)
    target.add(storeBlock)
    target.add(btnPanel.artWmc)
    target.add(btnPanel.storeWmc)

    // for focussing 
    //target.appendJavaScript("var txtfield=$('input.[tabIndex=" + (saArtList.currArtOnPaginatorIndex + 1) + "-1" + "]');$(txtfield).select();")
    //target.appendJavaScript("$('tr[name=articleRow]').filter(function(){ return $(this).attr('tabIndex') == '" + (saArtList.currArtIndex + 1) + "'; }).click();")
    
  } //end of changeToMainView

  /**
   * Method to view the store info
   */
  def showStoreView(target: AjaxRequestTarget) = {
    //hide the article-DC view and display the store view
    this.isArtBlockVisible = false
    this.isStoreBlockVisible = true
    target.add(smArtWMC)
    target.add(storeBlock)
    target.add(btnPanel.artWmc)
    target.add(btnPanel.storeWmc)
    
  } //end of showStoreView

  /**create Glue object with selected filter entity*/
  def getStockMovementGlue = {
    if (smGlue == null) smGlue = new StockMovementGlue(selFLEnty)
    smGlue
  } //end of getStockMovementGlue

  def showMsg(msg: String, msgType: String): Unit = {
    msgType match {
      case "info" => info(msg)
      case "error" => error(msg)
      case _ => "Not supported type"
    } //end of match
    add(feedbackPanel)
  } //end of showMsg  

  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.info("Entering onInitialize()")
    super.onInitialize()
    log.info("Leaving onInitialize()")
  }

}