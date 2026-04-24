package net.metrosystems.ufm.supplierassignment.comp

import java.lang.Override
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions._
import scala.collection.mutable.{ HashMap, ListBuffer, ListMap, LinkedHashMap }
import scala.math.BigDecimal.javaBigDecimal2bigDecimal
import org.apache.wicket.Component
import org.apache.wicket.ajax.{ AbstractDefaultAjaxBehavior, AjaxRequestTarget }
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.markup.html.form.AjaxCheckBox
import org.apache.wicket.behavior.Behavior
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.{ Item, RepeatingView }
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import org.apache.wicket.model.{ IModel, Model }
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.image.TrafficLight
import net.metrosystems.base.web.component.label.{ MSCurrencyLabel, MSLabel }
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.ufm.supplierassignment.SAScreen
import net.metrosystems.ufm.supplierassignment.entity.SAStoreEntity
import org.apache.wicket.markup.html.list.ListView
import org.apache.wicket.markup.html.list.ListItem
import net.metrosystems.ufm.supplierassignment.entity.SAOrderEntity
import org.apache.wicket.AttributeModifier
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDRoundParamEntity
import net.metrosystems.ufm.supplierassignment.entity.SADCEntity
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.ufm.supplierassignment.entity.SAStoreEntity
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.ufm.supplierassignment.entity.SADCEntity
import org.apache.wicket.markup.head.OnLoadHeaderItem
import org.apache.wicket.ajax.attributes.AjaxCallListener
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.component.label.MSFloatLabel
import net.metrosystems.ufm.supplierassignment.entity.SAReadGlue
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import net.metrosystems.ufm.mms.dao.StoreStockDAOImpl
import net.metrosystems.ufm.mms.dao.StoreStockDAO
import org.springframework.beans.factory.annotation.Autowired
import org.apache.wicket.spring.injection.annot.SpringBean
import net.metrosystems.ufm.mms.service.MMSStoreService
import net.metrosystems.ufm.stockassignment.comp.StockAssignStorePromoPanel
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import org.apache.wicket.behavior.AttributeAppender
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import net.metrosystems.base.web.RootApp

class SAStorePanel(id: String, val dcMap: Map[Int, List[SAStoreEntity]], mainPage: SAScreen) extends Panel(id) {
  @SpringBean
  var mmsStoreService:MMSStoreService=_

  var doCallNextButton = false
  def getDoCallNextButton() = doCallNextButton
  val ajaxCBFunct = (target: AjaxRequestTarget) => {}
    
  val modalPromoDia = new MSModalWindow("modalPromoDia")
  val modalPromoPanel = new StockAssignStorePromoPanel(modalPromoDia.getContentId, modalPromoDia)
  modalPromoDia.setContent(modalPromoPanel)
  
   override def onInitialize() {
    super.onInitialize()
    this.add(modalPromoDia)
  }

  /* callback Wicket from Javascript after the tab Event on last Textfield ...
     Why like that?
     Form update did not happen when SimpleAttributeModifier is called - so the value from the Textfield is not updated
     therefore in the wicketAjaxGet we pass the value of the Textfield via Javascipt as a Requestparameter and read it here.
    We only update if the new value differs from the old ones. */
  val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      log.debug("called AbstactDefaultBehavior ... ")
      target.appendJavaScript("$('input[name=next]').click();")
      doCallNextButton = true
    }
  }
  this add (abstrBehave)

  def getDCBBXDList() = {
    val dcSupMap = new HashMap[Int, List[SAOrderEntity]]()
    mainPage.getSelectedArticle.dcList.foreach(ele => dcSupMap.put(ele.dcNo, ele.supplierList.toList))
    dcSupMap
  }

  /* A form of this page */
  val storeForm = new Form("storeForm")
  var isFromArticle: Boolean = true
  /* Set the article title info, by fetching from asartlist panel, dynamically */
  val articleInfo = new MSLabel("articleInfo", VarModel(mainPage.saArtList.storeArtTile))

  //var toggleAscSort = false

  /*global Index*/
  var globalindex: Int = 0
  var tabIndex = 1

  var dcTitleMap = new HashMap[Int, String]()

  /*Variable for getting the
	 * size of pages for the page
	 * switching issue when tabbing through
	 */
  var pageSize = 300

  var storePromoList: ListBuffer[Int] = ListBuffer()
  def setPromoData(artNo: Int, varNo: Int, bdlNo: Int, ddSid: String) = {
    storePromoList = new PromotionInfoGlue().getArtStorePromoInfo(DateUtil.toSqlDate(ddSid), ArtVarGeb(artNo, varNo, bdlNo))
  }
  
  def isInPromotion(promoList: ListBuffer[Int], storeEnt: SAStoreEntity): Boolean = {
    (promoList.find(_ == storeEnt.sid) != None)
  }
  
  /* Constructor starts here */
  this add storeForm
  articleInfo.setOutputMarkupId(true)
  storeForm add articleInfo

  val preRecOnClick = (target: AjaxRequestTarget) => {
      log.debug("Show previous article store information")
      if (mainPage.buttonPanel.isStoreCalcDone) {
        var artDCPnl = getSAArtPanel
        /* To save the article if it is modified */
        if (mainPage.buttonPanel.isStoreModified && artDCPnl.getCurrentIndexArticle.getChangeType == StateChangeType.UPDATE) {
          log.debug("Save the modified store here")
          mainPage.operations.doSave4StoreLevel(target)
        }

        var prevArtEnty = artDCPnl.getPreviousArticle()
        if (prevArtEnty != null) {
          artDCPnl.launchStorePanel(target, prevArtEnty)
        }
      } else {
        mainPage.showInfo("storesAssignQtyIsChanged", target)
      }
    } //end of onClick
  def preRecACL = new AjaxCallListener {
    var btnStoreSaveMarkup = "stockassbtnpanelstoresavebtn"//mainPage.btnPanel.getStoreSaveMarkupId
    var btnStoreCalcMarkup = "stockassbtnpanelstorecalcbtn"//mainPage.btnPanel.getStoreCalcMarkupId
      val confirmMsg = mainPage.getKeyVal("doYouWantToSaveAndLeaveThePage")
    override def getPrecondition(comp: Component): CharSequence =
          " if((( document.getElementById('" + btnStoreSaveMarkup + "')!= null " +
            "&& !document.getElementById('" + btnStoreSaveMarkup + "').disabled " +
            " ) " +
            " ||( document.getElementById('" + btnStoreCalcMarkup + "')!= null " +
            "&& !document.getElementById('" + btnStoreCalcMarkup + "').disabled " +
            " )) " + "&& !confirm('" + confirmMsg + "')" +
            " ) " +
            " {return false;}"
        }
  var preRec = MSAjaxLink("prevArtStoreInfo", preRecOnClick, storeForm)(MSAjaxSettings(preRecACL))
//#W6_E  
  preRec.setOutputMarkupId(true)
  storeForm.add(preRec)

  val nextRecOnClick = (target: AjaxRequestTarget) => {
      log.debug("Show next article store information")
      if (mainPage.buttonPanel.isStoreCalcDone) {
        var artDCPnl = getSAArtPanel
        /* To save the article if it is modified */
        if (mainPage.buttonPanel.isStoreModified && (artDCPnl.getCurrentIndexArticle.getChangeType == StateChangeType.UPDATE)) {
          log.debug("Save the modified store here")
          mainPage.operations.doSave4StoreLevel(target)
        }
        var nextArtEnty = artDCPnl.getNextArticle()
        if (nextArtEnty != null) {
          artDCPnl.launchStorePanel(target, nextArtEnty)
        }
      } else {
        mainPage.showInfo("storesAssignQtyIsChanged", target)
      }
  }
  def nextRecACL = new AjaxCallListener {
    var btnStoreSaveMarkup = "stockassbtnpanelstoresavebtn"//mainPage.btnPanel.getStoreSaveMarkupId
    var btnStoreCalcMarkup = "stockassbtnpanelstorecalcbtn" //mainPage.btnPanel.getStoreCalcMarkupId
    val confirmMsg = mainPage.getKeyVal("doYouWantToSaveAndLeaveThePage")

    override def getPrecondition(comp: Component): CharSequence =
      s" if((( document.getElementById('$btnStoreSaveMarkup')!= null " +
        s"&& !document.getElementById('$btnStoreSaveMarkup').disabled ) " +
        s" ||( document.getElementById('$btnStoreCalcMarkup')!= null " +
        s"&& !document.getElementById('$btnStoreCalcMarkup').disabled " +
        s" )) && !confirm('$confirmMsg'))"+
            " {return false;}"
    }
  var nextRec = MSAjaxLink("nextArtStoreInfo", nextRecOnClick, storeForm)(MSAjaxSettings(nextRecACL))
//#W6_E  
  nextRec.setOutputMarkupId(true)
  storeForm.add(nextRec)

  /* Map which holds the components which have to switch their visibility 
   if one of the visibility toggle button is pressed. */
  var dcVisibilityMap = Map.empty[Int, List[Component]]

  /* start generating the DC tables */
  val dcTableList = new RepeatingView("dcTableList")
  storeForm add dcTableList
  dcMap.toSeq.sortBy(_._1).foreach(a => generateDCTable(a._1, a._2))
  /*This behavior is added to show the pop-up message when there is a change in data
   *  and leaving the page without saving the data */
  this add (new Behavior() {
    override def renderHead(comp: Component, response: IHeaderResponse) {
      var btnStoreSaveMarkup = mainPage.btnPanel.getStoreSaveMarkupId
      var btnStoreCalcMarkup = mainPage.btnPanel.getStoreCalcMarkupId
      val confirmMsg = mainPage.getKeyVal("doYouWantToSaveAndLeaveThePage")
      log.debug("Markup ID of btnStoreSaveMarkup : " + btnStoreSaveMarkup + " Markup ID of btnStoreCalcMarkup: " + btnStoreCalcMarkup)
      response.render(OnLoadHeaderItem.forScript("window.onbeforeunload = function(e) {" +
        " if(( document.getElementById('" + btnStoreSaveMarkup + "')!= null " +
        " && !document.getElementById('" + btnStoreSaveMarkup + "').disabled " +
        " ) " +
        " ||( document.getElementById('" + btnStoreCalcMarkup + "')!= null " +
        " && !document.getElementById('" + btnStoreCalcMarkup + "').disabled " +
        " ) " +
        " ) " +
        " { return '" + confirmMsg + "'; }; " +
        "}"))
    } //end of renderHead()
  }) //end of add 

  var index = 1

  /* Constructor ends here */

  /** To generate the each data view, per DC */
  def generateDCTable(dcNumber: Int, dataList: List[SAStoreEntity], selDCNo: Option[Int] = None) = {
    val dcNo = dcNumber
    val parent = new WebMarkupContainer(dcTableList.newChildId())
    parent.setOutputMarkupId(true)
    dcTableList.add(parent)
    val selDCEnty = getSAArtPanel.getCurrentIndexArticle.dcList.filter(_.dcNo == dcNo).head

    /* Link for the Icon which shows the collapse icon */
    val collapseLnk = new AjaxLink("collapseLnk", VarModel(dcNo)) {
      def onClick(target: AjaxRequestTarget) {
        // here we go through the list of objects where the visibility has to toggle
        var value = dcVisibilityMap(this.getModelObject())
        value.foreach(a => a.setVisible(!a.isVisible()))
        target.add(this.getParent())
      }
      
      override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
        super.updateAjaxAttributes(attributes)
        attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
      }
    } //end of collapseLnk
    collapseLnk.setOutputMarkupId(true)
    collapseLnk.setOutputMarkupPlaceholderTag(true)
    collapseLnk.setVisible(isSelectedDC(dcNumber, selDCNo))
    parent.add(collapseLnk)

    /* Link for the Icon which shows the collapse icon */
    val expandLnk = new AjaxLink("expandLnk", VarModel(dcNo)) {
      setOutputMarkupId(true)
      def onClick(target: AjaxRequestTarget) {
        // here we go through the list of objects where the visibility has to toggle
        var value = dcVisibilityMap(this.getModelObject())
        value.foreach(a => a.setVisible(!a.isVisible()))
        target.add(this.getParent())
      }
      
      override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
        super.updateAjaxAttributes(attributes)
        attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
      }
    } //end of expandLnk
    expandLnk.setOutputMarkupId(true)
    expandLnk.setOutputMarkupPlaceholderTag(true)
    expandLnk.setVisible(!isSelectedDC(dcNumber, selDCNo))
    parent.add(expandLnk)

    /* This WebMarkupContainer is necessary to be able to hide and show the whole table inclusive the 
     caption of the table */
    val wmc = new WebMarkupContainer("wmc")
    parent.add(wmc)
    wmc.setOutputMarkupId(true)
    wmc.setVisible(isSelectedDC(dcNumber, selDCNo))
    wmc.setOutputMarkupPlaceholderTag(true)

    /* To set caption of the table, Note:- caption is prepared in two palaces, in article panel and dc panel */
    var dcTitle = mainPage.getKeyVal("artInfoDC") + " " + dcNo
    if (dcTitleMap != null && dcTitleMap.get(dcNo) != None) dcTitle = dcTitleMap.get(dcNo).get.toString()
    wmc.add(new MSLabel("dcTableCaption", VarModel(dcTitle)))

    /* Now creating the store rows for a DC table
       first the Header rows */

    /* get the list of storeEntities */
    var masterList = dataList
    val _masterList = ListBuffer[SAStoreEntity]()
    _masterList.++=:(dataList)
    val headEnty = masterList.head
    
    val ufoHeaderWmc = new WebMarkupContainer("omUFOHeaderWmc")
    ufoHeaderWmc.setOutputMarkupId(true)
    ufoHeaderWmc.setVisible(RootApp.isUFOAttributesReq)
    ufoHeaderWmc.setOutputMarkupPlaceholderTag(true)
    
    val ufoHeaderWmc1 = new WebMarkupContainer("omUFOHeaderWmc1")
    ufoHeaderWmc1.setOutputMarkupId(true)
    ufoHeaderWmc1.setVisible(RootApp.isUFOAttributesReq)
    ufoHeaderWmc1.setOutputMarkupPlaceholderTag(true)

    /* Create Header List
     The Header is created by adding AJAX Links to a WebMarkupContainer
     Additionally we add the IDs of the Links to a ListMap
     This ListMap is later used during the population of the data to decide if the column shall be visible or not
     If the Header column is visible then the data column shall also be visible 
     and the other way round. */
    val supplierList = getDCBBXDList.get(dcNumber).getOrElse(ListBuffer[SAOrderEntity]()).toList

    val supSortMap = HashMap[String, Boolean]()
    headEnty.supplierList.foreach(sup => supSortMap.+=(sup.supplierNo.toString() -> true))

    val dsdSortMap = HashMap[String, Boolean]()
    headEnty.supplierList.foreach(sup => dsdSortMap.+=(sup.supplierNo.toString() -> true))

    val stockSortMap = HashMap[String, Boolean]()
    selDCEnty.stockList.foreach(stock => stockSortMap.+=(stock.orderNo -> true))

    var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();
    wmc add createIndicatingAjaxLink("sidLnk", linkMap)
    wmc add createIndicatingAjaxLink("distLnk", linkMap)
    wmc add createIndicatingAjaxLink("storeQuantityLnk", linkMap)
    wmc add createIndicatingAjaxLink("quantityGapLnk", linkMap)
    wmc add createIndicatingAjaxLink("dsdSumLnk", linkMap)
    wmc add createIndicatingAjaxLink("bbxdSumLnk", linkMap)
    wmc add createIndicatingAjaxLink("stockSumLnk", linkMap)
    wmc add createIndicatingAjaxLink("storeStockLnk", linkMap)
    ufoHeaderWmc add createIndicatingAjaxLink("salesStandardLnk", linkMap)
    ufoHeaderWmc add createIndicatingAjaxLink("storePromoLnk", linkMap)
    ufoHeaderWmc add createIndicatingAjaxLink("openOrdLnk", linkMap)
    ufoHeaderWmc1 add createIndicatingAjaxLink("openorderTodayLnk", linkMap)
    ufoHeaderWmc1 add createIndicatingAjaxLink("openordersFutureLnk", linkMap)
    wmc add createIndicatingAjaxLink("advertisementIdLnk", linkMap)
    wmc add ufoHeaderWmc;wmc add ufoHeaderWmc1

    /* To create the header link */
    def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable], supOrStockNo: String = null) = {
      /* the ascendingSort variable stores the sorting order and switches to the other value after a 
        sorting has been done. */
      var ascendingSort = true

      /* A new Link is being created with the sorting mechanism inside the onClick method */
      val result = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
        def onClick(target: AjaxRequestTarget) {
          //println(this.getParent())          
          /* Clear the existing list first */
          _masterList.clear();
          /* Define the algoritham for sorting*/
          /*if (this.getId().equals("dsdLnk")) {
            //toggleAscSort = ascendingSort
            target.appendJavaScript("$('#invLink').click();")
          }*/
          var sortingAlg = this.getId() match {
            case ("sidLnk") if ascendingSort => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.sid < a2.sid) true else false
            case ("sidLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.sid > a2.sid) true else false
            case ("distLnk") if ascendingSort => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.sid < a2.sid) true else false
            case ("distLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.sid > a2.sid) true else false
            case ("quantityGapLnk") if ascendingSort => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.quantityGap < a2.quantityGap) true else false
            case ("quantityGapLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.quantityGap > a2.quantityGap) true else false
            case ("storeQuantityLnk") if ascendingSort => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.wishQuantity < a2.wishQuantity) true else false
            case ("storeQuantityLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.wishQuantity > a2.wishQuantity) true else false
            case ("storeStockLnk") if ascendingSort => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.storeStock < a2.storeStock) true else false
            case ("storeStockLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.storeStock > a2.storeStock) true else false  
            case ("dsdSumLnk") if ascendingSort => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.sumDSDQty < a2.sumDSDQty) true else false
            case ("dsdSumLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.sumDSDQty > a2.sumDSDQty) true else false
            case ("bbxdSumLnk") if ascendingSort => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.sumSuppQty < a2.sumSuppQty) true else false
            case ("bbxdSumLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.sumSuppQty > a2.sumSuppQty) true else false
            case ("stockSumLnk") if ascendingSort => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.sumStocQty < a2.sumStocQty) true else false
            case ("stockSumLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.sumStocQty > a2.sumStocQty) true else false
            case ("salesStandardLnk") if ascendingSort => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.standardSales < a2.standardSales) true else false
            case ("salesStandardLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.standardSales > a2.standardSales) true else false
            case ("storePromoLnk") if ascendingSort => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.promoSales < a2.promoSales) true else false
            case ("storePromoLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.promoSales > a2.promoSales) true else false
            case ("openorderTodayLnk") if ascendingSort => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.openOrdersToday < a2.openOrdersToday) true else false
            case ("openorderTodayLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.openOrdersToday > a2.openOrdersToday) true else false
            case ("openordersFutureLnk") if ascendingSort => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.openOrdersFuture < a2.openOrdersFuture) true else false
            case ("openordersFutureLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => if (a1.openOrdersFuture > a2.openOrdersFuture) true else false
            case ("advertisementIdLnk") if ascendingSort => (a1: SAStoreEntity, a2: SAStoreEntity) => {
              if (isInPromotion(storePromoList, a1)) true else !isInPromotion(storePromoList, a2)
            }
            case ("advertisementIdLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => {
              if (isInPromotion(storePromoList, a1)) false else isInPromotion(storePromoList, a2)
            }

            case ("supNoLnk") if (supSortMap.get(supOrStockNo).get) => (a1: SAStoreEntity, a2: SAStoreEntity) => {
              if (supOrStockNo != null) {
                val a1Qty = a1.supplierList.filter(_.supplierNo == supOrStockNo.toInt).head.orderQuantity
                val a2Qty = a2.supplierList.filter(_.supplierNo == supOrStockNo.toInt).head.orderQuantity
                if (a1Qty < a2Qty) true else false
              } else false
            }
            case ("supNoLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => {
              if (supOrStockNo != null) {
                val a1Qty = a1.supplierList.filter(_.supplierNo == supOrStockNo.toInt).head.orderQuantity
                val a2Qty = a2.supplierList.filter(_.supplierNo == supOrStockNo.toInt).head.orderQuantity
                if (a1Qty > a2Qty) true else false
              } else false
            }
            case ("dsdLnk") if (dsdSortMap.get(supOrStockNo).get) => (a1: SAStoreEntity, a2: SAStoreEntity) => {
              if (supOrStockNo != null) {
                val a1Qty = a1.supplierList.filter(_.supplierNo == supOrStockNo.toInt).head.orderQuantity
                val a2Qty = a2.supplierList.filter(_.supplierNo == supOrStockNo.toInt).head.orderQuantity
                if (a1Qty < a2Qty) true else false
              } else false
            }
            case ("dsdLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => {
              if (supOrStockNo != null) {
                val a1Qty = a1.supplierList.filter(_.supplierNo == supOrStockNo.toInt).head.orderQuantity
                val a2Qty = a2.supplierList.filter(_.supplierNo == supOrStockNo.toInt).head.orderQuantity
                if (a1Qty > a2Qty) true else false
              } else false
            }
            case ("stockLnk") if (stockSortMap.get(supOrStockNo).get) => (a1: SAStoreEntity, a2: SAStoreEntity) => {
              if (supOrStockNo != null) {
                val a1Qty = a1.stockList.filter(_.orderNo.equals(supOrStockNo)).head.orderQuantity
                val a2Qty = a2.stockList.filter(_.orderNo.equals(supOrStockNo)).head.orderQuantity
                if (a1Qty < a2Qty) true else false
              } else false
            }
            case ("stockLnk") => (a1: SAStoreEntity, a2: SAStoreEntity) => {
              if (supOrStockNo != null) {
                val a1Qty = a1.stockList.filter(_.orderNo.equals(supOrStockNo)).head.orderQuantity
                val a2Qty = a2.stockList.filter(_.orderNo.equals(supOrStockNo)).head.orderQuantity
                if (a1Qty > a2Qty) true else false
              } else false
            }

            case _ => (a1: SAStoreEntity, a2: SAStoreEntity) => true
          }

          /* switch sorting order so that next time sorting will be done the other way round */
          ascendingSort = !ascendingSort
          /** separate quantity sort**/
          def quantitySortAndFilter(predicate:SAStoreEntity=>Boolean){
             _masterList.appendAll(masterList.filter(predicate).sortWith(sortingAlg))
             _masterList.appendAll(masterList.filterNot(predicate))              
            }
        
        this.getId() match {
          case ("storeStockLnk")=>quantitySortAndFilter(_.storeStock!=0)
          case("stockLnk") if (supOrStockNo != null)=>quantitySortAndFilter(_.stockList.filter(_.orderNo.equals(supOrStockNo)).head.orderQuantity!=0)
          case ("storeQuantityLnk") =>quantitySortAndFilter(_.wishQuantity!=0)
          case ("supNoLnk") if (supOrStockNo != null) =>quantitySortAndFilter(_.supplierList.filter(_.supplierNo == supOrStockNo.toInt).head.orderQuantity!=0)          
          case _=>_masterList.appendAll(masterList.sortWith(sortingAlg))  
        }
          
          
          
          if (supOrStockNo != null) {
            if (this.getId().equals("dsdLnk"))
              dsdSortMap(supOrStockNo) = if (dsdSortMap.get(supOrStockNo).get) false else true
            else if (this.getId().equals("supNoLnk"))
              supSortMap(supOrStockNo) = if (supSortMap.get(supOrStockNo).get) false else true
            else if (this.getId().equals("stockLnk"))
              stockSortMap(supOrStockNo) = if (stockSortMap.get(supOrStockNo).get) false else true
          }

          /* now add/replace the dataview anew and by doing this the newly created sorted list will be taken.  
	          //wmc.addOrReplace(storeList) */
          /* Tell the AJAX request target to render the container anew */
          target.add(wmc)
          target.appendJavaScript("$('input[tabindex=1]').select();")
        } //end of onClick
      } //end of MSIndicatingAjaxLink

      //to set user preferred column in panel
      mainPage.rootSession.setUserPreferedColInPanel(result,id, this)
      result.setOutputMarkupId(true)

      linkMap += (id -> result)
      result
    } //end of createIndicatingAjaxLink

    var actualCBMSCS = (MSCompSettings(() => linkMap.get("distLnk").get.isVisible(), () => !mainPage.isHistoryData))
    var isAllFixedChecked = false
    val fixedCheckAll = MSAjaxCheckBox("checkAllFixed", VarModel(isAllFixedChecked,
      (bool: Boolean) => {
        isAllFixedChecked = bool
        _masterList.foreach(ele => {
          ele.fixed_=(isAllFixedChecked)
        })
      }),
      (target: AjaxRequestTarget) => {
        log.debug("checkAllFixed" + isAllFixedChecked)
        _masterList.foreach(ele => {
          ele.fixed_=(isAllFixedChecked)
        })
        mainPage.buttonPanel.setStoreSaveBtnStatus(true, target)
        target add wmc
      })(actualCBMSCS)
    wmc.add(fixedCheckAll)

    val dsdhrv = new ListView("dsdhrv", headEnty.supplierList.sortBy(_.supplierNo)) {
      def populateItem(item: ListItem[SAOrderEntity]) {
        val enty = item.getModelObject()
        item.add(createIndicatingAjaxLink("dsdLnk", linkMap, enty.supplierNo.toString))
        val dsdSupNoWmc = MSWebMarkupContainer("dsdSupNoWmc", enty.supplierName)
        dsdSupNoWmc.setOutputMarkupId(true)
        dsdSupNoWmc.setOutputMarkupPlaceholderTag(true)
        dsdSupNoWmc.add(MSRichGenTextField("dsdSupTxt", VarModel(enty.supplierNo)))

        /*val dummyLink = new MSAjaxLink("dummyLink") {
          def onClick(target: AjaxRequestTarget) {
            toggleAscSort = !toggleAscSort
            val sortedList = ListBuffer.empty[SAStoreEntity].++=(if (toggleAscSort) _masterList.sortWith((a, b) => a.supplierList.filter(sup => sup.supplierNo == enty.supplierNo).head.orderQuantity < b.supplierList.filter(sup => sup.supplierNo == enty.supplierNo).head.orderQuantity)
            else _masterList.sortWith((a, b) => a.supplierList.filter(sup => sup.supplierNo == enty.supplierNo).head.orderQuantity > b.supplierList.filter(sup => sup.supplierNo == enty.supplierNo).head.orderQuantity))
            _masterList.clear
            _masterList.appendAll(sortedList)
            target.add(wmc)
          }

          def onError(target: AjaxRequestTarget) {
            log.error("error on call PUAR")
          }
        }
        dummyLink.setOutputMarkupId(true)
        //dummyLink.setVisible(false)

        val dummyDsdSupNo = MSLabel("dummyDsdSupNo", VarModel(enty.supplierNo.toString))
        dummyLink.add(dummyDsdSupNo)
        item.add(dummyLink)*/

        item.add(dsdSupNoWmc)
        item.add(MSAjaxCheckBox("headcheck", VarModel(enty.isAllDSDSelected,
          (bool: Boolean) => {
            enty.isAllDSDSelected_=(bool);
            _masterList.foreach(ele => {
              ele.supplierList.filter(_.supplierNo == enty.supplierNo).head.isDSDSelected_=(enty.isAllDSDSelected)
            })
          }),
          (target: AjaxRequestTarget) => {
            log.debug("headcheck" + enty.isAllDSDSelected)
            _masterList.foreach(ele => {
              ele.supplierList.filter(supEle => (supEle.supplierNo == enty.supplierNo && !supEle.isDSDSelected && enty.isAllDSDSelected)).foreach(_.isDSDSelected_=(enty.isAllDSDSelected))
            })
            target add wmc
          }))
        item.setVisible(linkMap.get("dsdSumLnk").get.isVisible)
      }
    }
    wmc.add(dsdhrv)

    val suphrv = new ListView("suphrv", headEnty.supplierList.sortBy(_.supplierNo)) {
      def populateItem(item: ListItem[SAOrderEntity]) {
        val enty = item.getModelObject()
        item.add(createIndicatingAjaxLink("supNoLnk", linkMap, enty.supplierNo.toString))
        val bbxdSupNoWmc = MSWebMarkupContainer("bbxdSupNoWmc", enty.supplierName)
        bbxdSupNoWmc.setOutputMarkupId(true)
        bbxdSupNoWmc.setOutputMarkupPlaceholderTag(true)
        bbxdSupNoWmc.add(MSRichGenTextField("supTxt", VarModel(enty.supplierNo)))
        item.add(bbxdSupNoWmc)
        val selDCEnty = getSAArtPanel.getCurrentIndexArticle.dcList.filter(_.dcNo == dcNo).head
        val selSuppEnty = selDCEnty.supplierList.filter(_.supplierNo == enty.supplierNo).head
        item.add(new MSLabel("bbxdStoreQtySum", VarModel(mainPage.decimalFormat.format(selSuppEnty.orderQuantity).toString())))
        item.setVisible(linkMap.get("bbxdSumLnk").get.isVisible)
      }
    }
    wmc.add(suphrv)

    val stockhrv = new ListView("stockhrv", selDCEnty.stockList.sortBy(_.orderNo)) {
      def populateItem(item: ListItem[SAOrderEntity]) {
        val enty = item.getModelObject()
        item.add(createIndicatingAjaxLink("stockLnk", linkMap, enty.orderNo))
        item.add(MSRichGenTextField("stOrdNrTxt", VarModel(enty.orderNo)))
        val selStockEnty = selDCEnty.stockList.filter(_.orderNo == enty.orderNo).head
        item.add(new MSLabel("stockQtySum", VarModel(mainPage.decimalFormat.format(selStockEnty.orderQuantity).toString())))
        item.add(new MSLabel("stockRemQty", VarModel(mainPage.decimalFormat.format(selStockEnty.tempRemainingQuantity).toString())))
        item.setVisible(linkMap.get("stockSumLnk").get.isVisible)
      }
    }
    wmc.add(stockhrv)
   if(mainPage.getSelFilterEntity.assortType ==RootAppConstants.BBXDDSD){
      wmc.add(new MSLabel("tDSDSum", VarModel(mainPage.getKeyVal("lbSigma") + " " + mainPage.decimalFormat.format((selDCEnty.stores.foldLeft(0f)(_ + _.sumDSDQty)) + (selDCEnty.stores.foldLeft(0f)(_ + _.sumSuppQty))))).setVisible(linkMap.get("dsdSumLnk").get.isVisible))
      wmc.add(new MSLabel("tbbxdSum", VarModel(mainPage.getKeyVal("lbSigma") + " " + 0.0)).setVisible(linkMap.get("bbxdSumLnk").get.isVisible))
   }else{
    wmc.add(new MSLabel("tDSDSum", VarModel(mainPage.getKeyVal("lbSigma") + " " + mainPage.decimalFormat.format(selDCEnty.stores.foldLeft(0f)(_ + _.sumDSDQty)))).setVisible(linkMap.get("dsdSumLnk").get.isVisible))
    wmc.add(new MSLabel("tbbxdSum", VarModel(mainPage.getKeyVal("lbSigma") + " " + mainPage.decimalFormat.format(selDCEnty.stores.foldLeft(0f)(_ + _.sumSuppQty)))).setVisible(linkMap.get("bbxdSumLnk").get.isVisible))
   }
     wmc.add(new MSLabel("tstockSum", VarModel(mainPage.getKeyVal("lbSigma") + " " + mainPage.decimalFormat.format(selDCEnty.stores.foldLeft(0f)(_ + _.sumStocQty)))).setVisible(linkMap.get("stockSumLnk").get.isVisible))
    /*Check weather all stores have same stock orders same as DC, if not add those missing orders to stores. */
    checkStockOrders4Store(selDCEnty, _masterList)
    /* now the data rows */
    var storeList = createDataView(dcNo, new ListDataProvider[SAStoreEntity](_masterList), linkMap)
    // add the dataView to the HTML container
    wmc.add(storeList)
    val allStock = selDCEnty.stores.flatMap(_.stockList)
    selDCEnty.stkOrdMap_=(HashMap(allStock.groupBy(_.orderNo).toSeq: _*))
    
    storeList.setOutputMarkupId(true)
    storeList.setOutputMarkupPlaceholderTag(true)
    /*User wanted to have 300 stores to be shown in a single page*/
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
    storeList.setItemsPerPage(pageSize)
    
    val footer = MSWebMarkupContainer("pagerColumns")
    footer.add(new AttributeModifier("colspan",VarModel((12 + (headEnty.supplierList.size * 2) + selDCEnty.stockList.size + 1).toString)))
    wmc.add(footer)

    /* Adding the paging navigator */
    footer.add(new MSPagingNavigatorWithSizeControl("pager", storeList, linkMap.values.toList, false,
      (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
      (c: AjaxLink[String]) => c.isVisible(),
      (c: AjaxLink[String], s: Boolean) => 
         {
    /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time. */ 
      mainPage.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
      c.setVisible(s)
    },this.getClass.getSimpleName) {
        
      override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
        super.onAjaxEvent(target)
        index = 1
        //target.appendJavaScript("$('input.inputdefault:first ').select();")
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onAjaxEvent 
    })

    /* Add all components in a list where the visibility shall be toggled 
       Add the List to a map. The key is the DC Number */
    var itemList = List(collapseLnk, expandLnk, wmc)
    dcVisibilityMap += (dcNo -> itemList)
  } //end of generateDCTable 

  /** To set the DC data, to create the repeatable view */
  def setDCData(dcMap: HashMap[Int, List[SAStoreEntity]],
    dcTitleMap: Map[Int, String], dcNumber: Option[Int] = None, isFromArticle: Boolean = true) = {
    this.isFromArticle = isFromArticle
    // first remove all DC tables 
    dcTableList.removeAll()
    this.dcTitleMap.putAll(dcTitleMap)
    // now generate the DC tables anew with the data of the map
    dcMap.toSeq.sortBy(_._1).foreach(a => generateDCTable(a._1, a._2.sortBy(_.sid), dcNumber))
  }

  /** To create a store data view for each each DC */
  def createDataView(dcID: Int, ldp: ListDataProvider[SAStoreEntity], linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]): DataView[SAStoreEntity] = {
    var dcStoreDataView = new DataView[SAStoreEntity]("storeList", ldp) {
      val serialVersionUID = 1L
      @Override
      def populateItem(item: Item[SAStoreEntity]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record 
         and all its detail records e.g. even/odd color scheme */
        val wmc2 = new RowWMC("wmc2", item)
        item add wmc2
        add(new setTabFocusOnLoad())
        val stEnty = item.getModelObject()
        val sidWmc = MSWebMarkupContainer("sidWmc", stEnty.storeName)
        val noOfTxtBoxes = stEnty.supplierList.size + stEnty.stockList.size

        if (index == pageSize * noOfTxtBoxes + 1 || getItemsPerPage() != pageSize) index = 1
        pageSize = getItemsPerPage().toInt

        sidWmc.setOutputMarkupId(true)
        sidWmc.setOutputMarkupPlaceholderTag(true)
 
        var pmVal = true
        pmVal = isInPromotion(storePromoList, stEnty)
        val stId = MSAjaxLink("stIDLnk",
          (target: AjaxRequestTarget) => {
            openModal(pmVal, modalPromoPanel, target, mainPage.saArtList.getCurrentIndexArticle,
                stEnty, getSession().asInstanceOf[RootSession].dateFormat.parse(mainPage.pageParameters.get("ddsid").toString))
          }
        )
        wmc2.add(stId.add(getMSLabel("sid", VarModel(stEnty.sid) , stEnty, mainPage.selFLEnty.isSplitAllowed)))
        
        //sidWmc.add(new MSLabel("sid", VarModel(stEnty.sid)).setVisible(linkMap.get("sidLnk").get.isVisible))
//        val stId   = getMSLabel("sid", VarModel(stEnty.sid) , stEnty, mainPage.selFLEnty.isSplitAllowed)
        sidWmc.add(stId.setVisible(linkMap.get("sidLnk").get.isVisible))
        wmc2 add sidWmc
        var actualCBMSCS = (MSCompSettings(() => linkMap.get("distLnk").get.isVisible(), () => !mainPage.isHistoryData))
        wmc2.add(getAjaxCheckBox("dist", VarModel(stEnty.fixed, stEnty.fixed_=), actualCBMSCS))
        wmc2.add(new MSLabel("strQty", VarModel(mainPage.decimalFormat.format(stEnty.soll_menge_1))).setVisible(linkMap.get("storeQuantityLnk").get.isVisible))
        
        wmc2.add(getMSFloatLabel("storeStock", VarModel(stEnty.storeStock), 2).setVisible(linkMap.get("storeStockLnk").get.isVisible))
        
        wmc2.add(new MSLabel("qtyGap", VarModel(mainPage.decimalFormat.format(stEnty.quantityGap))).setVisible(linkMap.get("quantityGapLnk").get.isVisible))
        wmc2.add(new TrafficLight("taffLight", mainPage.getSignalCode(stEnty.quantityGap >= 0f)).setVisible(linkMap.get("quantityGapLnk").get.isVisible))

        val dsdrv = new ListView("dsdrv", stEnty.supplierList.sortBy(_.supplierNo)) {
          def populateItem(item: ListItem[SAOrderEntity]) {
            val supEnty = item.getModelObject()
            val isEditable = (!mainPage.isHistoryData && !(supEnty.ordStatus.equals(RootAppConstants.STATUS_ORDERED) || supEnty.ordStatus.equals(RootAppConstants.STATUS_EXP)))
            var dsdMSCSettings = (MSCompSettings(() => linkMap.get("dsdSumLnk").get.isVisible(), () => isEditable))
            item.add(getAjaxCheckBox("dsdChk", VarModel(supEnty.isDSDSelected, supEnty.isDSDSelected_=), dsdMSCSettings))
            
            item.add(new MSLabel("dsdQty", VarModel(mainPage.decimalFormat.format(supEnty.orderQuantity))).setVisible(linkMap.get("dsdSumLnk").get.isVisible))
            item.setVisible(linkMap.get("dsdSumLnk").get.isVisible)
          }
        }
        wmc2.add(dsdrv)

        val suprv = new ListView("suprv", stEnty.supplierList.sortBy(_.supplierNo)) {
          def populateItem(item: ListItem[SAOrderEntity]) {
            val supEnty = item.getModelObject()
            val isTxtEnable = (!mainPage.isHistoryData && !(supEnty.ordStatus.equals(RootAppConstants.STATUS_ORDERED) || supEnty.ordStatus.equals(RootAppConstants.STATUS_EXP)))
            var suppMSCSettings = (MSCompSettings(() => linkMap.get("bbxdSumLnk").get.isVisible(), () => isTxtEnable))
            //need to check
            val txtField = textBox[Float]("supTxt", VarModel(supEnty.orderQuantity, supEnty.orderQuantity_=),  suppMSCSettings, dcID: Int, supEnty, index,noOfTxtBoxes)
            item.add(txtField._1)
            index = txtField._2
            item.setVisible(linkMap.get("bbxdSumLnk").get.isVisible)
          }
        }
        wmc2.add(suprv)

        val stockrv = new ListView("stockrv", stEnty.stockList.sortBy(_.orderNo)) {
          def populateItem(item: ListItem[SAOrderEntity]) {
            val stockEnty = item.getModelObject()
            var stockMSCSettings = (MSCompSettings(() => linkMap.get("stockSumLnk").get.isVisible(), () => !mainPage.isHistoryData))
            //need to check
            val txtField = textBox[Float]("stockTxt", VarModel(stockEnty.orderQuantity, stockEnty.orderQuantity_=), stockMSCSettings, dcID: Int, stockEnty, index,noOfTxtBoxes)
            item.add(txtField._1)
            index = txtField._2
            item.setVisible(linkMap.get("stockSumLnk").get.isVisible)
          }
        }
        wmc2.add(stockrv)
        if(mainPage.getSelFilterEntity.assortType ==RootAppConstants.BBXDDSD){
        wmc2.add(new MSLabel("dsdSum", VarModel((mainPage.decimalFormat.format(stEnty.sumDSDQty + stEnty.sumSuppQty)))).setVisible(linkMap.get("dsdSumLnk").get.isVisible))
        wmc2.add(new MSLabel("bbxdSum", VarModel(mainPage.decimalFormat.format(0.0))).setVisible(linkMap.get("bbxdSumLnk").get.isVisible))
        }else{
        wmc2.add(new MSLabel("dsdSum", VarModel(mainPage.decimalFormat.format(stEnty.sumDSDQty))).setVisible(linkMap.get("dsdSumLnk").get.isVisible))
        wmc2.add(new MSLabel("bbxdSum", VarModel(mainPage.decimalFormat.format(stEnty.sumSuppQty))).setVisible(linkMap.get("bbxdSumLnk").get.isVisible))
        }
        wmc2.add(new MSLabel("stockSum", VarModel(mainPage.decimalFormat.format(stEnty.sumStocQty))).setVisible(linkMap.get("stockSumLnk").get.isVisible))
        val omUFOWmc = new WebMarkupContainer("omUFOWmc")
        omUFOWmc.setOutputMarkupId(true)
        omUFOWmc.setVisible(RootApp.isUFOAttributesReq)
        omUFOWmc.add(new MSLabel("salesStandard", VarModel(mainPage.decimalFormat.format(stEnty.standardSales))).setVisible(linkMap.get("salesStandardLnk").get.isVisible))
         omUFOWmc.add(new MSLabel("storepromo", VarModel(mainPage.decimalFormat.format(stEnty.promoSales))).setVisible(linkMap.get("storePromoLnk").get.isVisible))
        omUFOWmc.add(new MSLabel("storetoday", VarModel(mainPage.decimalFormat.format(stEnty.openOrdersToday))).setVisible(linkMap.get("openorderTodayLnk").get.isVisible))
        omUFOWmc.add(new MSLabel("storefuture", VarModel(mainPage.decimalFormat.format(stEnty.openOrdersFuture))).setVisible(linkMap.get("openordersFutureLnk").get.isVisible))
        wmc2 add omUFOWmc     
                
        val pmCheck = new MSCheckBox("advertisementId", VarModel(pmVal)).setVisible(linkMap.get("advertisementIdLnk").get.isVisible)
        pmCheck.setEnabled(false)
        wmc2.add(pmCheck)
        
        wmc2.add(new AttributeAppender("onmouseenter", """$(this).addClass("highlight");"""))
        wmc2.add(new AttributeAppender("onmouseleave", """$(this).removeClass("highlight");"""))
        wmc2.add(new AttributeAppender("onclick", "selectRow(this);"))

        item add wmc2
      } //end of populateItem
    } //end of DataView

    dcStoreDataView
  } //end of createDataView
  
  def getMSFloatLabel(wid: String, model: IModel[Float], decPoints: Int): MSFloatLabel = MSFloatLabel(wid, model, decPoints)

  /** This method creates an ajax enabled input field */
  def textBox[T](markupid: String, model: IModel[Float], settings: MSCompSettings, dcID: Int, ordEnty: SAOrderEntity, index: Int,noOfTxtBoxes:Int): (MSRichFloatTextField,Int) = {
    val textField = MSRichFloatTextField(markupid, model)(settings)
    val selArt = getSAArtPanel.getCurrentIndexArticle

    if (markupid.equals("supTxt") || markupid.equals("stockTxt"))
      textField.add(new AttributeModifier("tabindex", (index) + ""))

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {

        if ((markupid.equals("supTxt") || markupid.equals("stockTxt")) && ordEnty.orderQuantity > 0) {
          val roundVal = setSupOrdQty(selArt.dcList.filter(_.dcNo == dcID).head, ordEnty); ordEnty.orderQuantity_=(roundVal)
        }

        /* To set the save button enable status */
        mainPage.buttonPanel.setStoreSaveBtnStatus(true, target)
        /* To set the calculation button status */
        mainPage.buttonPanel.setCalcBtnStatus(true, target)
        mainPage.buttonPanel.setSendToDSDBtnStatus(true, target)

        target.add(textField);

      } //end of onUpdate
    })
    /* textField.add(new AjaxFormComponentUpdatingBehavior("onblur") {
      def onUpdate(target: AjaxRequestTarget) {
        if (getDoCallNextButton()) {
          doCallNextButton = false
          target.appendJavaScript("$('input[name=next]').click();")
        }
      } //end of onUpdate
    })
*/
    if (index == pageSize * noOfTxtBoxes) {

      val javaScript =
        " if(event.keyCode == 9){ " +
          abstrBehave.getCallbackScript() +
          " } "

      textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
    }

    //QC41922: Row selection and highlighting on Tabbing through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }" 
    textField.add(new AttributeModifier("onfocus", VarModel(js))) 
    
    (textField, index + 1)
  } //end of textBox

  def setSupOrdQty(dcEnty: SADCEntity, enty: SAOrderEntity) = {
    log.info("Order Quantity Entered before Moq Roundup is " + enty.orderQuantity)
    log.info(" DC MOQ: " + dcEnty.dcMoq + "and Order factor is :" + dcEnty.dcOrderFactor)
    val roundVal = if(dcEnty.dcOrderFactor)UFMUtils.getRounded2MOQNew(enty.orderQuantity, dcEnty.dcMoq, dcEnty.dcOrderFactor) 
    else if(!dcEnty.dcOrderFactor && enty.orderQuantity<= dcEnty.dcMoq) dcEnty.dcMoq else enty.orderQuantity
    log.info("Order Quantity after Moq Roundup is " + roundVal)
    roundVal
  }
  
  
  
  
	def setArticlesStoresStock(selectedArtEntry: SAArticleEntity) = {
	  var results = mmsStoreService.getStoreStocksForArticle(selectedArtEntry.artNr, selectedArtEntry.varNr, selectedArtEntry.gebiNr)
	  
	   selectedArtEntry.dcList.foreach(artDC => {
	    	artDC.stores.foreach(artDCStore => {
	    	  if(results.contains(artDCStore.storeHierLfd))
	    		  artDCStore.storeStock_=(results(artDCStore.storeHierLfd))
	    	})
	    })
	}

  /**
   * To know whether the selected dc and the current dc is same
   * if selDCNo == None we treated as a selected DC because we need to show it expanded mode
   */
  def isSelectedDC(dcNo: Int, selDCNo: Option[Int]): Boolean = {
    var result: Boolean = false
    if (selDCNo == None) result = true
    else if (selDCNo != None && dcNo == selDCNo.getOrElse(0)) result = true
    result
  } //end of selected DC check.

  /**
   * To get the StockAssignmentArtList panel.
   */
  def getSAArtPanel() = mainPage.artDcBlock.get("saArtPanel").asInstanceOf[SAArtPanel]

  /**
   * To create the AjaxCheckBox component.
   */
  def getAjaxCheckBox[Boolean](wid: String, model: IModel[java.lang.Boolean], settings: MSCompSettings): AjaxCheckBox = {
    val cbAjax: AjaxCheckBox = MSAjaxCheckBox(wid, model, ajaxCBFunct)(settings)

    cbAjax.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        target.add(cbAjax)
        if (wid.equals("dist")) mainPage.buttonPanel.setStoreSaveBtnStatus(true, target)
      } //end of onUpdate
    })

    cbAjax.add(new AttributeAppender("onclick", "this.parentNode.parentNode.click();"))
    
    cbAjax
  } //end of getAjaxCheckBox

  def getSelectedFilterEntity() = {
    mainPage.getSelFilterEntity()
  }
 /*Check weather all stores have same stock orders same as DC, if not add those missing orders to stores. */
  def checkStockOrders4Store(selDCEnty: SADCEntity, storeEntites: ListBuffer[SAStoreEntity]) {
    selDCEnty.stockList.foreach(stockEnty => {
      storeEntites.foreach(storeEnty =>{
      val stockOption = storeEnty.stockList.filter(_.orderNo == stockEnty.orderNo).headOption
      stockOption match {
        case Some(x) =>
        case _ => {
          val newStockEnty = SAOrderEntity()
          newStockEnty._orderNo_=(stockEnty.orderNo)
          newStockEnty._orderQuantity_=(0f)
          newStockEnty.tid_=(storeEnty.tid)
          newStockEnty.tid_lief_=(stockEnty.tid_lief)
          newStockEnty.orderType_=(stockEnty.orderType)
          newStockEnty.levelMode_=(RootAppConstants.STORE)
          newStockEnty.dbStockQuantity_=(0f)
          newStockEnty.setChangeType(StateChangeType.ADD)
          storeEnty.stockList.+=(newStockEnty)
          storeEnty.setChangeType(StateChangeType.UPDATE)
          stockEnty.setChangeType(StateChangeType.UPDATE)
        }
      }
      })

    })

  }
  
  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: SAStoreEntity, isSplitAllowed:Boolean): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = {
        super.onConfigure()
        this.add(getAttributeModifier(entity, isSplitAllowed))
      }
    }
    msLbl
  } //getMSLabel
  
  /**
   * To get the required AttributeModifier for a given OMXDArticleEntity
   */
  def getAttributeModifier(entity: SAStoreEntity, isSplitAllowed:Boolean): AttributeModifier = {
    var result: AttributeModifier = null
    result = (entity.isIslandStore && isSplitAllowed) match {
      case true => UFMUtils.getBlueBoldAttModifier()
      case _    => UFMUtils.getDefaultAttModifier()
    } //end of change type check.

    result
  }//end of getAttributeModifier

    def openModal(pmInfo: Boolean, component: Component, target: AjaxRequestTarget, saArticleEntity: SAArticleEntity, saStoreEntity: SAStoreEntity, delDay: Date) {
    target.focusComponent(component)
    /*
     * The Reason for:
     * 		target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modalPromoPanel.loadSAArticleInfo(pmInfo, saArticleEntity, saStoreEntity, delDay: Date)
    modalPromoDia.show(target)
  }
  
}//end of StockAssignStorePanel