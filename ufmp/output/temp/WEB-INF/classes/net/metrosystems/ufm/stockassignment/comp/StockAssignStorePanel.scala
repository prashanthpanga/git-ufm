package net.metrosystems.ufm.stockassignment.comp

import java.lang.Override
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.{ bufferAsJavaList, mapAsJavaMap, mutableMapAsJavaMap }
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
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import net.metrosystems.ufm.stockassignment.entity.{ StockAssignArticleEntity, StockAssignStoreEntity}
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.label.MSFloatLabel
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.attributes.AjaxCallListener
import net.metrosystems.base.web.component.util.MSAjaxSettings
import org.apache.wicket.markup.head.OnLoadHeaderItem
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.ufm.stockassignment.entity.StockAssignmentArticleGlue
import net.metrosystems.ufm.mms.service.MMSStoreService
import org.apache.wicket.spring.injection.annot.SpringBean
import net.metrosystems.ufm.stockassignment.entity.StockAssignStoreEntity
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.util.UFMLogger
import StockAssignStorePanel.log
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import org.apache.wicket.behavior.AttributeAppender
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.stockassignment.entity.StockAssignDCEntity

object StockAssignStorePanel {
	val log = UFMLogger.namedLog(classOf[StockAssignStorePanel].getCanonicalName())	
}

class StockAssignStorePanel(id: String, dcMap: Map[Int, List[StockAssignStoreEntity]], mainPage: StockAssignmentScreen) extends Panel(id) {

  @SpringBean
  var mmsStoreService: MMSStoreService = _

  var doCallNextButton = false
  def getDoCallNextButton() = doCallNextButton
  var storePromoList  = ListBuffer[Int]()

  val modalPromoDia = new MSModalWindow("modalPromoDia")
  val modalPromoPanel = new StockAssignStorePromoPanel(modalPromoDia.getContentId, modalPromoDia)
  modalPromoDia.setContent(modalPromoPanel)
  
  val ajaxCBFunct = (target: AjaxRequestTarget) => { }//do nothing
  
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
      doCallNextButton = true;
    }
  }
  this add (abstrBehave)

  /* A form of this page */
  val storeForm = new Form("storeForm")
  var isFromArticle: Boolean = true
  /* Set the article title info, by fetching from asartlist panel, dynamically */
  val articleInfo = new MSLabel("articleInfo", VarModel(mainPage.stockAssignArtList.storeArtTile))

  /*global Index*/
  var globalindex: Int = 0

  /* Images used for showing the QT GAP */
  val redCircleResource = new ContextRelativeResource("img/icons/red-circle.png")
  val greenCircleResource = new ContextRelativeResource("img/icons/green-circle.png")

  var redCircle = new Image("circle_icon", redCircleResource)
  var greenCircle = new Image("circle_icon", greenCircleResource)
  var dcTitleMap = new HashMap[Int, String]()

  /*Variable for getting the
	 * size of pages for the page
	 * switching issue when tabbing through
	 */
  var pageSize = 300

  /* Constructor starts here */
  this add storeForm
  articleInfo.setOutputMarkupId(true)
  storeForm add articleInfo

  /* Previous button, to get the related store info and show it to the user */
//#W6S  
//  var preRec = new MSAjaxLink("prevArtStoreInfo") {
//    def onClick(target: AjaxRequestTarget) {
//      log.debug("Show previous article store information")
//
//      if (mainPage.isStoreCalcDone) {
//        var artDCPnl = getStockAssignmentArtListPanel
//        /* To save the article if it is modified */
//        if (mainPage.isStoreModified && artDCPnl.getCurrentIndexArticle.isArtleUpdated()) {
//          log.debug("Save the modified store here")
//          mainPage.btnPanel.setStoreSaveBtnStatus(!mainPage.doSaveStore(target), target)
//        }
//
//        var prevArtEnty = artDCPnl.getPreviousArticle()
//        if (prevArtEnty != null) {
//          artDCPnl.launchStorePanel(target, prevArtEnty)
//        }
//      } else {
//        mainPage.showInfo("storesAssignQtyIsChanged", target)
//      }
//    } //end of onClick
//    def onError(target: AjaxRequestTarget) {}
//
//    /* This behavior is added to show the pop-up warning message when there is a change in data
//    *  and moving to the previous record with page navigator left arrow
//    */
//    override protected def getAjaxCallDecorator = {
//      var btnStoreSaveMarkup = mainPage.btnPanel.getStoreSaveMarkupId
//      var btnStoreCalcMarkup = mainPage.btnPanel.getStoreCalcMarkupId
//      val confirmMsg = mainPage.getKeyVal("doYouWantToSaveAndLeaveThePage")
//      val res = new AjaxCallDecorator() {
//        override def decorateScript(c: Component, script: CharSequence): CharSequence = {
//          " if((( document.getElementById('" + btnStoreSaveMarkup + "')!= null " +
//            "&& !document.getElementById('" + btnStoreSaveMarkup + "').disabled " +
//            " ) " +
//            " ||( document.getElementById('" + btnStoreCalcMarkup + "')!= null " +
//            "&& !document.getElementById('" + btnStoreCalcMarkup + "').disabled " +
//            " )) " + "&& !confirm('" + confirmMsg + "')" +
//            " ) " +
//            " {return false;}" +
//            "else {$.blockUI({message: '<h1>&nbsp;&nbsp;<img src=\"../../.././img/throbber-slow.gif\" />&nbsp;&nbsp;&nbsp;</h1>'});}" + script
//        }
//        override def decorateOnSuccessScript(comp: Component, script: CharSequence): CharSequence = { "$.unblockUI();" + script }
//        override def decorateOnFailureScript(comp: Component, script: CharSequence): CharSequence = { "$.unblockUI();" + script }
//      } //end of AjaxCallDecorator
//      res
//    } // end of getAjaxCallDecorator    
//
//  } //end of preRec
  
  /* Previous button, to get the related store info and show it to the user */
  val preRecOnClick = (target: AjaxRequestTarget) => {
      log.debug("Show previous article store information")
      if (mainPage.isStoreCalcDone) {
        var artDCPnl = getStockAssignmentArtListPanel
        /* To save the article if it is modified */
        if (mainPage.isStoreModified && artDCPnl.getCurrentIndexArticle.isArtleUpdated()) {
          log.debug("Save the modified store here")
          mainPage.btnPanel.setStoreSaveBtnStatus(!mainPage.doSaveStore(target), target)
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
  preRec.setOutputMarkupId(true)
//#W6E  
  storeForm.add(preRec)

  /* Next button, to get the related store info and show it to the user */
  //#W6S  
  //  var nextRec = new MSAjaxLink("nextArtStoreInfo") {
  //    def onClick(target: AjaxRequestTarget) {
  //      log.debug("Show next article store information")
  //
  //      if (mainPage.isStoreCalcDone) {
  //        var artDCPnl = getStockAssignmentArtListPanel
  //
  //        /* To save the article if it is modified */
  //        if (mainPage.isStoreModified && artDCPnl.getCurrentIndexArticle.isArtleUpdated()) {
  //          log.debug("Save the modified store here")
  //          mainPage.btnPanel.setStoreSaveBtnStatus(!mainPage.doSaveStore(target), target)
  //        }
  //
  //        var nextArtEnty = artDCPnl.getNextArticle()
  //        if (nextArtEnty != null) {
  //          artDCPnl.launchStorePanel(target, nextArtEnty)
  //        }
  //      } else {
  //        mainPage.showInfo("storesAssignQtyIsChanged", target)
  //      }
  //    } //end of onClick
  //    def onError(target: AjaxRequestTarget) {}
  //
  //    /* This behavior is added to show the pop-up warning message when there is a change in data
  //    *  and moving to the next record with page navigator right arrow */
  //    override protected def getAjaxCallDecorator = {
  //      var btnStoreSaveMarkup = mainPage.btnPanel.getStoreSaveMarkupId
  //      var btnStoreCalcMarkup = mainPage.btnPanel.getStoreCalcMarkupId
  //      val confirmMsg = mainPage.getKeyVal("doYouWantToSaveAndLeaveThePage")
  //      val res = new AjaxCallDecorator() {
  //        override def decorateScript(c: Component, script: CharSequence): CharSequence = {
  //          " if((( document.getElementById('" + btnStoreSaveMarkup + "')!= null " +
  //            "&& !document.getElementById('" + btnStoreSaveMarkup + "').disabled " +
  //            " ) " +
  //            " ||( document.getElementById('" + btnStoreCalcMarkup + "')!= null " +
  //            "&& !document.getElementById('" + btnStoreCalcMarkup + "').disabled " +
  //            " )) " + "&& !confirm('" + confirmMsg + "')" +
  //            " ) " +
  //            " {return false;}" +
  //            "else {$.blockUI({message: '<h1>&nbsp;&nbsp;<img src=\"../../.././img/throbber-slow.gif\" />&nbsp;&nbsp;&nbsp;</h1>'});}" + script
  //        }
  //        override def decorateOnSuccessScript(comp: Component, script: CharSequence): CharSequence = { "$.unblockUI();" + script }
  //        override def decorateOnFailureScript(comp: Component, script: CharSequence): CharSequence = { "$.unblockUI();" + script }
  //      } //end of AjaxCallDecorator
  //      res
  //    } // end of getAjaxCallDecorator    
  //  } //end of nextRec
  val nextRecOnClick = (target: AjaxRequestTarget) => {
      log.debug("Show next article store information")
      if (mainPage.isStoreCalcDone) {
        var artDCPnl = getStockAssignmentArtListPanel
        /* To save the article if it is modified */
        if (mainPage.isStoreModified && artDCPnl.getCurrentIndexArticle.isArtleUpdated()) {
          log.debug("Save the modified store here")
          mainPage.btnPanel.setStoreSaveBtnStatus(!mainPage.doSaveStore(target), target)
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
  nextRec.setOutputMarkupId(true)
  storeForm.add(nextRec)

  /* Map which holds the components which have to switch their visibility 
   if one of the visibility toggle button is pressed. */
  var dcVisibilityMap = Map.empty[Int, List[Component]]

  /* start generating the DC tables */
  val dcTableList = new RepeatingView("dcTableList")
  storeForm add dcTableList
  dcMap.toSeq.sortBy(_._1).foreach(a => generateDCTable(a._1, a._2))
  /* This behavior is added to show the pop-up message when there is a change in data
   *  and leaving the page without saving the data */
  this add (new Behavior() {
    override def renderHead(comp: Component, response: IHeaderResponse) {
      var btnStoreSaveMarkup = mainPage.btnPanel.getStoreSaveMarkupId
      var btnStoreCalcMarkup = mainPage.btnPanel.getStoreCalcMarkupId
      val confirmMsg = mainPage.getKeyVal("doYouWantToSaveAndLeaveThePage")
      log.debug("Markup ID of btnStoreSaveMarkup : " + btnStoreSaveMarkup + " Markup ID of btnStoreCalcMarkup: " + btnStoreCalcMarkup)
      //#W6S
      //response.renderJavaScript("window.onbeforeunload = function(e) {" +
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
        //#W6E
    } //end of renderHead()
  }) //end of add 

  /* Constructor ends here */

  /** To generate the each data view, per DC */
  def generateDCTable(dcNumber: Int, dataList: List[StockAssignStoreEntity], selDCNo: Option[Int] = None) = {
    val dcNo = dcNumber
    val parent = new WebMarkupContainer(dcTableList.newChildId())
    parent.setOutputMarkupId(true)
    dcTableList.add(parent)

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
    val _masterList: ListBuffer[StockAssignStoreEntity] = new ListBuffer()
    _masterList.++=:(dataList)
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

    var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();
    wmc add createIndicatingAjaxLink("sidLnk", linkMap)
    wmc add createIndicatingAjaxLink("storeNameLnk", linkMap)
    wmc add createIndicatingAjaxLink("fixedLnk", linkMap)
    wmc add createIndicatingAjaxLink("targetLnk", linkMap)
    wmc add createIndicatingAjaxLink("actualLnk", linkMap)
    wmc add createIndicatingAjaxLink("gapLnk", linkMap)
    wmc add createIndicatingAjaxLink("storeStockLnk", linkMap)
    ufoHeaderWmc add createIndicatingAjaxLink("salesStandardLnk", linkMap)
    ufoHeaderWmc add createIndicatingAjaxLink("storePromoLnk", linkMap)
    ufoHeaderWmc add createIndicatingAjaxLink("openOrdLnk", linkMap)
    ufoHeaderWmc1 add createIndicatingAjaxLink("openorderTodayLnk", linkMap)
    ufoHeaderWmc1 add createIndicatingAjaxLink("openordersFutureLnk", linkMap)
    wmc add createIndicatingAjaxLink("advertisementIdLnk", linkMap)
    wmc add ufoHeaderWmc;wmc add ufoHeaderWmc1

    /* To create the header link */
    def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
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
          var sortingAlg = this.getId() match {
            case ("sidLnk") if ascendingSort => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.sid < a2.sid) true else false
            case ("sidLnk") => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.sid > a2.sid) true else false
            case ("storeNameLnk") if ascendingSort => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.storeName < a2.storeName) true else false
            case ("storeNameLnk") => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.storeName > a2.storeName) true else false
            case ("fixedLnk") if ascendingSort => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.sid < a2.sid) true else false
            case ("fixedLnk") => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.sid > a2.sid) true else false
            case ("targetLnk") if ascendingSort => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.wishQty < a2.wishQty) true else false
            case ("targetLnk") => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.wishQty > a2.wishQty) true else false
            case ("actualLnk") if ascendingSort => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.assQty < a2.assQty) true else false
            case ("actualLnk") => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.assQty > a2.assQty) true else false
            case ("gapLnk") if ascendingSort => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.quantityGap < a2.quantityGap) true else false
            case ("gapLnk") => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.quantityGap > a2.quantityGap) true else false
            case ("storeStockLnk") if ascendingSort => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.storeStock < a2.storeStock) true else false
            case ("storeStockLnk") => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.storeStock > a2.storeStock) true else false
            case ("salesStandardLnk") => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.standardSales > a2.standardSales) true else false
            case ("storePromoLnk") if ascendingSort => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.promoSales < a2.promoSales) true else false
            case ("storePromoLnk") => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.promoSales > a2.promoSales) true else false
            case ("openorderTodayLnk") if ascendingSort => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.openOrdersToday < a2.openOrdersToday) true else false
            case ("openorderTodayLnk") => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.openOrdersToday > a2.openOrdersToday) true else false
            case ("openordersFutureLnk") if ascendingSort => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.openOrdersFuture < a2.openOrdersFuture) true else false
            case ("openordersFutureLnk") => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => if (a1.openOrdersFuture > a2.openOrdersFuture) true else false
            
            
            
            case ("advertisementIdLnk") if ascendingSort => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => {
              if (isInPromotion(storePromoList, a1)) true else !isInPromotion(storePromoList, a2)
            }
            case ("advertisementIdLnk") => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => {
              if (isInPromotion(storePromoList, a1)) false else isInPromotion(storePromoList, a2)
            }
            case _ => (a1: StockAssignStoreEntity, a2: StockAssignStoreEntity) => true
          } //end of match

          /* switch sorting order so that next time sorting will be done the other way round */
          ascendingSort = !ascendingSort
        	
          
           def quantitySortAndFilter(predicate:StockAssignStoreEntity=>Boolean){
             _masterList.appendAll(masterList.filter(predicate).sortWith(sortingAlg))
             _masterList.appendAll(masterList.filterNot(predicate))
              
            }
          	  /* we need to separate quantity sort such that zero values are always the last in the list*/
          this.getId() match {
           
            
            case ("targetLnk") => {
             quantitySortAndFilter(_.wishQty != 0)
            }
            case ("actualLnk") => {             
              quantitySortAndFilter(_.assQty != 0)              
            }
            case (_) => _masterList.appendAll(masterList.sortWith(sortingAlg))

          }
          
          

          /* now add/replace the dataview anew and by doing this the newly created sorted list will be taken.  
	          //wmc.addOrReplace(storeList) */
          /* Tell the AJAX request target to render the container anew */
          target.add(wmc)
           target.appendJavaScript("$('input[tabindex=" + (_masterList.size + 1) + "]').select();")
        } //end of onClick
      } //end of MSIndicatingAjaxLink

        //to set user preferred column in panel 
      mainPage.rootSession.setUserPreferedColInPanel(result,id, this)
      
      result.setOutputMarkupId(true)
      linkMap += (id -> result)
      result
    } //end of createIndicatingAjaxLink

    /* now the data rows */
    var storeList = createDataView(dcNo, new ListDataProvider[StockAssignStoreEntity](_masterList), linkMap)
    // add the dataView to the HTML container
    wmc.add(storeList)

    storeList.setOutputMarkupId(true)
    storeList.setOutputMarkupPlaceholderTag(true)
    /*User wanted to have 300 stores to be shown in a single page*/
        /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
    storeList.setItemsPerPage(pageSize)

    /* Adding the paging navigator */
    wmc.add(new MSPagingNavigatorWithSizeControl("pager", storeList, linkMap.values.toList, false,
      (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
      (c: AjaxLink[String]) => c.isVisible(),
      (c: AjaxLink[String], s: Boolean) =>
         {
    /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time.   */
      mainPage.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
      c.setVisible(s)
    },this.getClass.getSimpleName) {
      override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
        super.onAjaxEvent(target)

        target.appendJavaScript("$('input.inputdefault:first ').select();")
      } //end of onAjaxEvent 
    })

    /* Add all components in a list where the visibility shall be toggled 
       Add the List to a map. The key is the DC Number */
    var itemList = List(collapseLnk, expandLnk, wmc)
    dcVisibilityMap += (dcNo -> itemList)
  } //end of generateDCTable 

  /** To set the DC data, to create the repeatable view */
  def setDCData(dcMap: HashMap[Int, List[StockAssignStoreEntity]],
    dcTitleMap: Map[Int, String], dcNumber: Option[Int] = None, isFromArticle: Boolean = true) = {
    this.isFromArticle = isFromArticle
    // first remove all DC tables 
    dcTableList.removeAll()
    this.dcTitleMap.putAll(dcTitleMap)
    // now generate the DC tables anew with the data of the map
    dcMap.toSeq.sortBy(_._1).foreach(a => generateDCTable(a._1, a._2.sortBy(_.sid), dcNumber))
  }
  var selectedItemNo =0
  def getSelectedItemNo()= selectedItemNo 
  /** To create a store data view for each each DC */
  def createDataView(dcID: Int, ldp: ListDataProvider[StockAssignStoreEntity], linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]): DataView[StockAssignStoreEntity] = {
    var dcStoreDataView = new DataView[StockAssignStoreEntity]("storeList", ldp) {
      val serialVersionUID = 1L
      val dcEnty = getStockAssignmentArtListPanel.getCurrentIndexArticle.dcEntities.filter(_.dcno==dcID).head

      @Override
      def populateItem(item: Item[StockAssignStoreEntity]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record 
         and all its detail records e.g. even/odd color scheme */
        val wmc2 = new RowWMC("wmc2", item)
        item add wmc2
        add(new setTabFocusOnLoad())
        pageSize = getItemsPerPage().toInt

        val stockAssignStoreEntity = item.getModelObject()
        var pmVal = true
        val pmCheck = new MSCheckBox("advertisementId", VarModel(pmVal)).setVisible(linkMap.get("advertisementIdLnk").get.isVisible)
        pmCheck.add(new AttributeAppender("onclick", "this.parentNode.parentNode.click();"))

        pmVal = isInPromotion(storePromoList, stockAssignStoreEntity)
        val stId = MSAjaxLink("stIDLnk",
          (target: AjaxRequestTarget) => {
            openModal(pmVal, modalPromoPanel, target, mainPage.stockAssignArtList.getCurrentIndexArticle,
                stockAssignStoreEntity, getSession().asInstanceOf[RootSession].dateFormat.parse(mainPage.pageParameters.get("ddsid").toString))
          })

        wmc2.add(stId.add(new MSLabel("sid", VarModel(stockAssignStoreEntity.sid)).setVisible(linkMap.get("sidLnk").get.isVisible)))
        
        val sidWmc = MSWebMarkupContainer("sidWmc")
        sidWmc.setOutputMarkupId(true)
        sidWmc.setOutputMarkupPlaceholderTag(true)
        sidWmc.add(stId)
        wmc2 add sidWmc

        var actualCBMSCS = (MSCompSettings(() => linkMap.get("fixedLnk").get.isVisible(), () => (if(mainPage.pushthrough) false else if(mainPage.isHistoryData) false else true)))
        wmc2.add(new MSLabel("storeName", VarModel(stockAssignStoreEntity.storeName)).setVisible(linkMap.get("storeNameLnk").get.isVisible))
        wmc2.add(getAjaxCheckBox("fixed", VarModel(stockAssignStoreEntity.fixed, stockAssignStoreEntity.fixed_=), actualCBMSCS))
        
        def getBoxQtyModel = {
        if (RootApp.sqsBoxCap(getSelectedFilterEntity.puar.toInt).equalsIgnoreCase("1") && dcEnty.orderFactor == true && dcEnty.kgPiece==1) {
       //   val wishQtyList = stockAssignArticleEntity.dcEntities.map(ele => if(ele.orderFactor ) mainPage.getOneDicimal(ele.wishQty / ele.moq) else ele.wishQty)
       //   val tempWishQty = wishQtyList.foldLeft(0f)(_ + _)
       //   stockAssignArticleEntity.wishQtyTemp_=(tempWishQty)
           val wishQty = stockAssignStoreEntity.wishQty
          val tempWishQty = UFMUtils.getTwoDicimal1(wishQty / dcEnty.moq)
          VarModel(tempWishQty)
        } else VarModel(UFMUtils.getTwoDicimal1(stockAssignStoreEntity.wishQty))

      }
       val gap= if (RootApp.sqsBoxCap(getSelectedFilterEntity.puar.toInt).equalsIgnoreCase("1") && dcEnty.orderFactor == true && dcEnty.kgPiece==1) {
          
          val boxGuantityGap = mainPage.getOneDicimal(stockAssignStoreEntity.quantityGap / dcEnty.moq)
          VarModel(boxGuantityGap)
        } else VarModel(stockAssignStoreEntity.quantityGap)
      val modelBoxOrNot = getBoxQtyModel
        wmc2.add(getMSFloatLabel("target", modelBoxOrNot, 2).setVisible(linkMap.get("targetLnk").get.isVisible))
        var actualMSCSettings = (MSCompSettings(() => linkMap.get("actualLnk").get.isVisible(), () => (if(mainPage.pushthrough) false else if(mainPage.isHistoryData) false else true)))
        if (dcEnty.moq > 0 && stockAssignStoreEntity.assQty1 >0) {
          stockAssignStoreEntity.assTempQty = stockAssignStoreEntity.assQty1/dcEnty.moq
        } 
        wmc2.add(textBox[Float]("actual", stockAssignStoreEntity, actualMSCSettings, item.getIndex(),dcEnty, dcEnty.moq, dcEnty.orderFactor))
        wmc2.add(getMSFloatLabel("gap", gap, 2).setVisible(linkMap.get("gapLnk").get.isVisible))
        wmc2.add(new TrafficLight("taffLight", getSignalCode(stockAssignStoreEntity.quantityGap >= 0f)).setVisible(linkMap.get("gapLnk").get.isVisible))
        wmc2.add(getMSFloatLabel("storeStock", VarModel(stockAssignStoreEntity.storeStock), 2).setVisible(linkMap.get("storeStockLnk").get.isVisible))
        
         val omUFOWmc = new WebMarkupContainer("omUFOWmc")
        omUFOWmc.setOutputMarkupId(true)
        omUFOWmc.setVisible(RootApp.isUFOAttributesReq)
         omUFOWmc.add(new MSLabel("salesStandard", VarModel(stockAssignStoreEntity.standardSales)).setVisible(linkMap.get("salesStandardLnk").get.isVisible))
         omUFOWmc.add(new MSLabel("storepromo", VarModel(stockAssignStoreEntity.promoSales)).setVisible(linkMap.get("storePromoLnk").get.isVisible))
        omUFOWmc.add(new MSLabel("storetoday", VarModel(stockAssignStoreEntity.openOrdersToday)).setVisible(linkMap.get("openorderTodayLnk").get.isVisible))
        omUFOWmc.add(new MSLabel("storefuture", VarModel(stockAssignStoreEntity.openOrdersFuture)).setVisible(linkMap.get("openordersFutureLnk").get.isVisible))
        wmc2 add omUFOWmc      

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

  /**
   * To get the getMSFloatLabel
   */
  def getMSFloatLabel(wid: String, model: IModel[Float], decPoints: Int): MSFloatLabel = MSFloatLabel(wid, model, decPoints)

  /* Create a modal window component and add it to the Panel */
  var sadModal = new ModalWindow("saStoreDetailsModalWindow")
  sadModal.setTitle(mainPage.getKeyVal("storeDetailsTitle"))
  this add (sadModal)

  sadModal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
    def onClose(target: AjaxRequestTarget) = {}
  })

  /**
   * To launch the store store details panel for a selected store(id)
   */
  def launchStoreDetails(target: AjaxRequestTarget, selStore: StockAssignStoreEntity, title: String): Unit = {
    try {
      log.debug("Store details panel" + selStore.sid)
      var headerLabel = if (isFromArticle) mainPage.stockAssignArtList.storeArticleLblInfo + " " + title
      else mainPage.stockAssignDCPanel.storeArticleLblInfo + " " + title
      val saStDetails = new StockAssignStoreDetails(headerLabel, selStore, sadModal: ModalWindow, sadModal.getContentId, this)
      sadModal.setContent(saStDetails)
      sadModal.setInitialWidth(750)
      sadModal.setInitialHeight(300)

      target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
      sadModal.show(target)
    } catch {
      case e: Throwable => log.error("StockDetails Launch Is Failed:" ,e)
    }
  } //end of launchStorePanel

  /** This method creates an ajax enabled input field */
  def textBox[T](markupid: String, storeEnty: StockAssignStoreEntity, settings: MSCompSettings, index: Int,dcEnty: StockAssignDCEntity, moq: Float, ordFactor: Boolean): MSRichFloatTextField = {
    
   val varModel= if(RootApp.sqsBoxCap(mainPage.getSelFilterEntity().puar.toInt).equalsIgnoreCase("1") && dcEnty.orderFactor ==true && dcEnty.kgPiece==1){
      VarModel(storeEnty.assTempQty, storeEnty.assTempQty_=)
    }else VarModel(storeEnty.assQty, storeEnty.assQty_=)
    
    if (dcEnty.moq != 0 && storeEnty.assTempQty > 0) { 
      storeEnty.assQty = storeEnty.assTempQty * dcEnty.moq 
      }
   // storeEnty.assQty1 = storeEnty.assTempQty*dcEnty.moq
    
    val textField = MSRichFloatTextField(markupid, varModel)(settings)
    textField.isOldValReq_=(true)
    
    /*textField.add(new AjaxFormComponentUpdatingBehavior("onblur") {
      def onUpdate(target: AjaxRequestTarget) {
        target.add(textField);
        /* This is moved to onchange onUpdate method to avoid save, calculation 
         * buttons enable bug while navigating the pages in stores */

        /* To set the save button enable status */
        //mainPage.setStoreSaveBtnStatus(true, target)
        /* To set the calculation button status */
        //mainPage.setCalcBtnStatus(true, target)
        if (getDoCallNextButton()) {
          doCallNextButton = false
          target.appendJavaScript("$('input[name=next]').click();")
        }
      } //end of onUpdate
    })*/

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        val oldValue = textField.oldVal.getOrElse(0).toString.toFloat
        if ((storeEnty.assQty > 0 && oldValue != storeEnty.assQty) || (storeEnty.assTempQty > 0 && oldValue != storeEnty.assTempQty))
          {
          
          val dcMoq = dcEnty.moq
          var isZeroMoq = if(RootApp.sqsBoxCap(mainPage.getSelFilterEntity().puar.toInt).equalsIgnoreCase("1") && (dcMoq==0f)) true else false
            var isDecimal=false
          if(dcMoq% 1 != 0){
            isDecimal=true
          }
          else{
            isDecimal=false
          }
            
             if(RootApp.sqsBoxCap(mainPage.getSelFilterEntity().puar.toInt).equalsIgnoreCase("1") && dcEnty.orderFactor ==true && dcEnty.kgPiece==1){
            if ((storeEnty.assTempQty > 0)||(storeEnty.assTempQty > 0 && storeEnty.assTempQty <= storeEnty.wishQty)) {
            //box calculation for decimal moq and less than 1 orderquantity
            if(isDecimal&&(storeEnty.assTempQty>0&&storeEnty.assTempQty<=1)){
              storeEnty.assTempQty_=(1)
              val result=mainPage.getOneDicimal(1*dcMoq)
              storeEnty.assQty_=(result)
            //  storeEnty.assQty1_=(result)
            }
            //box calculation for decimal moq and given orderquantity in decimal and greater than 1
            if(isDecimal&&(storeEnty.assTempQty%1!=0)&&((storeEnty.assTempQty>1))){
              val roundedTempAssQty = Math.ceil(storeEnty.assTempQty).toFloat
              val assQty=(roundedTempAssQty*dcMoq)
              storeEnty.assTempQty_=(roundedTempAssQty)
              
              storeEnty.assQty_=(assQty)
            //  storeEnty.assQty1_=(assQty)
            }
            else{
              val resultMoq = storeEnty.assTempQty.ceil
              storeEnty.assTempQty_=(resultMoq)
              
              val result=mainPage.getOneDicimal(resultMoq*dcMoq)
              storeEnty.assQty_=(result)
           //   storeEnty.assQty1_=(result)
            }
             
          }
            else if(storeEnty.assTempQty == 0)
          {
              storeEnty.assTempQty_=(0)
              storeEnty.assQty_=(0)
            //  storeEnty.assQty1_=(result)
          }
          }
             else storeEnty.assQty_=(setSupOrdQty(moq, ordFactor, storeEnty.assQty,isZeroMoq=isZeroMoq))
          }
        
        /* if(RootApp.sqsBoxCap(mainPage.getSelFilterEntity().puar.toInt).equalsIgnoreCase("1") && dcEnty.orderFactor ==true && dcEnty.kgPiece ==1) 
         {
           println("inside onchange store panel")
           textField.setDefaultModelObject(storeEnty.assTempQty)
      }*/
        storeEnty.isStoreQtychanged =true
        mainPage.setStoreSaveBtnStatus(true&& !(getStockAssignmentArtListPanel.getCurrentIndexArticle.isArtExchange), target)
        mainPage.setCalcBtnStatus(true, target)
        target.add(textField)
      } //end of onUpdate
    })

    /*counter for TabIndex*/
    if (index == 0) {
      globalindex = globalindex + 1;
    }
    textField.add(AttributeModifier.replace("tabindex", (index + 1 + (globalindex * 1000)) + ""))

    if (index + 1 == pageSize) {
      val javaScript =
        "if(event.keyCode == 9){ " +
          abstrBehave.getCallbackScript() +
          "}"

      textField.add(AttributeModifier.replace("onkeydown", javaScript))
    }

    //QC41922: Row selection and highlighting on Tabbing through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }" 
    textField.add(new AttributeModifier("onfocus", VarModel(js)))    

    /* For history data user can not change the assigned qty */
    textField.setEnabled(!mainPage.isHistoryData)
    textField
  } //end of textBox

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
  def getStockAssignmentArtListPanel(): StockAssignmentArtList = {
    val storePanel = mainPage.artDcBlock.get("stockAssignArtPanel").asInstanceOf[StockAssignmentArtList]
    storePanel
  }

  /**
   * To create the AjaxCheckBox component.
   */
  def getAjaxCheckBox[Boolean](wid: String, model: IModel[java.lang.Boolean], settings: MSCompSettings): AjaxCheckBox = {
    val cbAjax: AjaxCheckBox = MSAjaxCheckBox(wid, model, ajaxCBFunct) (settings)

    cbAjax.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        target.add(cbAjax);
        mainPage.setStoreSaveBtnStatus(true && !(getStockAssignmentArtListPanel.getCurrentIndexArticle.isArtExchange), target)
        mainPage.setCalcBtnStatus(true, target)
      } //end of onUpdate
    })

    cbAjax.add(new AttributeAppender("onclick", "this.parentNode.parentNode.click();"))
    
    cbAjax
  } //end of getAjaxCheckBox

  /**
   * To get the traffic light signal related code.
   */
  def getSignalCode(param: Boolean): Byte = if (param) 1 else 2

  def getSelectedFilterEntity() = {
    mainPage.getSelFilterEntity()
  }

  def isInPromotion(promoList: ListBuffer[Int], storeEnt: StockAssignStoreEntity): Boolean = {
    (promoList.find(_ == storeEnt.sid) != None)
  }

  def setPromoData(artNo: Int, varNo: Int, bdlNo: Int, ddSid: Date) = {

    storePromoList = new PromotionInfoGlue().getArtStorePromoInfo(new java.sql.Date(ddSid.getTime()), ArtVarGeb(artNo, varNo, bdlNo))
  }

  def setArticlesStoresStock(selectedArtEntry: StockAssignArticleEntity) = {

    var results = mmsStoreService.getStoreStocksForArticle(selectedArtEntry.artNo, selectedArtEntry.varNo, selectedArtEntry.bundleNo)

    selectedArtEntry.dcEntities.foreach(artDC => {
      artDC.stEntities.foreach(artDCStore => {
        if (results.contains(artDCStore.hier_lfd))
          artDCStore.storeStock_=(results(artDCStore.hier_lfd)) // assign the stock
      })
    })

  }	 
 
  /**Rounding the  quantity based on dc moq*/
  def setSupOrdQty(moq: Float, ordFactor: Boolean, assQty: Float,isZeroMoq:Boolean=false) = {
    log.debug("Order Quantity in STAS Entered before Moq Roundup is " + assQty)
    log.debug(" DC MOQ: " + moq + " and Order factor is :" + ordFactor)
    var roundVal = if (ordFactor) UFMUtils.getRounded2MOQNew(assQty, moq, ordFactor)
    else if (!ordFactor && (assQty <= moq && assQty !=0)) moq else assQty
    if(isZeroMoq)
    {
      roundVal = assQty
    }
    log.debug("Order Quantity in STAS after Moq Roundup is " + roundVal)
    roundVal
  }

  def openModal(pmInfo: Boolean, component: Component, target: AjaxRequestTarget, stockAssignArticleEntity: StockAssignArticleEntity, stockAssignStoreEntity: StockAssignStoreEntity, delDay: Date) {
    target.focusComponent(component)
    /*
     * The Reason for:
     * 		target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modalPromoPanel.loadArticleInfo(pmInfo, stockAssignArticleEntity, stockAssignStoreEntity, delDay: Date)
    modalPromoDia.show(target)
  }
}//end of StockAssignStorePanel