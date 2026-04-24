package net.metrosystems.ufm.stockmovement.comp

import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.stockmovement.StockMovementScreen
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.stockmovement.entity.StockMovementArticleEntity
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.{ bufferAsJavaList, seqAsJavaList }
import scala.collection.mutable.{ HashMap, ListBuffer, ListMap }
import scala.math.BigDecimal.javaBigDecimal2bigDecimal
import org.apache.wicket.{ AttributeModifier, Component }
import org.apache.wicket.ajax.{ AbstractDefaultAjaxBehavior, AjaxEventBehavior, AjaxRequestTarget }
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad }
import net.metrosystems.base.web.component.label.{ MSCurrencyLabel, MSLabel }
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.util.UFMUtils._
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.{ IModel, Model }
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.label.MSFloatLabel
import net.metrosystems.base.web.RootAppConstants
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.markup.ComponentTag
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.stockmovement.entity.SMArtComparator

class StockMovementArtPanel(id: String, var masterList: ListBuffer[StockMovementArticleEntity], var ms: StockMovementScreen) extends Panel(id) {

  /* Remove this additional list later */
  val _masterList: ListBuffer[StockMovementArticleEntity] = new ListBuffer()
  
  sortEntites(masterList)
  def sortEntites(masterArtList: ListBuffer[StockMovementArticleEntity]){
  _masterList.clear
  _masterList.++=:(masterArtList.sorted(SMArtComparator))
  }


  /* To capture the page number of Article list data view pager */
  var currArtListPage = 1
  /* Size of the page in page navigator for article list data view */
  var pageSize = 20
  
  var storeArtTile = ""
  val emptyStr =" "

  /* Variables which will be used in store panel functionality like, 
   * next and previous store view navigation*/
  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1 
  
  val isGREEnable = RootApp.considerOnlyGRE(ms.selFLEnty.puar)

  /* callback Wicket from Javascript after the tab Event on last Textfield ...  */
  val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      log.info("called AbstactDefaultBehavior ... ")
      currArtOnPaginatorIndex = 1
      currArtIndex = _masterList.indexOf(selArtEnty)
      target.appendJavaScript("$('input[name=next]').click();")
    }
  }
  add(abstrBehave)

  val artForm = new Form("artForm")
  this add (artForm)
  artForm.setOutputMarkupId(true)

  val artWmc = new WebMarkupContainer("artWmc")
  artWmc.setOutputMarkupId(true)
  artForm.add(artWmc)

  /* This attribute holds the currently selected article for which the DC information is shown
     By making it an attribute, it is possible to access it also in the DC or Store Panel */
  var selArtEnty: StockMovementArticleEntity = null

  /* Set the initial values if required, to any variables */
  doInitialize

  /* Create Header List
   The Header is created by adding AJAX Links to a WebMarkupContainer
   Additionally we add the IDs of the Links to a ListMap
   This ListMap is later used during the population of the data to decide if the column shall be visible or not
   If the Header column is visible then the data column shall also be visible 
   and the other way round. */

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();
  artWmc add createIndicatingAjaxLink("sgLnk", linkMap)
  artWmc add createIndicatingAjaxLink("artNoLnk", linkMap)
  artWmc add createIndicatingAjaxLink("varNoLnk", linkMap)
  artWmc add createIndicatingAjaxLink("bundleNoLnk", linkMap)
  artWmc add createIndicatingAjaxLink("subSysLnk", linkMap)
  artWmc add createIndicatingAjaxLink("artDescLnk", linkMap)
  artWmc add createIndicatingAjaxLink("sortTextLnk", linkMap)
  artWmc add createIndicatingAjaxLink("sizeTextLnk", linkMap)

  
  artWmc add createIndicatingAjaxLink("cbbLnk", linkMap)
  artWmc add createIndicatingAjaxLink("dcNoLnk", linkMap)
  artWmc add createIndicatingAjaxLink("transTypeLnk", linkMap)
  artWmc add createIndicatingAjaxLink("ordNoLnk", linkMap)
 
  artWmc add createIndicatingAjaxLink("ordDayLnk", linkMap)
  artWmc add createIndicatingAjaxLink("delDayLnk", linkMap)
  artWmc add createIndicatingAjaxLink("ordArtStatusLnk", linkMap)
  artWmc add createIndicatingAjaxLink("transTimeLnk", linkMap)
  artWmc add createIndicatingAjaxLink("ufmOrdPriceLnk", linkMap)
  artWmc add createIndicatingAjaxLink("ordQtyLnk", linkMap)
  artWmc add createIndicatingAjaxLink("distQtyLnk", linkMap)
  artWmc add createIndicatingAjaxLink("we_mengeLnk", linkMap)
  artWmc add createIndicatingAjaxLink("we_boxLnk", linkMap)
  artWmc add createIndicatingAjaxLink("transQtyLnk", linkMap)
  artWmc add createIndicatingAjaxLink("transBoxLnk", linkMap)
  artWmc add createIndicatingAjaxLink("remQtyLnk", linkMap)
  artWmc add createIndicatingAjaxLink("availQtyLnk", linkMap)
  artWmc add createIndicatingAjaxLink("suppNoLink", linkMap)
  
  
  
  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a  sorting has been done. */
    var ascendingSort = true
    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        /* Clear the master list */
        masterList.clear(); masterList.++=(_masterList.toList);
        _masterList.clear();

        var sortingAlg = this.getId() match {
          case ("sgLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.sgNr < a2.sgNr) true else false
          case ("sgLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.sgNr > a2.sgNr) true else false
          case ("artNoLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.artNr < a2.artNr) true else false
          case ("artNoLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.artNr > a2.artNr) true else false
          case ("varNoLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.varNr < a2.varNr) true else false
          case ("varNoLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.varNr > a2.varNr) true else false
          case ("bundleNoLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.gebiNr < a2.gebiNr) true else false
          case ("bundleNoLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.gebiNr > a2.gebiNr) true else false
          case ("artDescLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => {
            if (a1.artDesc == null) true else if (a2.artDesc == null) false else if (a1.artDesc < a2.artDesc) true else false
          }
          case ("artDescLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => {
            if (a1.artDesc == null) false else if (a2.artDesc == null) true else if (a1.artDesc > a2.artDesc) true else false
          }

          case ("sortTextLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => {
            if (a1.sortText == null) true else if (a2.sortText == null) false else if (a1.sortText < a2.sortText) true else false
          }
          case ("sortTextLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => {
            if (a1.sortText == null) false else if (a2.sortText == null) true else if (a1.sortText > a2.sortText) true else false
          }

          case ("sizeTextLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => {
            if (a1.sizeText == null) true else if (a2.sizeText == null) false else if (a1.sizeText < a2.sizeText) true else false
          }
          case ("sizeTextLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => {
            if (a1.sizeText == null) false else if (a2.sizeText == null) true else if (a1.sizeText > a2.sizeText) true else false
          }

          case ("subSysLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.subSysNo < a2.subSysNo) true else false
          case ("subSysLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.subSysNo > a2.subSysNo) true else false
          case ("cbbLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.cbb < a2.cbb) true else false
          case ("cbbLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.cbb > a2.cbb) true else false

          case ("ordNoLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.ordNo < a2.ordNo) true else false
          case ("ordNoLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.ordNo > a2.ordNo) true else false

          case ("transTypeLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => {
            if (a1.orderType == null) true else if (a2.orderType == null) false else if (a1.orderType < a2.orderType) true else false
          }
          case ("transTypeLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => {
            if (a1.orderType == null) false else if (a2.orderType == null) true else if (a1.orderType > a2.orderType) true else false
          }
          
          case ("ordArtStatusLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => {
            if (a1.articleStatus == null) true else if (a2.articleStatus == null) false else if (a1.articleStatus < a2.articleStatus) true else false
          }
          case ("ordArtStatusLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => {
            if (a1.articleStatus == null) false else if (a2.articleStatus == null) true else if (a1.articleStatus > a2.articleStatus) true else false
          }
          case ("ordDayLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) =>
            ((Option(a1.ordDay).getOrElse(new Date())).compareTo(Option(a2.ordDay).getOrElse(new Date()))) > 0
            case ("ordDayLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) =>
            ((Option(a2.ordDay).getOrElse(new Date())).compareTo(Option(a1.ordDay).getOrElse(new Date()))) > 0

            case ("delDayLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) =>
            ((Option(a1.delDay).getOrElse(new Date())).compareTo(Option(a2.delDay).getOrElse(new Date()))) > 0
            case ("delDayLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) =>
            ((Option(a2.delDay).getOrElse(new Date())).compareTo(Option(a1.delDay).getOrElse(new Date()))) > 0
            
            case ("ufmOrdPriceLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if ((if(a1.price == 0)a1.mmsBubp else a1.price)  < (if(a2.price == 0)a2.mmsBubp else a2.price)) true else false
          case ("ufmOrdPriceLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if ((if(a1.price == 0)a1.mmsBubp else a1.price)  > (if(a2.price == 0)a2.mmsBubp else a2.price)) true else false

            case ("ordQtyLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.ordQty < a2.ordQty) true else false
          case ("ordQtyLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.ordQty > a2.ordQty) true else false

          case ("we_mengeLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.phyQty.getOrElse(0f) < a2.phyQty.getOrElse(0f)) true else false
          case ("we_mengeLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.phyQty.getOrElse(0f) > a2.phyQty.getOrElse(0f)) true else false
          case ("we_boxLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.we_box == null) true else if (a2.we_box == null) false else if (a1.we_box < a2.we_box) true else false
          case ("we_boxLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.we_box == null) false else if (a2.we_box == null) true else if (a1.we_box > a2.we_box) true else false
          case ("transQtyLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.transQty.getOrElse(0f) < a2.transQty.getOrElse(0f)) true else false
          case ("transQtyLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.transQty.getOrElse(0f) > a2.transQty.getOrElse(0f)) true else false
          case ("transBoxLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.transBox.getOrElse(0f) < a2.transBox.getOrElse(0f)) true else false
          case ("transBoxLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.transBox.getOrElse(0f) > a2.transBox.getOrElse(0f)) true else false

          case ("distQtyLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.distQty < a2.distQty) true else false
          case ("distQtyLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.distQty > a2.distQty) true else false
          case ("remQtyLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.remQty < a2.remQty) true else false
          case ("remQtyLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.remQty > a2.remQty) true else false
          case ("availQtyLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.availQty < a2.availQty) true else false
          case ("availQtyLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.availQty > a2.availQty) true else false

          case ("suppNoLink") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.suppNo < a2.suppNo) true else false
          case ("suppNoLink") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.suppNo > a2.suppNo) true else false
          
          case ("transTimeLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => DateUtil.dateTimewithSecsFormat.parse((a1.transTime)).after(DateUtil.dateTimewithSecsFormat.parse(a2.transTime))
          case ("transTimeLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) =>  DateUtil.dateTimewithSecsFormat.parse((a2.transTime)).after(DateUtil.dateTimewithSecsFormat.parse(a1.transTime))

          case _ => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => true
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        def quantitySortAndFilter(predicate: StockMovementArticleEntity => Boolean) {
          _masterList.appendAll(masterList.filter(predicate).sortWith(sortingAlg))
          _masterList.appendAll(masterList.filterNot(predicate))
        }
        this.getId() match {
          case ("ordQtyLnk") => quantitySortAndFilter(omsdArticleEntity => omsdArticleEntity.ordQty != 0)
          case _             => _masterList.appendAll(masterList.sortWith(sortingAlg))
        }

        /* tell the AJAX request target to render the container anew */
        target.add(artWmc)
        //target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick

    } //end of MSIndicatingAjaxLink

      //to set user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)
    
    msiAjaxLink.setOutputMarkupId(true)

    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  val ajaxSelAllCBFunct = (target: AjaxRequestTarget) => {}

  /* To create the article list data view */
  var ldv = new ListDataProvider[StockMovementArticleEntity](_masterList)
  var artDataView = new DataView[StockMovementArticleEntity]("artList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[StockMovementArticleEntity]) {
      /* Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      val rowWmc = new RowWMC("rowWmc", item)
      rowWmc.setOutputMarkupId(true)
      item add rowWmc

      val artEnty = item.getModelObject()

      var sg = getMSLabel("sg", VarModel(if(artEnty.sgNr==0)"" else  artEnty.sgNr), artEnty)
      var artNo = getMSLabel("artNo", VarModel(artEnty.artNr), artEnty)
      var varNo = getMSLabel("varNo", VarModel(artEnty.varNr), artEnty)
      var bundleNo = getMSLabel("bundleNo", VarModel(artEnty.gebiNr), artEnty)
      var artDesc = getMSLabel("artDesc", VarModel(artEnty.artDesc), artEnty)
      var sortText = getMSLabel("sortText", VarModel(artEnty.sortText), artEnty)
      var sizeText = getMSLabel("sizeText", VarModel(artEnty.sizeText), artEnty)
      var subSys = getMSLabel("subSys", VarModel(if(artEnty.subSysNo==0)"" else artEnty.subSysNo), artEnty)
      var cbb = getMSLabel("cbb", VarModel(artEnty.cbb), artEnty)
      var ordNo = getMSLabel("ordNo", VarModel(artEnty.ordNo), artEnty)
      var ordType = getMSLabel("ordType", VarModel(artEnty.orderType), artEnty)
      var artStatus = getMSLabel("artStatus", VarModel((if(artEnty.articleStatus == null) "" else artEnty.articleStatus)), artEnty)
      var ordDay = getMSLabel("ordDay", VarModel(DateUtil.formatDate(artEnty.ordDay)), artEnty)

      var delDay = getMSLabel("delDay", VarModel(DateUtil.formatDate(artEnty.delDay)), artEnty)
      var ordQty = getMSFloatLabel("ordQty", VarModel(artEnty.ordQty), 2, artEnty)
      
      var we_menge = getMSLabel("we_menge", VarModel(if (artEnty.phyQty == None) "" else UFMUtils.RoundFloatOption(artEnty.phyQty, 2)),artEnty)
      var we_box = getMSLabel("we_box", VarModel(artEnty.we_box),artEnty)
      
      val transQtyValue = if (artEnty.orderType == RootAppConstants.MDLS_WA_TYP)(if (artEnty.getGIQty == 0f) "" else UFMUtils.RoundFloat(artEnty.getGIQty, 2)) else {  if (artEnty.transQty == None) "" else UFMUtils.RoundFloatOption(artEnty.transQty, 2)}
      val transBoxQtyValue = if (artEnty.orderType == RootAppConstants.MDLS_WA_TYP)(if (artEnty.getGIBoxQty == 0f) "" else UFMUtils.RoundFloat(artEnty.getGIBoxQty, 2)) else {  if (artEnty.transBox == None) "" else UFMUtils.RoundFloatOption(artEnty.transBox, 2)}
      var transQty = getMSLabel("transQty", VarModel(transQtyValue), artEnty)
      var transBox = getMSLabel("transBox", VarModel(transBoxQtyValue),artEnty)
       rowWmc.add(MSAjaxLink("callStorePanelLink",
        (target: AjaxRequestTarget) => {
          ms.removeMsg(target)
          /* If history, the store panel has to be launched for  store qty link click.*/
          setSelectionData(item)
          populateChildRecords(target, artEnty)
        }
      ).add(getMSFloatLabel("distQty", VarModel(artEnty.distQty), 2, artEnty).setVisible(linkMap.get("distQtyLnk").get.isVisible)))
      var distQty = getMSFloatLabel("distQty", VarModel(artEnty.distQty), 2, artEnty)
     val remainQty = (isGREEnable == true && artEnty.articleStatus =="EXP") match {
       case true => 0f
       case false => artEnty.remQty
     }
      var remQty = getMSFloatLabel("remQty", VarModel(remainQty), 2, artEnty)
      var availQty = getMSFloatLabel("availQty", VarModel(artEnty.availQty), 2, artEnty)
      var suppNo = getMSLabel("suppNo", VarModel(artEnty.suppNo), artEnty)
      
      var price = getMSFloatLabel("price", VarModel(if(!artEnty.price.equals(0)) artEnty.price.toFloat else artEnty.mmsBubp.toFloat ), 4, artEnty) 
      var dcNo = getMSLabel("dcNo", VarModel(artEnty.dcNo), artEnty)
      var transTime = getMSLabel("transTime", VarModel(artEnty.transTime),artEnty)
      
      rowWmc.add(sg.setVisible(linkMap.get("sgLnk").get.isVisible))
      rowWmc.add(artNo.setVisible(linkMap.get("artNoLnk").get.isVisible))
      rowWmc.add(varNo.setVisible(linkMap.get("varNoLnk").get.isVisible))
      rowWmc.add(bundleNo.setVisible(linkMap.get("bundleNoLnk").get.isVisible))
      rowWmc.add(artDesc.setVisible(linkMap.get("artDescLnk").get.isVisible))
      rowWmc.add(sortText.setVisible(linkMap.get("sortTextLnk").get.isVisible))
      rowWmc.add(sizeText.setVisible(linkMap.get("sizeTextLnk").get.isVisible))
      rowWmc.add(subSys.setVisible(linkMap.get("subSysLnk").get.isVisible))
      rowWmc.add(cbb.setVisible(linkMap.get("cbbLnk").get.isVisible))
      rowWmc.add(ordNo.setVisible(linkMap.get("ordNoLnk").get.isVisible))
      rowWmc.add(ordType.setVisible(linkMap.get("transTypeLnk").get.isVisible))
      rowWmc.add(artStatus.setVisible(linkMap.get("ordArtStatusLnk").get.isVisible))
      rowWmc.add(ordDay.setVisible(linkMap.get("ordDayLnk").get.isVisible))
      rowWmc.add(delDay.setVisible(linkMap.get("delDayLnk").get.isVisible))
      rowWmc.add(ordQty.setVisible(linkMap.get("ordQtyLnk").get.isVisible))
      rowWmc.add(remQty.setVisible(linkMap.get("remQtyLnk").get.isVisible))
      rowWmc.add(availQty.setVisible(linkMap.get("availQtyLnk").get.isVisible))
      rowWmc.add(suppNo.setVisible(linkMap.get("suppNoLink").get.isVisible))
      
      rowWmc.add(price.setVisible(linkMap.get("ufmOrdPriceLnk").get.isVisible))
      rowWmc.add(dcNo.setVisible(linkMap.get("dcNoLnk").get.isVisible))
      rowWmc.add(transQty.setVisible(linkMap.get("transQtyLnk").get.isVisible))
      rowWmc.add(transBox.setVisible(linkMap.get("transBoxLnk").get.isVisible))
      rowWmc.add(we_menge.setVisible(linkMap.get("we_mengeLnk").get.isVisible))
      rowWmc.add(we_box.setVisible(linkMap.get("we_boxLnk").get.isVisible))
      rowWmc.add(transTime.setVisible(linkMap.get("transTimeLnk").get.isVisible))
      
      /* To capture the selected row/object in the data view on onclick event. */
      rowWmc.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          setSelectionData(item)
        }
      })

      item add rowWmc
    } //end of populateItem
  } //end of createDataView 
    /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  artDataView.setItemsPerPage(pageSize)
  artWmc.add(artDataView)

  //  this.add(new TableClickSelectionBehavior("#pageList", "", "$(this).find('input.inputdefault').select();"))
  artWmc.add(new TableClickSelectionBehavior("#pageList"))
  artWmc.add(new TableHighlightBehavior("#pageList"))

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }
  
  
  
   /**
   * To populate the list of child records (CutOffTimes) based on the selected parent
   */
  def populateChildRecords(target: AjaxRequestTarget, selArtEntity: StockMovementArticleEntity, isFromStorePanel:Boolean=false): Unit = {
    try {
      if (selArtEntity != null) {
        /** To set the article title, for store panel */
        setArticleTitleInfo(selArtEntity)
        val isStorePanelShown = selArtEntity.storeEntityList.size > 0
       if (isStorePanelShown) {
        /* Get the Access to the StorePanel and call the method to set the new DCData */
        //val storePanel = ms.storeBlock.get("smStorePanel").asInstanceOf[StockMovementStorePanel]
        ms.isStoreRecentFilterApplied = if(isFromStorePanel) ms.isStoreRecentFilterApplied else ms.isArtRecentFilterApplied
        ms.smStorePanel.setStoreData(if (ms.isStoreRecentFilterApplied) ms.applyRecentDataFilter4Store(selArtEntity.storeEntityList) else selArtEntity.storeEntityList)
        /* To show the store view */
        ms.showStoreView(target)
      } else ms.showInfoMsg(ms.getKeyVal("distNotExist"), target)
      } //end of null check.
    } catch {
      case e: Exception => {
        log.error("Selected Parent Record:" + selArtEntity)
        log.error("Population of chaild records (DC data) is failed for a selected parent record (Article)" ,e)
      }
    } //end of try
  } //end of populateChildRecords  
  
  def setArticleTitleInfo(artEnt: StockMovementArticleEntity): String = {
    
    if (artEnt != null) {
      storeArtTile = (ms.getKeyVal("artInfoArticle") + emptyStr + artEnt.artNr + emptyStr + ms.getKeyVal("artInfoVar") + emptyStr + artEnt.varNr + emptyStr + ms.getKeyVal("artInfoBundle") +
        emptyStr + artEnt.gebiNr + emptyStr + ms.getKeyVal("artInfoSubSysNo") + emptyStr + artEnt.subSysNo + emptyStr + ms.getKeyVal("artInfoOrdNr") +
        emptyStr + artEnt.ordNo)
    }
    storeArtTile
  } //end of getArticleTitleInfo

  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: StockMovementArticleEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = {
        super.onConfigure()
        this.add(getDefaultAttModifier)
      }
    }

    msLbl
  } //getMSLabel 

  /**
   * To get the getMSFloatLabel
   */
  def getMSFloatLabel(wid: String, model: IModel[Float], decPoints: Int, entity: StockMovementArticleEntity): MSFloatLabel = {
    var msLbl = new MSFloatLabel(wid, model, decPoints) {
      override def onConfigure() = {
        super.onConfigure()
        this.add(getDefaultAttModifier)
      }
    }

    msLbl
  } //getMSLabel 

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", artDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => 
       {
       /*When the user changes his preferences in the column selector then capture his preferences and store in map.  
       To re render the screen with same columns when user launches the screen next time.  */
     ms.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName) {
      

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      doInitialize
      target add artWmc

      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  };
  artWmc.add(artListPager)

  /**
   * To set the selection data, to capture the  selected article, current artNr index and current artNr index on page
   */
  def setSelectionData(item: Item[StockMovementArticleEntity]) = {
    selArtEnty = item.getModelObject()
    currArtOnPaginatorIndex = item.getIndex() + 1
    currArtIndex = _masterList.indexOf(selArtEnty)
  } //setSelectionData
/**
   * To get the next subsystem number
   * If next is not there, it will return -1
   */
  def getPreviousArticle(): StockMovementArticleEntity = {
    var result: StockMovementArticleEntity = null
    try {
      if (selArtEnty != null) {
        if (currArtIndex > 0) {
          currArtIndex = (currArtIndex - 1)
          result = _masterList.get(currArtIndex)
          setArticleTitleInfo(result)
          log.debug("Previous Selected Art No:" + result.artNr)
        }
      } //end of null check.
    } catch {
      case e: Exception => log.error("Unable to get the previous article entity:" ,e)
    }
    result
  } //end of getPreviousArticle

  /**
   * To get the current index article entity, this current index is managed by the
   * navigation buttons in store panel.
   */
  def getCurrentIndexArticle(): StockMovementArticleEntity = {
    var result: StockMovementArticleEntity = null
    try {
      if (selArtEnty != null && currArtIndex >= 0) {
        result = _masterList.get(currArtIndex)
        //log.debug("Current index article: Art No:" + result.artNr)
      } //end of null check.
    } catch {
      case e: Exception => log.error("Unable to get the current index article:" ,e)
    }
    result
  } //end of getCurrentIndexArticle 

  /**
   * To get the next subsystem number
   * If next is not there, it will return -1
   */
  def getNextArticle(): StockMovementArticleEntity = {
    var result: StockMovementArticleEntity = null
    try {
      if (selArtEnty != null) {
        if (currArtIndex < (_masterList.size - 1)) {
          currArtIndex = (currArtIndex + 1)
          result = _masterList.get(currArtIndex)
          setArticleTitleInfo(result)
          // log.debug("Next Selected Art No:" + result.artNr)
        }
      } //end of null check.
    } catch {
      case e: Exception => log.error("Unable to get the next article entity:" ,e)
    }
    result
  } //end of getNextArticle
  /**
   * For any initialization operations.
   * Do the required initialization here, after fetching the entityData
   */
  def doInitialize = {
    try {
      //  To initiate the article title for store panel header 
    } catch {
      case e: Exception => log.error(" Aricle list initialization failed:" ,e)
    }
  } //end of doInitialize

}