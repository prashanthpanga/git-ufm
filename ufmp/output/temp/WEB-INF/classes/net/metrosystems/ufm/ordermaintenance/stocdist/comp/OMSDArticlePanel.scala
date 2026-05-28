package net.metrosystems.ufm.ordermaintenance.stocdist.comp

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
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.image.TrafficLight
import net.metrosystems.base.web.component.label.{ MSCurrencyLabel, MSLabel }
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.util.UFMUtils._
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.stockassignment.entity.StockAssignDCEntity
import scala.math._
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDArticleEntity
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDReadGlue
import org.apache.wicket.model.{ IModel, Model }
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOArticleEntity
import org.apache.wicket.markup.html.form.CheckBox
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDStoreEntity
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.ordermaintenance.stocdist.OMSDCalcRoutine
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.base.web.component.label.MSFloatLabel
import net.metrosystems.base.web.component.textfield.FloatFormatter
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.markup.ComponentTag 
import net.metrosystems.ufm.common.util.storeadlinfo.entity.StoreUFOInfoEntity
import net.metrosystems.ufm.storequantities.entity.SQOpenOrderArticleEntity
import net.metrosystems.ufm.common.util.storeadlinfo.entity.StoreUFOGlue
import scala.concurrent._
import ExecutionContext.Implicits.global
import scala.util.Success
import scala.util.Failure
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import net.metrosystems.ufm.common.calc.ArtVarGeb

/** Companion object */
object OMSDArticlePanel {
  val redCircle = new ContextRelativeResource("img/icons/red-circle.png")
  val greenCircle = new ContextRelativeResource("img/icons/green-circle.png")
}

/** Companion class */
class OMSDArticlePanel(id: String, loggedInUserId: String, ms: OMScreen) extends Panel(id) {
  var masterList: ListBuffer[OMSDArticleEntity] = new ListBuffer()
  var calcRoutine = new OMSDCalcRoutine()
  val selFLEnty = ms.getFilterEntity()
  if (selFLEnty == None) ms.loadPageParams;
  val readGlue = new OMSDReadGlue(selFLEnty)
  masterList.appendAll(getEntityData());
  /* Remove this additional list later */
  val _masterList: ListBuffer[OMSDArticleEntity] = new ListBuffer()
  _masterList.++=:(masterList.sortBy(artEnty => (artEnty.art, artEnty.variant, artEnty.gebi, artEnty.stocDelDay, artEnty.ordNo)))
  val emptyStr = " "; var errMsg = ""; var errorBlurCounter = 0

 
  /* To capture the page number of Article list data view pager */
  var currArtListPage = 1
  /* Size of the page in page navigator for article list data view */
  var pageSize = 20

  /* Variables which will be used in store panel functionality like, 
   * next and previous store view navigation*/
  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1
  var doLaunchStorePanel = false
  
  var isBBSTQtyReset = false
  
  var storePromoSet = Set[(ArtVarGeb, Int)]()
  var storePromoList = ListBuffer[Int]()
  
  /* This will be used in store details panel */
  var storeArtTile = ""
  var salesOpenStockList =(ListBuffer[StoreUFOInfoEntity](),ListBuffer[SQOpenOrderArticleEntity]())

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
  var selArtEnty: OMSDArticleEntity = null

  /* Set the initial values if required, to any variables */
  doInitialize
  
  /* Set the BBST Qty to zero when Delivery date update view is launched  */
  if(ms.isBacktoStockView ) setBBSTQtyToZero(_masterList)

  /* Select all articles check box component and function */
  var isAllArtsSelected = false
  MSAjaxCheckBox("selAllArticles", VarModel(isAllArtsSelected,
    (bool: Boolean) => {
      isAllArtsSelected_=(bool);
      _masterList.foreach(art => { if (art.isSelectable &&   !art.artStatus.equals(STATUS_CLO)  ) art.isSelected_=(isAllArtsSelected)   else art.isSelected_=(false) })
    }),
    (target: AjaxRequestTarget) => { target add artWmc }, artWmc)(MSCompSettings(() => true, () => (ms.isFullAccess)))

  val omEditHeaderWmc = new WebMarkupContainer("omDelDayEditHeaderWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(!selFLEnty.get.isNewDist)
    }
  } //end of btnwmc  
  omEditHeaderWmc.setOutputMarkupId(true)
  omEditHeaderWmc.setOutputMarkupPlaceholderTag(true)
  artWmc.add(omEditHeaderWmc)
  
  
   var isHeadchecksel= false
    var isAllSelected = false
    
  val blockHeadCheck = MSAjaxCheckBox("IBCheadcheck",VarModel(isHeadchecksel, (bool: Boolean) =>
    {
      isHeadchecksel=(bool); _masterList.foreach(_.setIBCheck_=(isHeadchecksel))
    }), (target: AjaxRequestTarget) => { log.debug("headcheck" + isAllSelected); 
   
    target add artWmc }, artWmc)(MSCompSettings(() => linkMap.get("blockLink").get.isVisible, () => (false)))

    val blockHeadCheckList =_masterList.filter(_.getIBCheck == true )
    if(blockHeadCheckList.size == _masterList.size) isHeadchecksel =true else isHeadchecksel =false

  /* Create Header List
   The Header is created by adding AJAX Links to a WebMarkupContainer
   Additionally we add the IDs of the Links to a ListMap
   This ListMap is later used during the population of the data to decide if the column shall be visible or not
   If the Header column is visible then the data column shall also be visible 
   and the other way round. */
  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();
  artWmc add createIndicatingAjaxLink("sgLnk", linkMap)
  artWmc add createIndicatingAjaxLink("merchGrp", linkMap)
  artWmc add createIndicatingAjaxLink("artNoLnk", linkMap)
  artWmc add createIndicatingAjaxLink("varNoLnk", linkMap)
  artWmc add createIndicatingAjaxLink("bundleNoLnk", linkMap)
  artWmc add createIndicatingAjaxLink("subSysLnk", linkMap)
  artWmc add createIndicatingAjaxLink("artDescLnk", linkMap)
  artWmc add createIndicatingAjaxLink("sortTextLnk", linkMap)
  artWmc add createIndicatingAjaxLink("sizeTextLnk", linkMap)

  artWmc add createIndicatingAjaxLink("cbbLnk", linkMap)
  artWmc add createIndicatingAjaxLink("ptLnk", linkMap)
  artWmc add createIndicatingAjaxLink("blockingCodeLnk", linkMap)
  artWmc add createIndicatingAjaxLink("blockLink", linkMap)
  artWmc add createIndicatingAjaxLink("ordFactorLnk", linkMap)
  artWmc add createIndicatingAjaxLink("ufmOrdPriceLnk", linkMap)

  artWmc add createIndicatingAjaxLink("ordStatusLnk", linkMap)
  artWmc add createIndicatingAjaxLink("ordNoLnk", linkMap)
  artWmc add createIndicatingAjaxLink("updStatusLnk", linkMap)

  artWmc add createIndicatingAjaxLink("dcDelDayLnk", linkMap)
  artWmc add createIndicatingAjaxLink("delDayLnk", linkMap)
  omEditHeaderWmc add createIndicatingAjaxLink("oldDelDayLnk", linkMap)
  artWmc add createIndicatingAjaxLink("distOrdDayLnk", linkMap)
  artWmc add createIndicatingAjaxLink("currDistLnk", linkMap)
  artWmc add createIndicatingAjaxLink("ordQtyLnk", linkMap)
  
  artWmc add createIndicatingAjaxLink("grQtyLnk", linkMap)
  artWmc add createIndicatingAjaxLink("distQtyLnk", linkMap)
  artWmc add createIndicatingAjaxLink("remQtyLnk", linkMap)
  artWmc add createIndicatingAjaxLink("availQtyLnk", linkMap)
  artWmc add createIndicatingAjaxLink("POdelDayLink", linkMap)

  artWmc add createIndicatingAjaxLink("suppNoLink", linkMap)
  // omEditHeaderWmc add createIndicatingAjaxLink("editLink", linkMap)
  artWmc add createIndicatingAjaxLink("suppNameLink", linkMap)
  artWmc add createIndicatingAjaxLink("promoLink", linkMap)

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
          case ("sgLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.sgNr < a2.sgNr) true else false
          case ("sgLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.sgNr > a2.sgNr) true else false
       
            case ("merchGrp") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,ms.comsOrdNUm) == 0 ) if (a1.avg.compareTo(a2.avg)<0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,ms.comsOrdNUm) < 0) true
            else  false
            

            case ("merchGrp") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,ms.comsOrdNUm) == 0 ) if (a1.avg.compareTo(a2.avg)>0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,ms.comsOrdNUm) > 0) true
            else false
          
          case ("artNoLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.art < a2.art) true else false
          case ("artNoLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.art > a2.art) true else false
          case ("varNoLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.variant < a2.variant) true else false
          case ("varNoLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.variant > a2.variant) true else false
          case ("bundleNoLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.gebi < a2.gebi) true else false
          case ("bundleNoLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.gebi > a2.gebi) true else false
          case ("artDescLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => {
            if (a1.artDesc == null) true else if (a2.artDesc == null) false else if (a1.artDesc < a2.artDesc) true else false
          }
          case ("artDescLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => {
            if (a1.artDesc == null) false else if (a2.artDesc == null) true else if (a1.artDesc > a2.artDesc) true else false
          }

          case ("sortTextLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => {
            if (a1.sortText == null) true else if (a2.sortText == null) false else if (a1.sortText < a2.sortText) true else false
          }
          case ("sortTextLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => {
            if (a1.sortText == null) false else if (a2.sortText == null) true else if (a1.sortText > a2.sortText) true else false
          }

          case ("sizeTextLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => {
            if (a1.sizeText == null) true else if (a2.sizeText == null) false else if (a1.sizeText < a2.sizeText) true else false
          }
          case ("sizeTextLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => {
            if (a1.sizeText == null) false else if (a2.sizeText == null) true else if (a1.sizeText > a2.sizeText) true else false
          }

          case ("subSysLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.subSysNo < a2.subSysNo) true else false
          case ("subSysLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.subSysNo > a2.subSysNo) true else false
          case ("cbbLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.cbb < a2.cbb) true else false
          case ("cbbLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.cbb > a2.cbb) true else false

          case ("ptLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.packingType < a2.packingType) true else false
          case ("ptLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.packingType > a2.packingType) true else false

          
          case ("blockingCodeLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => {
            if (a1.artBlockingCode == null) true else if (a2.artBlockingCode == null) false else if (a1.artBlockingCode < a2.artBlockingCode) true else false
          }
          case ("blockingCodeLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => {
            if (a1.artBlockingCode == null) false else if (a2.artBlockingCode == null) true else if (a1.artBlockingCode > a2.artBlockingCode) true else false
          }          
          
          
          case ("ufmOrdPriceLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.ufmOrdPrice < a2.ufmOrdPrice) true else false
          case ("ufmOrdPriceLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.ufmOrdPrice > a2.ufmOrdPrice) true else false
          case ("updStatusLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => {
            if (a1.distUpdStatus == null) true else if (a2.distUpdStatus == null) false else if (a1.distUpdStatus < a2.distUpdStatus) true else false
          }
          case ("updStatusLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => {
            if (a1.distUpdStatus == null) false else if (a2.distUpdStatus == null) true else if (a1.distUpdStatus > a2.distUpdStatus) true else false
          }
          case ("ordNoLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.ordNo < a2.ordNo) true else false
          case ("ordNoLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.ordNo > a2.ordNo) true else false

          case ("ordStatusLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => {
            if (a1.distOrdStatus == null) true else if (a2.distOrdStatus == null) false else if (a1.distOrdStatus < a2.distOrdStatus) true else false
          }
          case ("ordStatusLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => {
            if (a1.distOrdStatus == null) false else if (a2.distOrdStatus == null) true else if (a1.distOrdStatus > a2.distOrdStatus) true else false
          }
          case ("dcDelDayLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) =>
            ((Option(a1.stocDelDay).getOrElse(new Date())).compareTo(Option(a2.stocDelDay).getOrElse(new Date()))) > 0
          case ("dcDelDayLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) =>
            ((Option(a2.stocDelDay).getOrElse(new Date())).compareTo(Option(a1.stocDelDay).getOrElse(new Date()))) > 0

          case ("delDayLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) =>
            ((Option(a1.distDelDay).getOrElse(new Date())).compareTo(Option(a2.distDelDay).getOrElse(new Date()))) > 0
          case ("delDayLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) =>
            ((Option(a2.distDelDay).getOrElse(new Date())).compareTo(Option(a1.distDelDay).getOrElse(new Date()))) > 0

          case ("distOrdDayLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) =>
            ((Option(a1.distOrdDay).getOrElse(new Date())).compareTo(Option(a2.distOrdDay).getOrElse(new Date()))) > 0
          case ("distOrdDayLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) =>
            ((Option(a2.distOrdDay).getOrElse(new Date())).compareTo(Option(a1.distOrdDay).getOrElse(new Date()))) > 0

          case ("currDistLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.currDistQty < a2.currDistQty) true else false
          case ("currDistLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.currDistQty > a2.currDistQty) true else false

          case ("ordQtyLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.ordQty < a2.ordQty) true else false
          case ("ordQtyLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.ordQty > a2.ordQty) true else false

          case ("grQtyLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.phyQty.getOrElse(0f) < a2.phyQty.getOrElse(0f)) true else false
          case ("grQtyLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.phyQty.getOrElse(0f) > a2.phyQty.getOrElse(0f)) true else false
          
          case ("distQtyLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.distQty < a2.distQty) true else false
          case ("distQtyLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.distQty > a2.distQty) true else false
          case ("remQtyLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.remQty < a2.remQty) true else false
          case ("remQtyLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.remQty > a2.remQty) true else false
          case ("availQtyLnk") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.availQty < a2.availQty) true else false
          case ("availQtyLnk") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.availQty > a2.availQty) true else false

          case ("POdelDayLink") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => a1.stocDelDay.after(a2.stocDelDay)
          case ("POdelDayLink") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => a2.stocDelDay.after(a1.stocDelDay)
          case ("suppNoLink") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.suppNo < a2.suppNo) true else false
          case ("suppNoLink") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.suppNo > a2.suppNo) true else false
          case ("suppNameLink") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.suppName < a2.suppName) true else false
          case ("suppNameLink") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.suppName > a2.suppName) true else false
          case ("promoLink") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.promo < a2.promo) true else false
          case ("promoLink") => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.promo > a2.promo) true else false

             case ("blockLink") if ascendingSort => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.getIBCheck < a2.getIBCheck) true else false
          case ("blockLink")  => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => if (a1.getIBCheck > a2.getIBCheck) true else false
          case _ => (a1: OMSDArticleEntity, a2: OMSDArticleEntity) => true
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        def quantitySortAndFilter(predicate: OMSDArticleEntity => Boolean) {
          _masterList.appendAll(masterList.filter(predicate).sortWith(sortingAlg))
          _masterList.appendAll(masterList.filterNot(predicate))
        }
        this.getId() match {
          case ("ordQtyLnk") => quantitySortAndFilter(omsdArticleEntity => omsdArticleEntity.ordQty != 0)
          case _ => _masterList.appendAll(masterList.sortWith(sortingAlg))
        }

        /* tell the AJAX request target to render the container anew */
        target.add(artWmc)
        //target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick

    } //end of MSIndicatingAjaxLink

     
    //to set user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)
   
    msiAjaxLink.setOutputMarkupId(true)
    /*On screen load  the following columns are made in-visible id.equalsIgnoreCase("sortTextLnk") || id.equalsIgnoreCase("artDescLnk") ||  */
    if (id.equalsIgnoreCase("suppNameLink") || id.equalsIgnoreCase("ufmOrdPriceLnk") || id.equalsIgnoreCase("distOrdDayLnk")
      || id.equalsIgnoreCase("POdelDayLink") || id.equalsIgnoreCase("suppNameLink")) msiAjaxLink.setVisible(false)

    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  val ajaxSelAllCBFunct = (target: AjaxRequestTarget) => {}

  /* To create the article list data view */
  var ldv = new ListDataProvider[OMSDArticleEntity](_masterList)
  var artDataView = new DataView[OMSDArticleEntity]("artList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[OMSDArticleEntity]) {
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

      /* If order status is non empty then only user can select the check box */
      var cbSelectMSCompSettings = (MSCompSettings(() => true,
        () => (!artEnty.distOrdStatus.isEmpty() && artEnty.changeType != StateChangeType.DELETE && !artEnty.distOrdStatus.equals(STATUS_EPR)
          && !artEnty.distOrdStatus.equals(STATUS_NEW)  && !artEnty.artStatus.equals(STATUS_CLO) 
          && !artEnty.distUpdStatus.equals(STATUS_PRE_DEL) && !artEnty.distUpdStatus.equals(STATUS_DEL)
          && ( artEnty.distDelDay.compareTo(new Date()) >= 0 || DateUtil.isSameDay(new Date(), artEnty.distDelDay) )
        )))
      val cbSelect = MSAjaxCheckBox("artSelect", VarModel(artEnty.isSelected, artEnty.isSelected_=), ajaxSelAllCBFunct, rowWmc)(cbSelectMSCompSettings)

      var sg = getMSLabel("sg", VarModel(if(artEnty.sgNr==0)"" else artEnty.sgNr), artEnty)
      var merchGrp = getMSLabel("merchGrp", VarModel(artEnty.merchGrp), artEnty)
      var artNo = getMSLabel("artNo", VarModel(artEnty.art), artEnty)
      var varNo = getMSLabel("varNo", VarModel(artEnty.variant), artEnty)
      var bundleNo = getMSLabel("bundleNo", VarModel(artEnty.gebi), artEnty)
      var artDesc = getMSLabel("artDesc", VarModel(artEnty.artDesc), artEnty)
      var sortText = getMSLabel("sortText", VarModel(artEnty.sortText), artEnty)
      var sizeText = getMSLabel("sizeText", VarModel(artEnty.sizeText), artEnty)
      var subSys = getMSLabel("subSys", VarModel(if(artEnty.subSysNo==0)"" else artEnty.subSysNo), artEnty)
      var cbb = getMSLabel("cbb", VarModel(artEnty.cbb), artEnty) 
      var packingType = getMSLabel("packingType", VarModel(artEnty.packingType), artEnty) 
       
    
      
      var ufmOrdPrice = getMSFloatLabel("ufmOrdPrice", VarModel(artEnty.ufmOrdPrice), 4, artEnty)

      var updStatus = getMSLabel("updStatus", VarModel(artEnty.distUpdStatus), artEnty)
      var ordNo = getMSLabel("ordNo", VarModel(artEnty.ordNo), artEnty)
      var ordStatus = getMSLabel("ordStatus", VarModel(artEnty.distOrdStatus), artEnty)
      var dcDelDay = getMSLabel("dcDelDay", VarModel(DateUtil.formatDate(artEnty.stocDelDay)), artEnty)

      val isDelDayEnabled = (ms.isValiduser && (artEnty.distDelDay.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), artEnty.distDelDay) && !STATUS_GRE.equals(artEnty.distOrdStatus)))
          && artEnty.distBestellTyp != "BBST" && ms.isBacktoStockView
          && !(artEnty.distUpdStatus == RootAppConstants.STATUS_DEL ||  artEnty.distUpdStatus == RootAppConstants.STATUS_PRE_DEL ||artEnty.distUpdStatus == RootAppConstants.STATUS_EPR) &&(artEnty.distOrdStatus == RootAppConstants.STATUS_EXP))
          
      var delDay = MSRichDateTextField("delDay", VarModel(artEnty.distDelDay, artEnty.distDelDay_=), rowWmc)(MSCompSettings(() => true, () => isDelDayEnabled))
      /**check the delDay valid or not */
      delDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          ms.removeMsg(target)
          if (!DateUtil.isPastDate(artEnty.distDelDay)) { //need to work on validation
            checkDelDay(artEnty, target)
            if (!DateUtil.isSameDay(artEnty.orgDistDelDay, artEnty.distDelDay)) {
              artEnty.oldDistDelDay_=(artEnty.orgDistDelDay)
              ms.sdBtnPnl.artEnSaveStatus_=(true)
              val ordArtList = ms.sdArtPnl._masterList.filter(artEntity => artEntity.ordNo == artEnty.ordNo && artEntity.distBestellTyp != RootAppConstants.BBST_TYP && !(artEntity.distUpdStatus == RootAppConstants.STATUS_DEL ||  artEntity.distUpdStatus == RootAppConstants.STATUS_PRE_DEL || artEntity.distOrdStatus == RootAppConstants.STATUS_EPR))
              ordArtList.foreach(artEntity => {
                artEntity.oldDistDelDay_=(artEnty.oldDistDelDay)
                artEntity.distDelDay_=(artEnty.distDelDay)
                artEntity.changeType_=(StateChangeType.UPDATE)
              })
              target.add(artWmc)
              target.add(ms.sdBtnPnl.artwmc)
            }
          } else{ artEnty.distDelDay = artEnty.orgDistDelDay; target.add(delDay)}
        }
      })

      def checkDelDay(modalEnty: OMSDArticleEntity, target: AjaxRequestTarget) = {

        if (DateUtil.isSunday(modalEnty.distDelDay) && RootApp.isSundayDeliveryDay != "1") {
          modalEnty.distDelDay = modalEnty.orgDistDelDay
          ms.showErrorMsg(ms.getKeyVal("sunisNotDelDay"), target)
        } else if (DateUtil.isSaturday(modalEnty.distDelDay) && RootApp.isSaturdayDeliveryDay != "1") {
          modalEnty.distDelDay = modalEnty.orgDistDelDay
          ms.showErrorMsg(ms.getKeyVal("satisNotDelDay"), target)
        } else if (ms.getStockOrdNewDelDay != null && modalEnty.distDelDay.before(ms.getStockOrdNewDelDay)) {
          modalEnty.distDelDay = ms.getStockOrdNewDelDay
          ms.showInfoMsg(ms.getKeyValue("omSDDelDaynotValid", HashMap("delDay" -> RootApp.dateFormat.format(ms.getStockOrdNewDelDay))) , target)
        }else if (modalEnty.distDelDay.before(DateUtil.today)) {
          modalEnty.distDelDay = DateUtil.today
        }

        target.add(delDay)
      }

      val omEditWmc = new WebMarkupContainer("omDelDayEditWmc") {
        override protected def onConfigure() = {
          setVisibilityAllowed(!selFLEnty.get.isNewDist)
        }
      } //end of btnwmc  
      omEditWmc.setOutputMarkupId(true)
      omEditWmc.setOutputMarkupPlaceholderTag(true)

      val oldDelDayValue = if (artEnty.oldDistDelDay != null) DateUtil.formatDate(artEnty.oldDistDelDay) else ""
      var oldDelDay = getMSLabel("oldDelDay", VarModel(oldDelDayValue), artEnty)
      omEditWmc.add(oldDelDay)

      var distOrdDay = getMSLabel("distOrdDay", VarModel(DateUtil.formatDate(artEnty.distOrdDay)), artEnty)

      /*val grQtyTmp = if( artEnty.phyQty != None ) artEnty.phyQty.get else ""
      var grQty    = getMSLabel("grQty", VarModel(grQtyTmp), artEnty)*/

      var ordQty = getMSFloatLabel("ordQty", VarModel(artEnty.ordQty), 2, artEnty)
      var grQty = getMSLabel("grQty", VarModel(if (artEnty.phyQty == None) "" else UFMUtils.RoundFloatOption(artEnty.phyQty, 2)), artEnty)
      var distQty = getMSFloatLabel("distQty", VarModel(artEnty.distQty), 2, artEnty)
      var remQty = getMSFloatLabel("remQty", VarModel(artEnty.remQty), 2, artEnty)
      var availQty = getMSFloatLabel("availQty", VarModel(artEnty.availQty), 2, artEnty)

      var stoDelDay = getMSLabel("POdelDay", VarModel(DateUtil.formatDate(artEnty.stocDelDay)), artEnty)
      var suppNo = getMSLabel("suppNo", VarModel(artEnty.suppNo), artEnty)
      var suppName = getMSLabel("suppName", VarModel(artEnty.suppName), artEnty)
      var promo = getMSLabel("promo", VarModel(artEnty.promo), artEnty)

      rowWmc.add(sg.setVisible(linkMap.get("sgLnk").get.isVisible))
      rowWmc.add(merchGrp.setVisible(linkMap.get("merchGrp").get.isVisible))
      rowWmc.add(artNo.setVisible(linkMap.get("artNoLnk").get.isVisible))
      rowWmc.add(varNo.setVisible(linkMap.get("varNoLnk").get.isVisible))
      rowWmc.add(bundleNo.setVisible(linkMap.get("bundleNoLnk").get.isVisible))
      rowWmc.add(subSys.setVisible(linkMap.get("subSysLnk").get.isVisible))
      rowWmc.add(artDesc.setVisible(linkMap.get("artDescLnk").get.isVisible))
      rowWmc.add(sortText.setVisible(linkMap.get("sortTextLnk").get.isVisible))
      rowWmc.add(sizeText.setVisible(linkMap.get("sizeTextLnk").get.isVisible))

      rowWmc.add(cbb.setVisible(linkMap.get("cbbLnk").get.isVisible))
      rowWmc.add(packingType.setVisible(linkMap.get("ptLnk").get.isVisible))
      var artBCCode=  getMSLabel("artBlockingCode", VarModel(artEnty.artBlockingCode), artEnty)
      rowWmc.add(artBCCode.setVisible(linkMap.get("blockingCodeLnk").get.isVisible)) 
       var IBCheck =  MSAjaxCheckBox("IBCheck", VarModel(artEnty.getIBCheck, artEnty.setIBCheck_=), (target: AjaxRequestTarget) => {
         
        }, rowWmc)(MSCompSettings(() => linkMap.get("blockLink").get.isVisible, () => (false)))
 rowWmc.add(IBCheck)

      var ordFactor = new MSLabel("orderFactor", VarModel(artEnty.moq))
      var ordFactorChk = new CheckBox("orderFactorChk", VarModel(artEnty.ordFactor, artEnty.ordFactor_=))
      rowWmc.add(ordFactor.setVisible(linkMap.get("ordFactorLnk").get.isVisible))
      rowWmc.add(ordFactorChk.setVisible(linkMap.get("ordFactorLnk").get.isVisible))
      
      rowWmc.add(ufmOrdPrice.setVisible(linkMap.get("ufmOrdPriceLnk").get.isVisible))
      
      rowWmc.add(ordStatus.setVisible(linkMap.get("ordStatusLnk").get.isVisible))
      rowWmc.add(ordNo.setVisible(linkMap.get("ordNoLnk").get.isVisible))
      rowWmc.add(updStatus.setVisible(linkMap.get("updStatusLnk").get.isVisible))
     
      
      rowWmc.add(dcDelDay.setVisible(linkMap.get("dcDelDayLnk").get.isVisible))
      rowWmc.add(delDay.setVisible(linkMap.get("delDayLnk").get.isVisible))
      rowWmc.add(omEditWmc.setVisible(linkMap.get("oldDelDayLnk").get.isVisible))

      rowWmc.add(distOrdDay.setVisible(linkMap.get("distOrdDayLnk").get.isVisible))

      /* Do enable disable of text field operations here */
      var currDistMSCSettings = MSCompSettings(linkMap.get("currDistLnk").get.isVisible,
        () => (ms.isValiduser && (artEnty.distDelDay.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), artEnty.distDelDay) && !STATUS_GRE.equals(artEnty.distOrdStatus))) &&
          (ms.isNewDist || ms.sdBtnPnl.canEditCurrDist || artEnty.changeType == StateChangeType.ADD) &&
          (!artEnty.distUpdStatus.equals(STATUS_PRE_DEL) && !artEnty.distUpdStatus.equals(STATUS_DEL)) && ( !artEnty.artStatus.equals(STATUS_CLO) ) &&
          ((artEnty.distUpdStatus.equals(STATUS_ADD) && artEnty.distOrdStatus.equals(STATUS_EPR)) || !artEnty.distOrdStatus.equals(STATUS_EPR))))
   if(RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1")&&(artEnty.kgPiece==1)&&(artEnty.ordFactor==true)){
     if(artEnty.currDistQty>0 && artEnty.moq>0){
      artEnty.currDistQtytemp_=(artEnty.currDistQty/artEnty.moq)
    }
    else artEnty.currDistQtytemp_=(artEnty.currDistQty)
     val currDist = textBox("currDist", VarModel(artEnty.currDistQtytemp, artEnty.currDistQtytemp_=), 2, currDistMSCSettings, artEnty, item)
     currDist.add(
        new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget) {
            setSelectionData(item)
            target.add(ms.sdBtnPnl)

          }
        })
      rowWmc.add(currDist.setVisible(linkMap.get("currDistLnk").get.isVisible))
   }else{
      val currDist = textBox("currDist", VarModel(artEnty.currDistQty, artEnty.currDistQty_=), 2, currDistMSCSettings, artEnty, item)
      currDist.add(
        new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget) {
            setSelectionData(item)
            target.add(ms.sdBtnPnl)

          }
        })
      rowWmc.add(currDist.setVisible(linkMap.get("currDistLnk").get.isVisible))
   }
      

      rowWmc.add(ordQty.setVisible(linkMap.get("ordQtyLnk").get.isVisible))
      
      rowWmc.add(grQty.setVisible(linkMap.get("grQtyLnk").get.isVisible))
      rowWmc.add(distQty.setVisible(linkMap.get("distQtyLnk").get.isVisible))
      rowWmc.add(remQty.setVisible(linkMap.get("remQtyLnk").get.isVisible))
      rowWmc.add(availQty.setVisible(linkMap.get("availQtyLnk").get.isVisible))
      rowWmc.add(stoDelDay.setVisible(linkMap.get("POdelDayLink").get.isVisible))
      
      rowWmc.add(suppNo.setVisible(linkMap.get("suppNoLink").get.isVisible))
      rowWmc.add(suppName.setVisible(linkMap.get("suppNameLink").get.isVisible))
      rowWmc.add(promo.setVisible(linkMap.get("promoLink").get.isVisible))
      

      /* To capture the selected row/object in the data view on onclick event. */
      rowWmc.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          setSelectionData(item)
          target.add(ms.sdBtnPnl)
        }
      })

      /*launch the exchange article dialog*/
      val currDistOnClick = (target: AjaxRequestTarget) => {
        log.debug("Do show store view")
        setSelectionData(item)
        target.add(ms.sdBtnPnl)
        setStoreViewData
        ms.sdBtnPnl.stEnSaveStatus_=(selArtEnty.getChangeType() != StateChangeType.NONE)
        ms.sdPnl.showStoreView(target)
      } //end of onClick
      val currDistOnError = (target: AjaxRequestTarget) => { log.debug("Do show store view,  throws an Error.") }
      var currDistImg = MSAjaxLink("currDistImg", currDistOnClick, currDistOnError)
      rowWmc.add(currDistImg.setVisible(linkMap.get("currDistLnk").get.isVisible))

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
   * To set the store view information.
   */
  def setStoreViewData(): Unit = {
    /* To set the store stock for an article, dynamically */
   // readGlue.setOpenStStock4Article(selArtEnty,true)

    var stViewData = HashMap[Int, List[OMSDStoreEntity]]()
    var dcTitle: String = ms.getSelDc + ""
    if (_masterList.nonEmpty) {
      /* Set the article title information in store view */ //omOrderNo
      storeArtTile = (ms.getKeyVal("omOrderNo") + selArtEnty.ordNo + "  " + ms.getKeyVal("artInfoArticle") + selArtEnty.art + " " + ms.getKeyVal("artInfoVar") + selArtEnty.variant + " " + ms.getKeyVal("artInfoBundle") +
        selArtEnty.gebi + " " + ms.getKeyVal("artInfoDescription") + (if (selArtEnty.artDesc == null) "" else selArtEnty.artDesc.trim))

      selArtEnty match {
        case null => {
          selArtEnty = _masterList.head;
          /**Set sales and open stock info to store entites*/
          setSalesOpenStockInfo(selArtEnty.stores, selArtEnty)
          stViewData.++=(Map(ms.getSelDc -> selArtEnty.stores.toList))
        }
        case _ => {
          /**Set sales and open stock info to store entites*/
          setSalesOpenStockInfo(selArtEnty.stores, selArtEnty)
          stViewData.++=(Map(ms.getSelDc -> selArtEnty.stores.toList))
        }
      }

      /* To prepare the title of a dc as follows   
  		 <DCNumber> / Order Factor: <MOQ of WH> || <multiple checkbox> / Rem.Stock:<Rem. Stock DC level> */
      val ordFactor = if (selArtEnty.ordFactor) "X" else " "
      dcTitle = (ms.getKeyVal("artInfoDC") + " " + ms.getSelDc + " / " + ms.getKeyVal("saOrderFactor") + ms.numFormat.format(selArtEnty.moq) + "[" + ordFactor + "]"
        + " / " + ms.getKeyVal("saRemStock") + FloatFormatter.format(selArtEnty.remQty, 2) + "         [" + ms.getKeyVal("omsdDivQty") + FloatFormatter.format(roundQtyToMoqBasedonPerc(selArtEnty.remQty,selArtEnty.moq,selArtEnty.ordFactor,selArtEnty.reqPerc), 2) + "]") //UFM-276
    } //end of empty check.

     ms.sdStPnl.storePromoList = storePromoList
    //ms.sdStPnl.setPromoData(selArtEnty.art, selArtEnty.variant, selArtEnty.gebi, DateUtil.toSqlDate(selFLEnty.get.delDayFrom))
    ms.sdStPnl.setDCData(stViewData, Map(ms.getSelDc -> dcTitle))
  } //end of setStoreViewData

  /**
   * To launch the store panel for a selected subsystem article number
   */
  def launchStorePanel(artEnty: OMSDArticleEntity): Unit = {
    try {
      /* To set the store stock for an article, dynamically */
      //readGlue.setOpenStStock4Article(artEnty,true)

      /* To set the header caption for stock details getKeyVal("")*/
      storeArtTile = (ms.getKeyVal("omOrderNo") + artEnty.ordNo + "  " + ms.getKeyVal("artInfoArticle") + artEnty.art + " " + ms.getKeyVal("artInfoVar") + artEnty.variant + " " + ms.getKeyVal("artInfoBundle") +
        artEnty.gebi + " " + ms.getKeyVal("artInfoDescription") + (if (artEnty.artDesc == null) "" else artEnty.artDesc.trim))
        
        /**Set sales and open stock info to store entites*/
        setSalesOpenStockInfo(artEnty.stores,artEnty)

      /* Prepare st view data */
      val stViewData = HashMap[Int, List[OMSDStoreEntity]]()
      stViewData.++=(Map(ms.getSelDc -> artEnty.stores.toList))
      
        /* To prepare the title of a dc as follows   
  		 <DCNumber> / Order Factor: <MOQ of WH> || <multiple checkbox> / Rem.Stock:<Rem. Stock DC level> */
      var dcTitle: String = ms.getSelDc + ""
      val ordFactor = if (artEnty.ordFactor) "X" else " "
      dcTitle = (ms.getKeyVal("artInfoDC") + " " + ms.getSelDc + " / " + ms.getKeyVal("saOrderFactor") + ms.numFormat.format(artEnty.moq) + "[" + ordFactor + "]"
        + " / " + ms.getKeyVal("saRemStock") + FloatFormatter.format(artEnty.remQty, 2) + "         [" + ms.getKeyVal("omsdDivQty") + FloatFormatter.format(roundQtyToMoqBasedonPerc(artEnty.remQty,artEnty.moq,artEnty.ordFactor,artEnty.reqPerc), 2) + "]") //UFM-276

     // ms.sdStPnl.setPromoData(artEnty.art, artEnty.variant, artEnty.gebi, DateUtil.toSqlDate(selFLEnty.get.delDayFrom))
      ms.sdStPnl.storePromoList = storePromoList
      ms.sdStPnl.setDCData(stViewData, Map(ms.getSelDc -> dcTitle))
    } catch {
      case e: Exception => {
        log.error("launchStorePanel for article (artNo, varNo, bundNo):" + artEnty.art + artEnty.variant + artEnty.gebi)
        log.error("Failed to launch the store panel:" ,e)
      } //end of case  		
    } //end of try
  } //end of launchStorePanel

  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: OMSDArticleEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = {
        super.onConfigure()
        this.add(getAttributeModifier(entity))
      }
    }

    msLbl
  } //getMSLabel 

  /**
   * To get the getMSFloatLabel
   */
  def getMSFloatLabel(wid: String, model: IModel[Float], decPoints: Int, entity: OMSDArticleEntity): MSFloatLabel = {
    var msLbl = new MSFloatLabel(wid, model, decPoints) {
      override def onConfigure() = {
        super.onConfigure()
        this.add(getAttributeModifier(entity))
      }
    }

    msLbl
  } //getMSLabel 

  /**
   * To get the required AttributeModifier for a given OMSDArticleEntity
   */
  def getAttributeModifier(entity: OMSDArticleEntity): AttributeModifier = {
    var result: AttributeModifier = null
    entity.getChangeType match {
      case StateChangeType.DELETE => result = getRedBoldAttModifier()
      case _ => /* Nothing to do */
    } //end of change type check.

    if (result == null) {
      entity.distUpdStatus match {
        case STATUS_DEL | STATUS_PRE_DEL => result = getRedBoldAttModifier()
        case _ => /* Nothing to do */
      }

      (entity.is1StAddArtcile || entity.isAddedArticle) match {
        case true => result = getGreenBoldAttModifier()
        case _ => /* Nothing to do */
      }
    } //end of null check

    if (result == null) result = getDefaultAttModifier()
    result
  } //end of getAttributeModifier
  

  /**
   *  This method creates an ajax enabled input field
   */
  def textBox(markupid: String, model: IModel[Float], scale: Int, settings: MSCompSettings, artEnt: OMSDArticleEntity, item: Item[OMSDArticleEntity]): MSRichFloatTextField = {
    val textField = MSRichFloatTextField(markupid, model, scale)(settings);

    textField.add(new AttributeModifier("tabindex", (item.getIndex() + 1) + ""))
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    
      def onUpdate(target: AjaxRequestTarget) {
        ms.removeMsg(target)
        /* Enable save status if qty is changed, and set the UPD change type */
        ms.sdBtnPnl.artEnSaveStatus_=(true); target.add(ms.sdBtnPnl.artwmc)

        /* Commented bez, if user gives the existing qty (if x is existing qty, if user gives the same x qty again )
         * the article state change is showing UPDATE but the underlying stores are not updated, which leads to 
         * supplier communication export error */
        //artEnt.setChangeType(StateChangeType.UPDATE)

        if (markupid.equals("currDist")) {
          if(RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1")&&(artEnt.kgPiece==1)){
            if(artEnt.moq>0){
            if(artEnt.ordFactor){
              val result=ceil(artEnt.currDistQtytemp).toFloat
              artEnt.currDistQtytemp_=(result)
              val resultMoq = getOneDicimalFunction(result*artEnt.moq)
              artEnt.currDistQty_=(resultMoq)
            }
            else {
            if (artEnt.kgPiece == 1) {
               if(artEnt.currDistQty > 0 && artEnt.currDistQty < artEnt.moq){
                artEnt.currDistQty_=(artEnt.moq)
                }
               else {
                artEnt.currDistQty_=(artEnt.currDistQty)
               }
              target.add(textField)
            }
            else {
              if (artEnt.currDistQty > 0 && artEnt.currDistQty < artEnt.moq) {
              artEnt.currDistQty_=(artEnt.moq)
             }
            }
            
          }
            }
            else{
              if(artEnt.ordFactor){
                artEnt.currDistQty_=(artEnt._currDistQtytemp)
              }
              else{
              artEnt.currDistQty_=(artEnt.currDistQty)}
            }
            }
          
          else{
          /* To remove negative values */
          artEnt.currDistQty_=(abs(artEnt.currDistQty))

          /* implementing moq factor for the entered qty  */
          if (artEnt.ordFactor && artEnt.currDistQty > 0) { 
            val resultMoq = getRounded2MOQ(artEnt.currDistQty, artEnt.moq, artEnt.ordFactor)
            artEnt.currDistQty_=(resultMoq)
          } else {
            if (artEnt.currDistQty > 0 && artEnt.currDistQty < artEnt.moq) {
              artEnt.currDistQty_=(artEnt.moq)
            }
          }
          }
          
           var isDecimal=false
              if(artEnt.moq% 1 != 0){
                isDecimal=true
              }
              else{
                isDecimal=false
              }
          var boxArtCalCheck = if(isDecimal ==true && RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1") && artEnt.ordFactor == false && artEnt.kgPiece==1)true else false
          var boxArtCalCheckformoq=if(RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1") && artEnt.kgPiece==1 && artEnt.moq==0)true else false

          val calcBaseEnty = artEnt.getCalcParamEntity(artEnt.reqPerc)
          (artEnt.currDistQty > calcBaseEnty.maxDist && artEnt.currDistQty != 0) match {
            case true => {
              if(boxArtCalCheckformoq){
                var cealVal = calcBaseEnty.maxDist;
                artEnt.currDistQty_=(abs(cealVal))
              }
              else{
              var cealVal = calcBaseEnty.maxDist; val rem = cealVal % artEnt.moq
              if (rem != 0) artEnt.currDistQty_=(abs(cealVal - rem)) else artEnt.currDistQty_=(abs(cealVal))
              }
            }
            case _ => /* Nothing to do */
          } //end of > max value 
         
          

          var dist =  artEnt.currDistQty
          log.info("firsttt"+selFLEnty.get.getDistributionKey)
          log.info("seconddd"+ms.yellowPanel.modalpanel.filterEnty.isPreferredSt)
          
          
          (selFLEnty.get.getDistributionKey, ms.yellowPanel.modalpanel.filterEnty.isPreferredSt) match {
            case (true, false) | (true, true) =>
              artEnt.currDistQty_=(0f)
              artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine, reqPerc = artEnt.reqPerc, isPreferredSt = (ms.yellowPanel.modalpanel.filterEnty.isPreferredSt))
              artEnt.currDistQty_=(dist)
              artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine, reqPerc = artEnt.reqPerc, isPreferredSt = (ms.yellowPanel.modalpanel.filterEnty.isPreferredSt), isDistributionKey = selFLEnty.get.getDistributionKey)

            case (false, true) =>
              artEnt.currDistQty_=(0f)
              artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine, reqPerc = artEnt.reqPerc, isPreferredSt = (ms.yellowPanel.modalpanel.filterEnty.isPreferredSt))
              artEnt.currDistQty_=(dist)
              artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine, reqPerc = artEnt.reqPerc, isPreferredSt = (ms.yellowPanel.modalpanel.filterEnty.isPreferredSt))

            case (false, false) => artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine, reqPerc = artEnt.reqPerc, isPreferredSt = (ms.yellowPanel.modalpanel.filterEnty.isPreferredSt),isBoxArtCalCheck=boxArtCalCheck,isBoxArtCalCheckforMoq=boxArtCalCheckformoq)

          }
          
           /* if(ms.yellowPanel.modalpanel.filterEnty.isPreferredSt){
            artEnt.currDistQty_=(0f) 
            artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine,reqPerc=artEnt.reqPerc,isPreferredSt=(ms.yellowPanel.modalpanel.filterEnty.isPreferredSt))
            artEnt.currDistQty_=(dist) 
            artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine,reqPerc=artEnt.reqPerc,isPreferredSt=(ms.yellowPanel.modalpanel.filterEnty.isPreferredSt))
            }
            else{
            
            artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine,reqPerc=artEnt.reqPerc,isPreferredSt=(ms.yellowPanel.modalpanel.filterEnty.isPreferredSt))
            }*/
          
//          artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine,reqPerc=artEnt.reqPerc,isPreferredSt=(ms.yellowPanel.modalpanel.filterEnty.isPreferredSt))
        } // end of markupid check
        /*to get the current row index before adding to the target(after updating textfield value)*/
        var curIndex = item.getIndex() + 1
        target.add(artWmc)
        target.appendJavaScript("$('input[tabindex=" + (curIndex + 1) + "]').select();")

      } //end of onUpdate
    })
    
    /*if(RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1")&&(artEnt.kgPiece==1)&&(artEnt.ordFactor==true)){
    if (markupid.equals("currDist")) {
       val qty1=artEnt.currDistQty
       val result=if(artEnt.moq>0){getOneDicimalFunction(qty1/artEnt.moq).toString()} else qty1.toString()
       textField.setDefaultModelObject(result)
    }
    }*/

    if (item.getIndex() + 1 == pageSize) {
      val javaScript =
        "if(event.keyCode == 9){ " +
          abstrBehave.getCallbackScript() +
          "}"

      textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
    }

    //QC41922: Row selection and highlighting on Tab through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }" 
    textField.add(new AttributeModifier("onfocus", VarModel(js)))  
    
    textField
  } //end of textField

  /**
   * After selecting the required articles will be prepended to the existing list of articles.
   */
  def addNewArticles(newArticles: ListBuffer[OMSDArticleEntity], target: AjaxRequestTarget): Boolean = {
    var isAdded = false
    //do add article functionality
    isAdded
  } //end of createNewPuar

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", artDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) =>   {
         /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time.*/  
     ms.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      //      setProperParent(true, target)
      //      <!-- MBO201204-->
      doInitialize
      //      artWmc.add(artDataView)
      target add artWmc

      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  };
  artWmc.add(artListPager)

  /**
   * To do the selection operation
   */
  def doSelectOperation(item: Item[OMSDArticleEntity], target: AjaxRequestTarget) = {
    setSelectionData(item)
    if (doLaunchStorePanel) {
      doLaunchStorePanel = false
      launchStorePanel(selArtEnty)
    }
  } //end of doSelectOperation

  /**
   * To set the selection data, to capture the  selected article, current art index and current art index on page
   */
  def setSelectionData(item: Item[OMSDArticleEntity]) = {
    selArtEnty = item.getModelObject()
    currArtOnPaginatorIndex = item.getIndex() + 1
    currArtIndex = _masterList.indexOf(selArtEnty)
    ms.sdBtnPnl.setButtonStatus(selArtEnty.distDelDay, selArtEnty.distOrdStatus)
  } //setSelectionData

  /**
   * To get the next subsystem number
   * If next is not there, it will return -1
   */
  def getPreviousArticle(): OMSDArticleEntity = {
    var result: OMSDArticleEntity = null
    try {
      if (selArtEnty != null) {
        if (currArtIndex > 0) {
          currArtIndex = (currArtIndex - 1)
          result = _masterList.get(currArtIndex)
          setArticleTitleInfo(result)
          log.debug("Previous Selected Art No:" + result.art)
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
  def getCurrentIndexArticle: OMSDArticleEntity = {
    var result: OMSDArticleEntity = null
    try {
      if (selArtEnty != null && currArtIndex >= 0) {
        result = _masterList.get(currArtIndex)
        log.debug("Current index article: Art No:" + result.art)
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
  def getNextArticle(): OMSDArticleEntity = {
    var result: OMSDArticleEntity = null
    try {
      if (selArtEnty != null) {
        if (currArtIndex < (_masterList.size - 1)) {
          currArtIndex = (currArtIndex + 1)
          result = _masterList.get(currArtIndex)
          setArticleTitleInfo(result)
          log.debug("Next Selected Art No:" + result.art)
        }
      } //end of null check.
    } catch {
      case e: Exception => log.error("Unable to get the next article entity:" ,e)
    }
    result
  } //end of getNextArticle

  /**
   * To get the article title info, like
   * Ex: Article: <ArtNo> Var: <VarNo> Bdl.: <BdlNo> Subsys-no.: <SubsysArtNo> Descr.: <article Description> / <SortText> / <SizeText>
   */
  def setArticleTitleInfo(artEnt: OMSDArticleEntity): String = {
    if (selArtEnty != null) {
      storeArtTile = (ms.getKeyVal("artInfoArticle") + emptyStr + artEnt.art + emptyStr + ms.getKeyVal("artInfoVar") + emptyStr + artEnt.variant + emptyStr + ms.getKeyVal("artInfoBundle") +
        emptyStr + artEnt.gebi + emptyStr + ms.getKeyVal("artInfoSubSysNo") + emptyStr + artEnt.subSysNo + emptyStr + ms.getKeyVal("artInfoDescription") +
        emptyStr + artEnt.artDesc)
    }
    storeArtTile
  } //end of getArticleTitleInfo

  /**
   * For any initialization operations.
   * Do the required initialization here, after fetching the entityData
   */
  def doInitialize = {
    try {
      /* To initiate the article title for store panel header */
      storeArtTile = setArticleTitleInfo(selArtEnty)
    } catch {
      case e: Exception => log.error(" Aricle list initialization failed:" ,e)
    }
  } //end of doInitialize

  /**
   * To add the selected articles to the selected order.
   */
  def addNewArticles(selArtLi: ListBuffer[OMSDArticleEntity]) = {
    /* Prepend to the new list to the existing list of articles */
    selArtLi.foreach(ele => ele.setChangeType(StateChangeType.ADD))
    _masterList.prependAll(selArtLi)
  } //end of addNewArticles

  /**
   * To get the entity data from db/glue, based on the given criteia.
   */
  def getEntityData(isFromRefresh: Boolean = false): ListBuffer[OMSDArticleEntity] = {
    var result = ListBuffer[OMSDArticleEntity]()
    if (ms.yellowPanel.modalpanel.filterEnty.artSelect == ONLY_ORD) {
      result = readGlue.getArticles()
      result.foreach(_.evaluateCalcFields())
      result.isEmpty match {
        case true => ms.setVisibilityStatus(false)
        case _ => {
          ms.setVisibilityStatus(true);
          //Defect 40624 - Enhance store sub screens in SA, STAS and OM by helpful attributes from SQS
          if (RootApp.isUFOAttributesReq && !isFromRefresh) {
            new StoreUFOGlue().getSalesOpenStockInfo(result.groupBy(_.avg).keySet, selFLEnty.get.puar).onComplete {
              case Success(temp) => { salesOpenStockList = temp; log.debug("@@@@ salesOpenStockList Data reloaded") }
              case Failure(list) =>
            }
          }
          if (!isFromRefresh) {
            val dt = DateUtil.toSqlDate(selFLEnty.get.delDayFrom)
            new PromotionInfoGlue().getPromoStoreIds(Set.empty ++ result.groupBy(_.avg).keySet, dt).onComplete {
              case Success(x)  => storePromoSet = x
              case Failure(ex) =>
            }
          }
        }
      }
      try {

        result = result.map(ele => {
          if (ms.MoqPermap.isDefinedAt(ele.projId))
            ele.reqPerc__=(ms.MoqPermap.get(ele.projId).getOrElse(0))
          ele
        })
      } catch {
        case e: Exception => log.debug(" error occured  while  setting reqpercentage", e)
      }
    }
    result

  }
  
  /* Set the BBST Qty to zero when Delivery date change view is launched  */
  def setBBSTQtyToZero(masterList: ListBuffer[OMSDArticleEntity]) {
    val bbstRecords = masterList.filter(_.distBestellTyp == RootAppConstants.BBST_TYP)
    log.info("setBBSTQtyToZero is called for Article list size  " + bbstRecords.size)
    (bbstRecords.size > 0) match {
      case true => {
        bbstRecords.foreach(artEnt => {
          if(artEnt.currDistQty > 0){
          isBBSTQtyReset = true 
          artEnt.currDistQty_=(0)
          val calcBaseEnty = artEnt.getCalcParamEntity()
          (artEnt.currDistQty > calcBaseEnty.maxDist && artEnt.currDistQty != 0) match {
            case true => {
              var cealVal = calcBaseEnty.maxDist; val rem = cealVal % artEnt.moq
              if (rem != 0) artEnt.currDistQty_=(abs(cealVal - rem)) else artEnt.currDistQty_=(abs(cealVal))
            }
            case _ => /* Nothing to do */
          } //end of > max value 

          artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine)
          }
        })
      }
      case false =>
      /**Nothing to do*/
    }    

  }

    /**setting sales info and open stock info to store entites*/
  def setSalesOpenStockInfo(storeList: ListBuffer[OMSDStoreEntity], selArtEnty: OMSDArticleEntity) {
    var salesInfoMap = ListBuffer[StoreUFOInfoEntity]()
    storeList.foreach { stEntity =>
      {

        /**setting sales info to store entity*/
        val stSalesList = salesOpenStockList._1.filter(ele => ele.avg == selArtEnty.avg && ele.storeHierLfd == stEntity.hier_lfd)
        if (!stSalesList.isEmpty) {
          stEntity.standardSales = stSalesList.head.standardSales
          stEntity.promoSales = stSalesList.head.promoSales
          stEntity.storeStock_=(stSalesList.head.storeStock)
        }

        /**setting open stock info to store entity*/
        val stOpenOrdList = salesOpenStockList._2.filter(ele => ele.avg == selArtEnty.avg && ele.storeHierLfd == stEntity.hier_lfd)
        if (!stOpenOrdList.isEmpty) {
          stEntity.openOrdersToday_=(stOpenOrdList.filter(_.deliveryDate == DateUtil.today).foldLeft(0f)(_ + _.OrdQty))
          stEntity.openOrdersFuture_=(stOpenOrdList.filter(ele => DateUtil.isFutureDate(ele.deliveryDate)).foldLeft(0f)(_ + _.OrdQty))
        }

        storePromoSet.groupBy(_._1).get(selArtEnty.avg) match {
          case Some(x) =>
            storePromoList.clear(); x.foreach(ele => storePromoList += ele._2)
          case None => //
        }

      }
    }
  }
  
}//end of class.