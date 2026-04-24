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
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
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
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDArticleOrderEntity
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
import org.apache.wicket.markup.repeater.RepeatingView
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDArticleOrderEntity
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDArticleEntity
import net.metrosystems.ufm.common.calc.CalcRoutine
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import net.metrosystems.ufm.common.calc.ArtVarGeb

/** Companion object */
object OMSDArticleOrderPanel {
  val redCircle = new ContextRelativeResource("img/icons/red-circle.png")
  val greenCircle = new ContextRelativeResource("img/icons/green-circle.png")
}

/** Companion class */
class OMSDArticleOrderPanel(id: String, loggedInUserId: String, ms: OMScreen) extends Panel(id) {
  var masterList: ListBuffer[OMSDArticleOrderEntity] = new ListBuffer()
  var calcRoutine = new CalcRoutine()
  val selFLEnty = ms.getFilterEntity()
  if (selFLEnty == None) ms.loadPageParams;
  val readGlue = new OMSDReadGlue(selFLEnty)
  masterList.appendAll(getEntityData());

  /* Remove this additional list later */
  val _masterList: ListBuffer[OMSDArticleOrderEntity] = new ListBuffer()
  _masterList.++=:(masterList.sortBy(artEnty => (artEnty.art, artEnty.variant, artEnty.gebi)))
  val emptyStr = " "; var errMsg = ""; var errorBlurCounter = 0

      
  /* To capture the page number of Article list data view pager */
  var currArtListPage = 1
  /* Size of the page in page navigator for article list data view */
  var pageSize = 10

  /* Variables which will be used in store panel functionality like, 
   * next and previous store view navigation*/
  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1
  var doLaunchStorePanel = false
  var artSelRow = 1
  var tabIndex = 1
  var textFieldIndex = 0

  var isBBSTQtyReset = false
  
  var storePromoSet = Set[(ArtVarGeb, Int)]()
  var storePromoList = ListBuffer[Int]()

  /* This will be used in store details panel */
  var storeArtTile = ""
  var salesOpenStockList = (ListBuffer[StoreUFOInfoEntity](), ListBuffer[SQOpenOrderArticleEntity]())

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
  var selArtEnty: OMSDArticleOrderEntity = null

  /* Set the initial values if required, to any variables */
  doInitialize

  /* Set the BBST Qty to zero when Delivery date update view is launched  */
  if (ms.isBacktoStockView) setBBSTQtyToZero(_masterList)

  /* Select all articles check box component and function */
  var isAllArtsSelected = false
  MSAjaxCheckBox("selAllArticles", VarModel(isAllArtsSelected,
    (bool: Boolean) => {
      isAllArtsSelected_=(bool);
      _masterList.foreach(art => { if (art.isSelectable && !art.artStatus.equals(STATUS_CLO)) art.isSelected_=(isAllArtsSelected) else art.isSelected_=(false) })
    }),
    (target: AjaxRequestTarget) => { target add artWmc }, artWmc)(MSCompSettings(() => true, () => (ms.isFullAccess)))
    
    var isHeadchecksel= false

    val blockHeadCheck = MSAjaxCheckBox("IBCheadcheck",VarModel(isHeadchecksel, (bool: Boolean) =>
    {
      isHeadchecksel=(bool); _masterList.foreach(_.setIBCheck_=(isHeadchecksel))
    }), (target: AjaxRequestTarget) => { log.debug("headcheck" + isHeadchecksel); 
     
    target add artWmc }, artWmc)(MSCompSettings(() => linkMap.get("blockLink").get.isVisible, () => (false)))

    

  val omEditHeaderWmc = new WebMarkupContainer("omDelDayEditHeaderWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(!selFLEnty.get.isNewDist)
    }
  } //end of btnwmc  
  omEditHeaderWmc.setOutputMarkupId(true)
  omEditHeaderWmc.setOutputMarkupPlaceholderTag(true)
  artWmc.add(omEditHeaderWmc)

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
          case ("sgLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.sgNr < a2.sgNr) true else false
          case ("sgLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.sgNr > a2.sgNr) true else false

          case ("merchGrp") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, ms.comsOrdNUm) == 0) if (a1.avg.compareTo(a2.avg) < 0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, ms.comsOrdNUm) < 0) true
            else false

            case ("merchGrp") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, ms.comsOrdNUm) == 0) if (a1.avg.compareTo(a2.avg) > 0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, ms.comsOrdNUm) > 0) true
            else false

            case ("artNoLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.art < a2.art) true else false
          case ("artNoLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.art > a2.art) true else false
          case ("varNoLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.variant < a2.variant) true else false
          case ("varNoLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.variant > a2.variant) true else false
          case ("bundleNoLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.gebi < a2.gebi) true else false
          case ("bundleNoLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.gebi > a2.gebi) true else false
          case ("artDescLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => {
            if (a1.artDesc == null) true else if (a2.artDesc == null) false else if (a1.artDesc < a2.artDesc) true else false
          }
          case ("artDescLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => {
            if (a1.artDesc == null) false else if (a2.artDesc == null) true else if (a1.artDesc > a2.artDesc) true else false
          }

          case ("sortTextLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => {
            if (a1.sortText == null) true else if (a2.sortText == null) false else if (a1.sortText < a2.sortText) true else false
          }
          case ("sortTextLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => {
            if (a1.sortText == null) false else if (a2.sortText == null) true else if (a1.sortText > a2.sortText) true else false
          }

          case ("sizeTextLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => {
            if (a1.sizeText == null) true else if (a2.sizeText == null) false else if (a1.sizeText < a2.sizeText) true else false
          }
          case ("sizeTextLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => {
            if (a1.sizeText == null) false else if (a2.sizeText == null) true else if (a1.sizeText > a2.sizeText) true else false
          }

          case ("subSysLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.subSysNo < a2.subSysNo) true else false
          case ("subSysLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.subSysNo > a2.subSysNo) true else false
          case ("cbbLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.cbb < a2.cbb) true else false
          case ("cbbLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.cbb > a2.cbb) true else false
			
			case ("ptLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.packingType < a2.packingType) true else false
          case ("ptLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.packingType > a2.packingType) true else false

          case ("blockingCodeLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => {
            if (a1.artBlockingCode == null) true else if (a2.artBlockingCode == null) false else if (a1.artBlockingCode < a2.artBlockingCode) true else false
          }
          case ("blockingCodeLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => {
            if (a1.artBlockingCode == null) false else if (a2.artBlockingCode == null) true else if (a1.artBlockingCode > a2.artBlockingCode) true else false
          }

          case ("ufmOrdPriceLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.ufmOrdPrice < a2.ufmOrdPrice) true else false
          case ("ufmOrdPriceLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.ufmOrdPrice > a2.ufmOrdPrice) true else false
          case ("updStatusLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => {
            if (a1.distUpdStatus == null) true else if (a2.distUpdStatus == null) false else if (a1.distUpdStatus < a2.distUpdStatus) true else false
          }
          case ("updStatusLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => {
            if (a1.distUpdStatus == null) false else if (a2.distUpdStatus == null) true else if (a1.distUpdStatus > a2.distUpdStatus) true else false
          }
          case ("ordNoLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.ordNo < a2.ordNo) true else false
          case ("ordNoLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.ordNo > a2.ordNo) true else false

          /* case ("ordStatusLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => {
            if (a1.distOrdStatus == null) true else if (a2.distOrdStatus == null) false else if (a1.distOrdStatus < a2.distOrdStatus) true else false
          }
          case ("ordStatusLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => {
            if (a1.distOrdStatus == null) false else if (a2.distOrdStatus == null) true else if (a1.distOrdStatus > a2.distOrdStatus) true else false
          }
          case ("dcDelDayLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) =>
            ((Option(a1.stocDelDay).getOrElse(new Date())).compareTo(Option(a2.stocDelDay).getOrElse(new Date()))) > 0
          case ("dcDelDayLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) =>
            ((Option(a2.stocDelDay).getOrElse(new Date())).compareTo(Option(a1.stocDelDay).getOrElse(new Date()))) > 0
*/
          case ("delDayLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) =>
            ((Option(a1.distDelDay).getOrElse(new Date())).compareTo(Option(a2.distDelDay).getOrElse(new Date()))) > 0
            case ("delDayLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) =>
            ((Option(a2.distDelDay).getOrElse(new Date())).compareTo(Option(a1.distDelDay).getOrElse(new Date()))) > 0

            case ("distOrdDayLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) =>
            ((Option(a1.distOrdDay).getOrElse(new Date())).compareTo(Option(a2.distOrdDay).getOrElse(new Date()))) > 0
            case ("distOrdDayLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) =>
            ((Option(a2.distOrdDay).getOrElse(new Date())).compareTo(Option(a1.distOrdDay).getOrElse(new Date()))) > 0

            case ("currDistLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.currDistQty < a2.currDistQty) true else false
          case ("currDistLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.currDistQty > a2.currDistQty) true else false

          case ("ordQtyLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.ordQty < a2.ordQty) true else false
          case ("ordQtyLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.ordQty > a2.ordQty) true else false

          case ("grQtyLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.phyQty.getOrElse(0f) < a2.phyQty.getOrElse(0f)) true else false
          case ("grQtyLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.phyQty.getOrElse(0f) > a2.phyQty.getOrElse(0f)) true else false

          case ("distQtyLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.distQty < a2.distQty) true else false
          case ("distQtyLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.distQty > a2.distQty) true else false
          case ("remQtyLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.remQty < a2.remQty) true else false
          case ("remQtyLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.remQty > a2.remQty) true else false
          case ("availQtyLnk") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.availQty < a2.availQty) true else false
          case ("availQtyLnk") => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.availQty > a2.availQty) true else false
          
           case ("blockLink") if ascendingSort => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.getIBCheck < a2.getIBCheck) true else false
          case ("blockLink")  => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => if (a1.getIBCheck > a2.getIBCheck) true else false
         
          case _ => (a1: OMSDArticleOrderEntity, a2: OMSDArticleOrderEntity) => true
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        def quantitySortAndFilter(predicate: OMSDArticleOrderEntity => Boolean) {
          _masterList.appendAll(masterList.filter(predicate).sortWith(sortingAlg))
          _masterList.appendAll(masterList.filterNot(predicate))
        }
        this.getId() match {
          case ("ordQtyLnk") => quantitySortAndFilter(OMSDArticleOrderEntity => OMSDArticleOrderEntity.ordQty != 0)
          case _             => _masterList.appendAll(masterList.sortWith(sortingAlg))
        }

        /* tell the AJAX request target to render the container anew */
        target.add(artWmc)
         target.appendJavaScript("$('input:text:visible:enabled:first').select();")
        //target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick

    } //end of MSIndicatingAjaxLink

    //to set user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink, id, this)

    msiAjaxLink.setOutputMarkupId(true)
    /*On screen load  the following columns are made in-visible id.equalsIgnoreCase("sortTextLnk") || id.equalsIgnoreCase("artDescLnk") ||  */
    if (id.equalsIgnoreCase("suppNameLink") || id.equalsIgnoreCase("ufmOrdPriceLnk") || id.equalsIgnoreCase("distOrdDayLnk")
      || id.equalsIgnoreCase("POdelDayLink") || id.equalsIgnoreCase("suppNameLink")) msiAjaxLink.setVisible(false)

    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  val ajaxSelAllCBFunct = (target: AjaxRequestTarget) => {}

  /* To create the article list data view */
  var ldv = new ListDataProvider[OMSDArticleOrderEntity](_masterList)
  var cssClass = false
  var artDataView = new DataView[OMSDArticleOrderEntity]("artList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())
    tabIndex = _masterList.size + 1
    setTextFieldIndex(getCurrentPage().toInt)
    @Override
    def populateItem(item: Item[OMSDArticleOrderEntity]) {
      /* Reassign the page size, if user changes the page size */
      var isPageChanged = false
      if (getItemsPerPage() != pageSize) {
        tabIndex = _masterList.size + 1
        setTextFieldIndex(getCurrentPage().toInt, getItemsPerPage().toInt)
      }
      var itemsPerPage = getItemsPerPage

      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      val rowWmc = new RowWMC("rowWmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selArtEnty)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      rowWmc.setOutputMarkupId(true)
      item add rowWmc

      val artEnty = item.getModelObject()

      var sg = getMSArtLabel("sg", VarModel(if (artEnty.sgNr == 0) "" else artEnty.sgNr), artEnty)
      var merchGrp = getMSArtLabel("merchGrp", VarModel(artEnty.merchGrp), artEnty)
      var artNo = getMSArtLabel("artNo", VarModel(artEnty.art), artEnty)
      var varNo = getMSArtLabel("varNo", VarModel(artEnty.variant), artEnty)
      var bundleNo = getMSArtLabel("bundleNo", VarModel(artEnty.gebi), artEnty)
      var artDesc = getMSArtLabel("artDesc", VarModel(artEnty.artDesc), artEnty)
      var sortText = getMSArtLabel("sortText", VarModel(artEnty.sortText), artEnty)
      var sizeText = getMSArtLabel("sizeText", VarModel(artEnty.sizeText), artEnty)
      var subSys = getMSArtLabel("subSys", VarModel(if (artEnty.subSysNo == 0) "" else artEnty.subSysNo), artEnty)
      var cbb = getMSArtLabel("cbb", VarModel(artEnty.cbb), artEnty)
	   var packingType = getMSArtLabel("packingType", VarModel(artEnty.packingType), artEnty) 

      var delDay = MSRichDateTextField("delDay", VarModel(artEnty.distDelDay, artEnty.distDelDay_=), rowWmc)(MSCompSettings(() => true, () => false))

      val omEditWmc = new WebMarkupContainer("omDelDayEditWmc") {
        override protected def onConfigure() = {
          setVisibilityAllowed(!selFLEnty.get.isNewDist)
        }
      } //end of btnwmc  
      omEditWmc.setOutputMarkupId(true)
      omEditWmc.setOutputMarkupPlaceholderTag(true)
      val oldDelDayValue = if (artEnty.oldDistDelDay != null) DateUtil.formatDate(artEnty.oldDistDelDay) else ""
      var oldDelDay = getMSArtLabel("oldDelDay", VarModel(oldDelDayValue), artEnty)
      omEditWmc.add(oldDelDay)
      var distOrdDay = getMSArtLabel("distOrdDay", VarModel(DateUtil.formatDate(artEnty.distOrdDay)), artEnty)
      var availQty = getMSArticleFloatLabel("availQty", VarModel(artEnty.availQty), 2, artEnty)
      
        var IBCheck =  MSAjaxCheckBox("IBCheckOrd", VarModel(artEnty.getIBCheck, artEnty.setIBCheck_=), (target: AjaxRequestTarget) => { 
        
        }, rowWmc)(MSCompSettings(() => linkMap.get("blockLink").get.isVisible, () => (false)))
      
      var remQty = getMSArticleFloatLabel("remQty", VarModel(artEnty.getRounderRemQty), 2, artEnty)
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
      //rowWmc.add(cbb.setVisible(linkMap.get("blockingCodeLnk").get.isVisible))
      var artBCCode = getMSArtLabel("artBlockingCode", VarModel(artEnty.artBlockingCode), artEnty)
      rowWmc.add(artBCCode.setVisible(linkMap.get("blockingCodeLnk").get.isVisible))

  
      var ordFactor = new MSLabel("orderFactor", VarModel(artEnty.moq))
      var ordFactorChk = new CheckBox("orderFactorChk", VarModel(artEnty.ordFactor, artEnty.ordFactor_=))
      rowWmc.add(ordFactor.setVisible(linkMap.get("ordFactorLnk").get.isVisible))
      rowWmc.add(ordFactorChk.setVisible(linkMap.get("ordFactorLnk").get.isVisible))

      rowWmc.add(delDay.setVisible(linkMap.get("delDayLnk").get.isVisible))
      rowWmc.add(omEditWmc.setVisible(linkMap.get("oldDelDayLnk").get.isVisible))

      rowWmc.add(distOrdDay.setVisible(linkMap.get("distOrdDayLnk").get.isVisible))

      /* Do enable disable of text field operations here */
      var currDistMSCSettings = MSCompSettings(linkMap.get("currDistLnk").get.isVisible,
        () => (ms.isValiduser && (artEnty.distDelDay.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), artEnty.distDelDay) && !STATUS_GRE.equals(artEnty.distOrdStatus))) &&
          (ms.isNewDist || ms.sdBtnPnl.canEditCurrDist || artEnty.changeType == StateChangeType.ADD) &&
          (!artEnty.distUpdStatus.equals(STATUS_PRE_DEL) && !artEnty.distUpdStatus.equals(STATUS_DEL)) && (!artEnty.artStatus.equals(STATUS_CLO)) &&
          ((artEnty.distUpdStatus.equals(STATUS_ADD) && artEnty.distOrdStatus.equals(STATUS_EPR)) || !artEnty.distOrdStatus.equals(STATUS_EPR))))

      rowWmc.add(new AttributeModifier("tabindex", (_masterList.indexOf(artEnty) + 1) + ""))
        if(RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1")&&(artEnty.kgPiece==1)&&(artEnty.ordFactor==true)){
          if(artEnty.currDistQty>0 && artEnty.moq>0){
          artEnty.currDistQtytemp_=(artEnty.currDistQty/artEnty.moq)
          }
          else artEnty.currDistQtytemp_=(artEnty.currDistQty)
          val currDist = articleTextBox("currDist", VarModel(artEnty.currDistQtytemp, artEnty.currDistQtytemp_=), 2, currDistMSCSettings, artEnty, item, tabIndex)
      currDist.add(
        new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget) {
            setSelectionData(item)
            //target.add(ms.sdBtnPnl)

          }
        })
      rowWmc.add(currDist.setVisible(linkMap.get("currDistLnk").get.isVisible))
      }
      else{
      val currDist = articleTextBox("currDist", VarModel(artEnty.currDistQty, artEnty.currDistQty_=), 2, currDistMSCSettings, artEnty, item, tabIndex)
      currDist.add(
        new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget) {
            setSelectionData(item)
            //target.add(ms.sdBtnPnl)

          }
        })
      rowWmc.add(currDist.setVisible(linkMap.get("currDistLnk").get.isVisible))
      }

      rowWmc.add(availQty.setVisible(linkMap.get("availQtyLnk").get.isVisible))
	  rowWmc.add(remQty.setVisible(linkMap.get("remQtyLnk").get.isVisible))
      val supplierRV = new RepeatingView("supList")
      supplierRV.setOutputMarkupId(true)
      supplierRV.setOutputMarkupPlaceholderTag(true)
      cssClass = true
      artEnty.orderList.foreach(ele => generateSupRows(ele, item, supplierRV, rowWmc, tabIndex))
      supplierRV.setVisible(ms.yellowPanel.modalpanel.filterEnty.artSelect == RootAppConstants.ART_ORD)
      item add supplierRV

      /* To capture the selected row/object in the data view on onclick event. */
      rowWmc.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          setSelectionData(item)
          // target.add(ms.sdBtnPnl)
        }
      })

      /*launch the exchange article dialog*/
      val currDistOnClick = (target: AjaxRequestTarget) => {
        log.debug("Do show store view")
        setSelectionData(item)
        target.add(ms.sdBtnPnl)
        setStoreViewData(0)
        ms.sdBtnPnl.stEnSaveStatus_=(selArtEnty.getChangeType() != StateChangeType.NONE)
        ms.sdPnl.showStoreView(target)
      } //end of onClick
      val currDistOnError = (target: AjaxRequestTarget) => { log.debug("Do show store view,  throws an Error.") }
      var currDistImg = MSAjaxLink("currDistImg", currDistOnClick, currDistOnError)
      rowWmc.add(currDistImg.setVisible(linkMap.get("currDistLnk").get.isVisible))
      rowWmc.add(new AttributeModifier("class", "lightblue"))
      
      //rowWmc.add(new TableClickSelectionBehavior("#pageList"))
      //rowWmc.add(new TableHighlightBehavior("#pageList"))
      
      item add rowWmc
    } //end of populateItem

    def generateSupRows(artEntity: OMSDArticleEntity, item: Item[OMSDArticleOrderEntity], supRV: RepeatingView, parentRowWmc: RowWMC[_], tabindex: Int) = {
      val supList = new RowWMC(supRV.newChildId(), item)
      supList.setOutputMarkupId(true)
      supList.setOutputMarkupPlaceholderTag(true)
      supList.add(new AttributeModifier("class", getCssClass()))
      supRV.add(supList)
      val supWmc = MSWebMarkupContainer("supWmc")
      supWmc.setOutputMarkupId(true)
      supWmc.setOutputMarkupPlaceholderTag(true)
      //val artEntity = artEntity

      /* If order status is non empty then only user can select the check box */
      var cbSelectMSCompSettings = (MSCompSettings(() => true,
        () => (!artEntity.distOrdStatus.isEmpty() && artEntity.changeType != StateChangeType.DELETE && !artEntity.distOrdStatus.equals(STATUS_EPR)
          && !artEntity.distOrdStatus.equals(STATUS_NEW) && !artEntity.artStatus.equals(STATUS_CLO)
          && !artEntity.distUpdStatus.equals(STATUS_PRE_DEL) && !artEntity.distUpdStatus.equals(STATUS_DEL)
          && (artEntity.distDelDay.compareTo(new Date()) >= 0 || DateUtil.isSameDay(new Date(), artEntity.distDelDay)))))
      val cbSelect = MSAjaxCheckBox("artSelect", VarModel(artEntity.isSelected, artEntity.isSelected_=), ajaxSelAllCBFunct, supWmc)(cbSelectMSCompSettings)

      var sg = getMSLabel("sg", VarModel(if (artEntity.sgNr == 0) "" else artEntity.sgNr), artEntity)
      var merchGrp = getMSLabel("merchGrp", VarModel(artEntity.merchGrp), artEntity)
      var artNo = getMSLabel("artNo", VarModel(artEntity.art), artEntity)
      var varNo = getMSLabel("varNo", VarModel(artEntity.variant), artEntity)
      var bundleNo = getMSLabel("bundleNo", VarModel(artEntity.gebi), artEntity)
      var artDesc = getMSLabel("artDesc", VarModel(artEntity.artDesc), artEntity)
      var sortText = getMSLabel("sortText", VarModel(artEntity.sortText), artEntity)
      var sizeText = getMSLabel("sizeText", VarModel(artEntity.sizeText), artEntity)
      var subSys = getMSLabel("subSys", VarModel(if (artEntity.subSysNo == 0) "" else artEntity.subSysNo), artEntity)
      var cbb = getMSLabel("cbb", VarModel(artEntity.cbb), artEntity)
		var packingType = getMSLabel("packingType", VarModel(artEntity.packingType), artEntity)
      var ufmOrdPrice = getMSFloatLabel("ufmOrdPrice", VarModel(artEntity.ufmOrdPrice), 4, artEntity)

      var updStatus = getMSLabel("updStatus", VarModel(artEntity.distUpdStatus), artEntity)
      var ordNo = getMSLabel("ordNo", VarModel(artEntity.ordNo), artEntity)
      var ordStatus = getMSLabel("ordStatus", VarModel(artEntity.distOrdStatus), artEntity)
      var dcDelDay = getMSLabel("dcDelDay", VarModel(DateUtil.formatDate(artEntity.stocDelDay)), artEntity)


      var delDay = MSRichDateTextField("delDay", VarModel(artEntity.distDelDay, artEntity.distDelDay_=), supWmc)(MSCompSettings(() => true, () => false))
      val omEditWmc = new WebMarkupContainer("omDelDayEditWmc") {
        override protected def onConfigure() = {
          setVisibilityAllowed(!selFLEnty.get.isNewDist)
        }
      } //end of btnwmc  
      omEditWmc.setOutputMarkupId(true)
      omEditWmc.setOutputMarkupPlaceholderTag(true)

      val oldDelDayValue = if (artEntity.oldDistDelDay != null) DateUtil.formatDate(artEntity.oldDistDelDay) else ""
      var oldDelDay = getMSLabel("oldDelDay", VarModel(oldDelDayValue), artEntity)
      omEditWmc.add(oldDelDay)

      var distOrdDay = getMSLabel("distOrdDay", VarModel(DateUtil.formatDate(artEntity.distOrdDay)), artEntity)


      var ordQty = getMSFloatLabel("ordQty", VarModel(artEntity.ordQty), 2, artEntity)
      var grQty = getMSLabel("grQty", VarModel(if (artEntity.phyQty == None) "" else UFMUtils.RoundFloatOption(artEntity.phyQty, 2)), artEntity)
      var distQty = getMSFloatLabel("distQty", VarModel(artEntity.distQty), 2, artEntity)
      var remQty = getMSFloatLabel("remQty", VarModel(artEntity.remQty), 2, artEntity)
      var availQty = getMSFloatLabel("availQty", VarModel(artEntity.availQty), 2, artEntity)
      
      
      var stoDelDay = getMSLabel("POdelDay", VarModel(DateUtil.formatDate(artEntity.stocDelDay)), artEntity)
      var suppNo = getMSLabel("suppNo", VarModel(artEntity.suppNo), artEntity)
      var suppName = getMSLabel("suppName", VarModel(artEntity.suppName), artEntity)
      var promo = getMSLabel("promo", VarModel(artEntity.promo), artEntity)
      
      var IBChecksupp =  MSAjaxCheckBox("IBCheck", VarModel(artEntity.getIBCheck, artEntity.setIBCheck_=), (target: AjaxRequestTarget) => { 
         
        }, supWmc)(MSCompSettings(() => linkMap.get("blockLink").get.isVisible, () => (false)))
      supWmc.add(sg.setVisible(linkMap.get("sgLnk").get.isVisible))
      supWmc.add(merchGrp.setVisible(linkMap.get("merchGrp").get.isVisible))
      supWmc.add(artNo.setVisible(linkMap.get("artNoLnk").get.isVisible))
      supWmc.add(varNo.setVisible(linkMap.get("varNoLnk").get.isVisible))
      supWmc.add(bundleNo.setVisible(linkMap.get("bundleNoLnk").get.isVisible))
      supWmc.add(subSys.setVisible(linkMap.get("subSysLnk").get.isVisible))
      supWmc.add(artDesc.setVisible(linkMap.get("artDescLnk").get.isVisible))
      supWmc.add(sortText.setVisible(linkMap.get("sortTextLnk").get.isVisible))
      supWmc.add(sizeText.setVisible(linkMap.get("sizeTextLnk").get.isVisible))
      supWmc.add(cbb.setVisible(linkMap.get("cbbLnk").get.isVisible))
      //supWmc.add(cbb.setVisible(linkMap.get("blockingCodeLnk").get.isVisible))
	  supWmc.add(packingType.setVisible(linkMap.get("ptLnk").get.isVisible))
      var artBCCode = getMSLabel("artBlockingCode", VarModel(artEntity.artBlockingCode), artEntity)
      supWmc.add(artBCCode.setVisible(linkMap.get("blockingCodeLnk").get.isVisible))

      var ordFactor = new MSLabel("orderFactor", VarModel(artEntity.moq))
      var ordFactorChk = new CheckBox("orderFactorChk", VarModel(artEntity.ordFactor, artEntity.ordFactor_=))
      supWmc.add(ordFactor.setVisible(linkMap.get("ordFactorLnk").get.isVisible))
      supWmc.add(ordFactorChk.setVisible(linkMap.get("ordFactorLnk").get.isVisible))

      supWmc.add(ufmOrdPrice.setVisible(linkMap.get("ufmOrdPriceLnk").get.isVisible))

      supWmc.add(ordStatus.setVisible(linkMap.get("ordStatusLnk").get.isVisible))
      supWmc.add(ordNo.setVisible(linkMap.get("ordNoLnk").get.isVisible))
      supWmc.add(updStatus.setVisible(linkMap.get("updStatusLnk").get.isVisible))

      supWmc.add(dcDelDay.setVisible(linkMap.get("dcDelDayLnk").get.isVisible))
      supWmc.add(delDay.setVisible(linkMap.get("delDayLnk").get.isVisible))
      supWmc.add(omEditWmc.setVisible(linkMap.get("oldDelDayLnk").get.isVisible))

      supWmc.add(distOrdDay.setVisible(linkMap.get("distOrdDayLnk").get.isVisible))

      /* Do enable disable of text field operations here */
      var currDistMSCSettings = MSCompSettings(linkMap.get("currDistLnk").get.isVisible,
        () => (ms.isValiduser && (artEntity.distDelDay.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), artEntity.distDelDay) && !STATUS_GRE.equals(artEntity.distOrdStatus))) &&
          (ms.isNewDist || ms.sdBtnPnl.canEditCurrDist || artEntity.changeType == StateChangeType.ADD) &&
          (!artEntity.distUpdStatus.equals(STATUS_PRE_DEL) && !artEntity.distUpdStatus.equals(STATUS_DEL)) && (!artEntity.artStatus.equals(STATUS_CLO)) &&
          ((artEntity.distUpdStatus.equals(STATUS_ADD) && artEntity.distOrdStatus.equals(STATUS_EPR)) || !artEntity.distOrdStatus.equals(STATUS_EPR))))
      if(RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1")&&(artEntity.kgPiece==1)&&(artEntity.ordFactor==true)){
         if(artEntity.currDistQty>0 && artEntity.moq>0){
          artEntity.currDistQtytemp_=(artEntity.currDistQty/artEntity.moq)
          }
          else artEntity.currDistQtytemp_=(artEntity.currDistQty)
        val currDist = textBox("currDist", VarModel(artEntity.currDistQtytemp, artEntity.currDistQtytemp_=), 2, currDistMSCSettings, artEntity, item,supList, parentRowWmc, tabIndex)
      currDist.add(
        new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget) {
            setSelectionData(item)
            target.add(ms.sdBtnPnl)

          }
        })
     
      supWmc.add(currDist.setVisible(linkMap.get("currDistLnk").get.isVisible))
      }
      else{
      val currDist = textBox("currDist", VarModel(artEntity.currDistQty, artEntity.currDistQty_=), 2, currDistMSCSettings, artEntity, item,supList, parentRowWmc, tabIndex)
      currDist.add(
        new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget) {
            setSelectionData(item)
            target.add(ms.sdBtnPnl)

          }
        })
     
      supWmc.add(currDist.setVisible(linkMap.get("currDistLnk").get.isVisible))
      }

      supWmc.add(ordQty.setVisible(linkMap.get("ordQtyLnk").get.isVisible))

      supWmc.add(grQty.setVisible(linkMap.get("grQtyLnk").get.isVisible))
      supWmc.add(distQty.setVisible(linkMap.get("distQtyLnk").get.isVisible))
      supWmc.add(remQty.setVisible(linkMap.get("remQtyLnk").get.isVisible))
      supWmc.add(availQty.setVisible(linkMap.get("availQtyLnk").get.isVisible))
      supWmc.add(stoDelDay.setVisible(linkMap.get("POdelDayLink").get.isVisible))

      supWmc.add(suppNo.setVisible(linkMap.get("suppNoLink").get.isVisible))
      supWmc.add(suppName.setVisible(linkMap.get("suppNameLink").get.isVisible))
      supWmc.add(promo.setVisible(linkMap.get("promoLink").get.isVisible))

      /*launch the exchange article dialog*/
      val currDistOnClick = (target: AjaxRequestTarget) => {
        log.debug("Do show store view")
        setSelectionData(item)
        target.add(ms.sdBtnPnl)
        setStoreViewData(artEntity.ordNo)
        ms.sdBtnPnl.stEnSaveStatus_=(selArtEnty.getChangeType() != StateChangeType.NONE)
        ms.sdPnl.showStoreView(target)
      } //end of onClick
      val currDistOnError = (target: AjaxRequestTarget) => { log.debug("Do show store view,  throws an Error.") }
      var currDistImg = MSAjaxLink("currDistImg", currDistOnClick, currDistOnError)
      supWmc.add(currDistImg.setVisible(linkMap.get("currDistLnk").get.isVisible))
      item add supWmc
      supList.add(supWmc)
    }
    
     /** Row selection and highlighting on Tabbing through fields  */
     val js = "{ if ($(':focus').attr('id').indexOf('currDist')==-1 || $(':focus').attr('id').indexOf('currDist')==0) {" +
        "var element = $(':focus').parent().parent().parent().children()[0];" +
        "if (!element.classList.contains('selected')){" +
         " $('#pageList > tbody > tr').removeClass('selected');" +
          "element.className = element.className + ' selected';" +
          "$('input:text').focus(function () { $(this).select(); } );" +
         " }" +
         "}" +
       "}" 

    /**
     *  This method creates an ajax enabled input field
     */
    def textBox(markupid: String, model: IModel[Float], scale: Int, settings: MSCompSettings, artEnt: OMSDArticleEntity,
        item: Item[OMSDArticleOrderEntity], dcWmc: RowWMC[_], wmc: RowWMC[_], tabindex: Int): MSRichFloatTextField = {
      val textField = MSRichFloatTextField(markupid, model, scale)(settings);
      if(ms.yellowPanel.modalpanel.filterEnty.artSelect == RootAppConstants.ART_ORD){
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1
    }
      textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        def onUpdate(target: AjaxRequestTarget) {
          ms.removeMsg(target)
          /* Enable save status if qty is changed, and set the UPD change type */
          ms.sdBtnPnl.artEnSaveStatus_=(true); target.add(ms.sdBtnPnl.artwmc)
          if (markupid.equals("currDist")) {
            if(RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1")&&(artEnt.kgPiece==1)){
              if(artEnt.moq>0){
              if (artEnt.ordFactor){
                val result=ceil(artEnt.currDistQtytemp).toFloat
                artEnt.currDistQtytemp_=(result)
                val resultMoq = getOneDicimalFunction(result*artEnt.moq)
                artEnt.currDistQty_=(resultMoq)
              }
               else {
               if(artEnt.kgPiece==1){
                 if (artEnt.currDistQty > 0 && artEnt.currDistQty < artEnt.moq) {
                  artEnt.currDistQty_=(artEnt.moq)
                  }
                 else{
                   artEnt.currDistQty_=(artEnt.currDistQty)
                 }
               }
               else{
                if (artEnt.currDistQty > 0 && artEnt.currDistQty < artEnt.moq) {
                artEnt.currDistQty_=(artEnt.moq)
               }
               }
              }
              }
              else{
                if(artEnt.ordFactor){
                  artEnt.currDistQty_=(artEnt.currDistQtytemp)
                }
                else{
                  artEnt.currDistQty_=(artEnt.currDistQty)
                }
              }
            }
            else{
            
            /* To remove negative values */
            artEnt.currDistQty_=(abs(artEnt.currDistQty))
            //if(artEnt.remQty - artEnt.currDistQty < 0  )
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
             

            val calcBaseEnty = artEnt.getCalcParamEntity(artEnt.reqPerc)
             var isZeroMoq = if((calcBaseEnty.moq==0) && RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1") && artEnt.kgPiece==1)true else false
            
            (artEnt.currDistQty > calcBaseEnty.maxDist && artEnt.currDistQty != 0) match {
              case true => {
                var cealVal = calcBaseEnty.maxDist; val rem = cealVal % artEnt.moq
                if (rem != 0) artEnt.currDistQty_=(abs(cealVal - rem)) else artEnt.currDistQty_=(abs(cealVal))
              }
              case _ => //Nothing to do 
            } //end of > max value 

            val artOrderEnty = item.getModelObject()
            
            val previousDist = artOrderEnty.currDistQty
            artOrderEnty.currDistQty_=(artOrderEnty.orderList.foldLeft(0f)(_ + _.currDistQty))
            val currentDist = artOrderEnty.currDistQty
            if (currentDist >= previousDist)artOrderEnty.orderList.map(ele => if(artEnt.ordNo == ele.ordNo)ele.maxAllowedQty = Some(ele.currDistQty) else  ele.maxAllowedQty = Some(0))
            else artOrderEnty.orderList.map(ele => ele.maxAllowedQty = Some(ele.currDistQty))
            artOrderEnty.orderList.foreach(ele => ele.maxAllowedQty = Some(ele.currDistQty))
            artOrderEnty.currDistQty_=(0)
            artOrderEnty.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine,reqPerc=artEnt.reqPerc  ,isPreferredSt=(ms.yellowPanel.modalpanel.filterEnty.isPreferredSt), isDistributionKey = (ms.yellowPanel.modalpanel.filterEnty.getDistributionKey))
            artOrderEnty.currDistQty_=(currentDist)

            artOrderEnty.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine,reqPerc=artEnt.reqPerc  ,isPreferredSt=(ms.yellowPanel.modalpanel.filterEnty.isPreferredSt), isDistributionKey = (ms.yellowPanel.modalpanel.filterEnty.getDistributionKey),isZeroMoq=isZeroMoq,isBoxArtCalCheck=boxArtCalCheck)


          } // end of markupid check
          /*to get the current row index before adding to the target(after updating textfield value)*/
          target add artWmc
          tabIndex = _masterList.size + 1
          target.appendJavaScript("$('#pageList > tbody:nth-of-type(" + ((currArtIndex % pageSize) + 1) + ") > tr').click();")
          target.appendJavaScript("$('input[tabindex=" + (tabindex + 1) + "]').select();")

        } //end of onUpdate
      })
      
     /* if(RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1")&&(artEnt.kgPiece==1)&&(artEnt.ordFactor==true)){
       if (markupid.equals("currDist")) {
       val qty1=artEnt.currDistQty
       val result=if(artEnt.moq>0){getOneDicimalFunction(qty1/artEnt.moq).toString()} else qty1.toString()
       textField.setDefaultModelObject(result)
    }
    }*/

      //if (item.getIndex() + 1 == pageSize && markupid.equals("currDist") ) {
        if (tabIndex == _masterList.size + textFieldIndex + 1) {
        val javaScript =
          "if(event.keyCode == 9){ " +
            abstrBehave.getCallbackScript() +
            "}"

        textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
      }

      //QC41922: Row selection and highlighting on Tab through fields    
      //val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }"
      textField.add(new AttributeModifier("onfocus", VarModel(js)))

      textField
    } //end of textField

    def articleTextBox(markupid: String, model: IModel[Float], scale: Int, settings: MSCompSettings, artEnt: OMSDArticleOrderEntity, item: Item[OMSDArticleOrderEntity], tabindex: Int): MSRichFloatTextField = {
      val textField = MSRichFloatTextField(markupid, model, scale)(settings);

      textField.add(new AttributeModifier("tabindex", (tabIndex) + ""))
      tabIndex += 1
      textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        def onUpdate(target: AjaxRequestTarget) {
          ms.removeMsg(target)
          /* Enable save status if qty is changed, and set the UPD change type */
          ms.sdBtnPnl.artEnSaveStatus_=(true); target.add(ms.sdBtnPnl.artwmc)

         
          if (markupid.equals("currDist")) {
            //
            if(RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1")&&(artEnt.kgPiece==1)){
              if(artEnt.moq>0){
              if (artEnt.ordFactor){
                val result=ceil(artEnt.currDistQtytemp).toFloat
                artEnt.currDistQtytemp_=(result)
                val resultMoq = getOneDicimalFunction(result*artEnt.moq)
                artEnt.currDistQty_=(resultMoq)
              }
               else {
               if(artEnt.kgPiece==1){
                 if (artEnt.currDistQty > 0 && artEnt.currDistQty < artEnt.moq) {
                  artEnt.currDistQty_=(artEnt.moq)
                }
                 else{
                  artEnt.currDistQty_=(artEnt.currDistQty)
                 }
               }
               else{
                if (artEnt.currDistQty > 0 && artEnt.currDistQty < artEnt.moq) {
                artEnt.currDistQty_=(artEnt.moq)
                }
              }
               }
            }
              else{
                if(artEnt.ordFactor){
                  artEnt.currDistQty_=(artEnt.currDistQtytemp)
                }
                else{
                  artEnt.currDistQty_=(artEnt.currDistQty)
                }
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
             
             artEnt.orderList.map(ele => ele.maxAllowedQty = None)

            var isZeroMoq = if((artEnt.moq==0) && RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1") && artEnt.kgPiece==1)true else false
           

            val currentDist = artEnt.currDistQty
            artEnt.currDistQty_=(0)
            artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine,reqPerc=artEnt.reqPerc,isPreferredSt=(ms.yellowPanel.modalpanel.filterEnty.isPreferredSt), isDistributionKey = (ms.yellowPanel.modalpanel.filterEnty.getDistributionKey))
            artEnt.currDistQty_=(currentDist)

            artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine,reqPerc=artEnt.reqPerc,isPreferredSt=(ms.yellowPanel.modalpanel.filterEnty.isPreferredSt), isDistributionKey = (ms.yellowPanel.modalpanel.filterEnty.getDistributionKey),isZeroMoq=isZeroMoq,isBoxArtCalCheck=boxArtCalCheck)

          } // end of markupid check
          target.add(artWmc)
          tabIndex = _masterList.size + 1
          target.appendJavaScript("$('#pageList > tbody:nth-of-type(" + ((currArtIndex % pageSize) + 1) + ") > tr').click();")
          target.appendJavaScript("$('input[tabindex=" + (tabindex + 1) + "]').select();")

        } //end of onUpdate
      })
      
    /* if(RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1")&&(artEnt.kgPiece==1)&&(artEnt.ordFactor==true)){
      if (markupid.equals("currDist")) {
       val qty1=artEnt.currDistQty
       val result=if(artEnt.moq>0){getOneDicimalFunction(qty1/artEnt.moq).toString()} else qty1.toString()
       textField.setDefaultModelObject(result)
    }
    }*/
      
      if (item.getIndex() + 1 == pageSize && ms.yellowPanel.modalpanel.filterEnty.artSelect == RootAppConstants.ONLY_ART) {
        val javaScript =
          "if(event.keyCode == 9){ " +
            abstrBehave.getCallbackScript() +
            "}"

        textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
      }

      //QC41922: Row selection and highlighting on Tab through fields    
      //val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }"
      textField.add(new AttributeModifier("onfocus", VarModel(js)))

      textField
    }

  } //end of createDataView 
	/*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  artDataView.setItemsPerPage(pageSize)
  artWmc.add(artDataView)

  //  this.add(new TableClickSelectionBehavior("#pageList", "", "$(this).find('input.inputdefault').select();"))
  artWmc.add(new TableClickSelectionBehavior("#pageList"))
  artWmc.add(new TableHighlightBehavior("#pageList"))

  def getCssClass(index: Int = -1): String = {
    if (index == 0) cssClass_=(false)
    val reqCssClass = (cssClass match {
      case true  => "even"
      case false => "odd"
    }).concat((index != -1 && index == artSelRow - 1) match {
      case true  => " selected"
      case false => ""
    })
    cssClass_=(!cssClass)
    reqCssClass
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /**
   * To set the store view information.
   */
  def setStoreViewData(orderNr: Long): Unit = {
    /* To set the store stock for an article, dynamically */
   // readGlue.setOpenStStock4Article(selArtEnty,false,Some(orderNr.toString()))

    var stViewData = HashMap[Int, List[OMSDStoreEntity]]()
    var dcTitle: String = ms.getSelDc + ""
    if (_masterList.nonEmpty) {
      /* Set the article title information in store view */ //omOrderNo
      storeArtTile = (ms.getKeyVal("omOrderNo") + (if (orderNr != 0) orderNr else " ") + "  " + ms.getKeyVal("artInfoArticle") + selArtEnty.art + " " + ms.getKeyVal("artInfoVar") + selArtEnty.variant + " " + ms.getKeyVal("artInfoBundle") +
        selArtEnty.gebi + " " + ms.getKeyVal("artInfoDescription") + (if (selArtEnty.artDesc == null) "" else selArtEnty.artDesc.trim))
      var remQty = 0f
      selArtEnty match {
        case null => {
          selArtEnty = _masterList.head;
          /**Set sales and open stock info to store entites*/
          setSalesOpenStockInfo(selArtEnty.stores, selArtEnty)
          stViewData.++=(Map(ms.getSelDc -> selArtEnty.stores.toList))
        }
        case _ => {
          val storeList = selArtEnty.orderList.filter(_.ordNo == orderNr).headOption match {
            case Some(x) => { remQty = x.remQty; x.stores }
            case None    => { remQty = selArtEnty.orderList.foldLeft(0f)(_ + _.remQty);; selArtEnty.stores }
          }

          /**Set sales and open stock info to store entites*/
          setSalesOpenStockInfo(storeList, selArtEnty)
          stViewData.++=(Map(ms.getSelDc -> storeList.toList))
        }
      }

      
      /* To prepare the title of a dc as follows   
       <DCNumber> / Order Factor: <MOQ of WH> || <multiple checkbox> / Rem.Stock:<Rem. Stock DC level> */
      val ordFactor = if (selArtEnty.ordFactor) "X" else " "
      dcTitle = (ms.getKeyVal("artInfoDC") + " " + ms.getSelDc + " / " + ms.getKeyVal("saOrderFactor") + ms.numFormat.format(selArtEnty.moq) + "[" + ordFactor + "]"
        + " / " + ms.getKeyVal("saRemStock") + FloatFormatter.format(remQty, 2) + "         [" + ms.getKeyVal("omsdDivQty") + FloatFormatter.format(selArtEnty.getRounderRemQty, 2) + "]") //UFM-276
    } //end of empty check.

    ms.sdArtOrdStPnl.storePromoList = storePromoList
    //ms.sdArtOrdStPnl.setPromoData(selArtEnty.art, selArtEnty.variant, selArtEnty.gebi, DateUtil.toSqlDate(selFLEnty.get.delDayFrom))
    ms.sdArtOrdStPnl.setDCData(stViewData, Map(ms.getSelDc -> dcTitle), orderNr = orderNr)
  } //end of setStoreViewData

  /**
   * To launch the store panel for a selected subsystem article number
   */
  def launchStorePanel(artEnty: OMSDArticleOrderEntity, orderNr: Long = 0): Unit = {
    try {
      /* To set the store stock for an article, dynamically */
     // readGlue.setOpenStStock4Article(selArtEnty,false,Some(orderNr.toString()))

      /* To set the header caption for stock details getKeyVal("")*/
      storeArtTile = (ms.getKeyVal("omOrderNo") + (if (orderNr != 0) orderNr else " ") + "  " + ms.getKeyVal("artInfoArticle") + artEnty.art + " " + ms.getKeyVal("artInfoVar") + artEnty.variant + " " + ms.getKeyVal("artInfoBundle") +
        artEnty.gebi + " " + ms.getKeyVal("artInfoDescription") + (if (artEnty.artDesc == null) "" else artEnty.artDesc.trim))
      var remQty = 0f
      /* Prepare st view data */
      val stViewData = HashMap[Int, List[OMSDStoreEntity]]()
      artEnty match {
        case null => {
          selArtEnty = _masterList.head;
          /**Set sales and open stock info to store entites*/
          setSalesOpenStockInfo(selArtEnty.stores, selArtEnty)
          stViewData.++=(Map(ms.getSelDc -> selArtEnty.stores.toList))
        }
        case _ => {
          val storeList = artEnty.orderList.filter(_.ordNo == orderNr).headOption match {
            case Some(x) => { remQty = x.remQty; x.stores }
            case None    => { remQty = artEnty.orderList.foldLeft(0f)(_ + _.remQty); artEnty.stores }
          }

          /**Set sales and open stock info to store entites*/
          setSalesOpenStockInfo(storeList, artEnty)
          stViewData.++=(Map(ms.getSelDc -> storeList.toList))
        }
      }

       
      /* To prepare the title of a dc as follows   
       <DCNumber> / Order Factor: <MOQ of WH> || <multiple checkbox> / Rem.Stock:<Rem. Stock DC level> */
      var dcTitle: String = ms.getSelDc + ""
      val ordFactor = if (artEnty.ordFactor) "X" else " "
      dcTitle = (ms.getKeyVal("artInfoDC") + " " + ms.getSelDc + " / " + ms.getKeyVal("saOrderFactor") + ms.numFormat.format(artEnty.moq) + "[" + ordFactor + "]"
        + " / " + ms.getKeyVal("saRemStock") + FloatFormatter.format(remQty, 2) + "         [" + ms.getKeyVal("omsdDivQty") + FloatFormatter.format(artEnty.getRounderRemQty, 2) + "]") //UFM-276

      //ms.sdArtOrdStPnl.setPromoData(artEnty.art, artEnty.variant, artEnty.gebi, DateUtil.toSqlDate(selFLEnty.get.delDayFrom))
      ms.sdArtOrdStPnl.storePromoList = storePromoList
      ms.sdArtOrdStPnl.setDCData(stViewData, Map(ms.getSelDc -> dcTitle), orderNr = orderNr)
    } catch {
      case e: Exception => {
        log.error("launchStorePanel for article (artNo, varNo, bundNo):" + artEnty.art + artEnty.variant + artEnty.gebi)
        log.error("Failed to launch the store panel:", e)
      } //end of case     
    } //end of try
  } //end of launchStorePanel
  
  def launchStorePanel1(artEnty: OMSDArticleOrderEntity, orderNr: Long = 0): Unit = {
    try {
      /* To set the store stock for an article, dynamically */
     // readGlue.setOpenStStock4Article(selArtEnty,false,Some(orderNr.toString()))

      /* To set the header caption for stock details getKeyVal("")*/
      storeArtTile = (ms.getKeyVal("omOrderNo") + (if (orderNr != 0) orderNr else " ") + "  " + ms.getKeyVal("artInfoArticle") + artEnty.art + " " + ms.getKeyVal("artInfoVar") + artEnty.variant + " " + ms.getKeyVal("artInfoBundle") +
        artEnty.gebi + " " + ms.getKeyVal("artInfoDescription") + (if (artEnty.artDesc == null) "" else artEnty.artDesc.trim))
      var remQty = 0f
      /* Prepare st view data */
      val stViewData = HashMap[Int, List[OMSDStoreEntity]]()
      artEnty match {
        case null => {
          selArtEnty = _masterList.head;
          /**Set sales and open stock info to store entites*/
          setSalesOpenStockInfo(selArtEnty.stores, selArtEnty)
          stViewData.++=(Map(ms.getSelDc -> selArtEnty.stores.toList))
        }
        case _ => {
          val storeList = artEnty.orderList.filter(_.ordNo == orderNr).headOption match {
            case Some(x) => { remQty = x.checkRemQty; x.stores }
            case None    => { remQty = artEnty.orderList.foldLeft(0f)(_ + _.checkRemQty); artEnty.stores }
          }

          /**Set sales and open stock info to store entites*/
          setSalesOpenStockInfo(storeList, artEnty)
          stViewData.++=(Map(ms.getSelDc -> storeList.toList))
        }
      }

       
      /* To prepare the title of a dc as follows   
       <DCNumber> / Order Factor: <MOQ of WH> || <multiple checkbox> / Rem.Stock:<Rem. Stock DC level> */
      var dcTitle: String = ms.getSelDc + ""
      val ordFactor = if (artEnty.ordFactor) "X" else " "
      dcTitle = (ms.getKeyVal("artInfoDC") + " " + ms.getSelDc + " / " + ms.getKeyVal("saOrderFactor") + ms.numFormat.format(artEnty.moq) + "[" + ordFactor + "]"
        + " / " + ms.getKeyVal("saRemStock") + FloatFormatter.format(remQty, 2) + "         [" + ms.getKeyVal("omsdDivQty") + FloatFormatter.format(artEnty.getRounderOrderRemQty, 2) + "]") 

      //ms.sdArtOrdStPnl.setPromoData(artEnty.art, artEnty.variant, artEnty.gebi, DateUtil.toSqlDate(selFLEnty.get.delDayFrom))
      ms.sdArtOrdStPnl.storePromoList = storePromoList
      ms.sdArtOrdStPnl.setDCData(stViewData, Map(ms.getSelDc -> dcTitle), orderNr = orderNr)
    } catch {
      case e: Exception => {
        log.error("launchStorePanel for article (artNo, varNo, bundNo):" + artEnty.art + artEnty.variant + artEnty.gebi)
        log.error("Failed to launch the store panel:", e)
      } //end of case     
    } //end of try
  } //end of launchStorePanel1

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
   * To get the getMSArtLabel
   */
  def getMSArtLabel[T](wid: String, model: IModel[T], entity: OMSDArticleOrderEntity): MSLabel[T] = {
    var msArtLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = {
        super.onConfigure()
        this.add(getArticleAttributeModifier(entity))
      }
    }

    msArtLbl
  } //getMSLgetMSArtLabelabel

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

  def getMSArticleFloatLabel(wid: String, model: IModel[Float], decPoints: Int, entity: OMSDArticleOrderEntity): MSFloatLabel = {
    var msLbl = new MSFloatLabel(wid, model, decPoints) {
      override def onConfigure() = {
        super.onConfigure()
        this.add(getArticleAttributeModifier(entity))
      }
    }

    msLbl
  } //getMSLabel 

  /**
   * To get the required AttributeModifier for a given OMSDArticleOrderEntity
   */
  def getAttributeModifier(entity: OMSDArticleEntity): AttributeModifier = {
    var result: AttributeModifier = null
    entity.getChangeType match {
      case StateChangeType.DELETE => result = getRedBoldAttModifier()
      case _                      => /* Nothing to do */
    } //end of change type check.

    if (result == null) {
      entity.distUpdStatus match {
        case STATUS_DEL | STATUS_PRE_DEL => result = getRedBoldAttModifier()
        case _                           => /* Nothing to do */
      }

      (entity.is1StAddArtcile || entity.isAddedArticle) match {
        case true => result = getGreenBoldAttModifier()
        case _    => /* Nothing to do */
      }
    } //end of null check

    if (result == null) result = getDefaultAttModifier()
    result
  } //end of getAttributeModifier

  def getArticleAttributeModifier(entity: OMSDArticleOrderEntity): AttributeModifier = {
    var result: AttributeModifier = null
    entity.getChangeType match {
      case StateChangeType.DELETE => result = getRedBoldAttModifier()
      case _                      => /* Nothing to do */
    } //end of change type check.

    if (result == null) {
      entity.distUpdStatus match {
        case STATUS_DEL | STATUS_PRE_DEL => result = getRedBoldAttModifier()
        case _                           => /* Nothing to do */
      }

      (entity.is1StAddArtcile || entity.isAddedArticle) match {
        case true => result = getGreenBoldAttModifier()
        case _    => /* Nothing to do */
      }
    } //end of null check

    if (result == null) result = getDefaultAttModifier()
    result
  } //end of getArticleAttributeModifier

  /**
   * After selecting the required articles will be prepended to the existing list of articles.
   */
  def addNewArticles(newArticles: ListBuffer[OMSDArticleOrderEntity], target: AjaxRequestTarget): Boolean = {
    var isAdded = false
    //do add article functionality
    isAdded
  } //end of createNewPuar

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", artDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
      /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time.*/
      ms.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
      c.setVisible(s)
    },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      doInitialize
     selArtEnty = masterList.isDefinedAt(artDataView.getCurrentPage().toInt * pageSize) match {
        case true  => masterList.get(artDataView.getCurrentPage().toInt * pageSize)
        case false => log.error("Could not get the next page article"); null
      }

     tabIndex = _masterList.size + 1
     setTextFieldIndex(artDataView.getCurrentPage().toInt)
     artSelRow = 1
     target add artWmc
     target.appendJavaScript("$('input:text:visible:enabled:first').select();")
    } //end of onAjaxEvent 
  };
  artWmc.add(artListPager)

  /**
   * To do the selection operation
   */
  def doSelectOperation(item: Item[OMSDArticleOrderEntity], storeList: List[OMSDStoreEntity], target: AjaxRequestTarget) = {
    setSelectionData(item)
    if (doLaunchStorePanel) {
      doLaunchStorePanel = false
      launchStorePanel(selArtEnty)
    }
  } //end of doSelectOperation

  /**
   * To set the selection data, to capture the  selected article, current art index and current art index on page
   */
  def setSelectionData(item: Item[OMSDArticleOrderEntity]) = {
    selArtEnty = item.getModelObject()
    currArtOnPaginatorIndex = item.getIndex() + 1
    currArtIndex = _masterList.indexOf(selArtEnty)
    ms.sdBtnPnl.setButtonStatus(selArtEnty.distDelDay, selArtEnty.distOrdStatus)
  } //setSelectionData

  /**
   * To get the next subsystem number
   * If next is not there, it will return -1
   */
  def getPreviousArticle(): OMSDArticleOrderEntity = {
    var result: OMSDArticleOrderEntity = null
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
      case e: Exception => log.error("Unable to get the previous article entity:", e)
    }
    result
  } //end of getPreviousArticle

  /**
   * To get the current index article entity, this current index is managed by the
   * navigation buttons in store panel.
   */
  def getCurrentIndexArticle: OMSDArticleOrderEntity = {
    var result: OMSDArticleOrderEntity = null
    try {
      if (selArtEnty != null && currArtIndex >= 0) {
        result = _masterList.get(currArtIndex)
        log.debug("Current index article: Art No:" + result.art)
      } //end of null check.
    } catch {
      case e: Exception => log.error("Unable to get the current index article:", e)
    }
    result
  } //end of getCurrentIndexArticle 

  /**
   * To get the next subsystem number
   * If next is not there, it will return -1
   */
  def getNextArticle(): OMSDArticleOrderEntity = {
    var result: OMSDArticleOrderEntity = null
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
      case e: Exception => log.error("Unable to get the next article entity:", e)
    }
    result
  } //end of getNextArticle

  /**
   * To get the article title info, like
   * Ex: Article: <ArtNo> Var: <VarNo> Bdl.: <BdlNo> Subsys-no.: <SubsysArtNo> Descr.: <article Description> / <SortText> / <SizeText>
   */
  def setArticleTitleInfo(artEnt: OMSDArticleOrderEntity): String = {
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
      case e: Exception => log.error(" Aricle list initialization failed:", e)
    }
  } //end of doInitialize

  /**
   * To add the selected articles to the selected order.
   */
  def addNewArticles(selArtLi: ListBuffer[OMSDArticleOrderEntity]) = {
    /* Prepend to the new list to the existing list of articles */
    selArtLi.foreach(ele => ele.setChangeType(StateChangeType.ADD))
    _masterList.prependAll(selArtLi)
  } //end of addNewArticles

  /**
   * To get the entity data from db/glue, based on the given criteia.
   */
  def getEntityData(isFromRefresh: Boolean = false): ListBuffer[OMSDArticleOrderEntity] = {
     var result = ListBuffer[OMSDArticleOrderEntity]()
    if(ms.yellowPanel.modalpanel.filterEnty.artSelect != ONLY_ORD){
    result = readGlue.getOrdersForArticle()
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

    try{
      result=result.map{mele=>{
        mele.orderList=mele.orderList.map (ele => {
        if (ms.MoqPermap.isDefinedAt(ele.projId))
          ele.reqPerc__=(ms.MoqPermap.get(ele.projId).getOrElse(0))
        ele
      })
        
        mele
      }
        
      }

      result = result.map(ele => {
        if (ms.MoqPermap.isDefinedAt(ele.projId))
          ele.reqPerc__=(ms.MoqPermap.get(ele.projId).getOrElse(0))
        ele
      })
    }
    catch{
      case e:Exception=>log.debug(" error occured  while  setting reqpercentage",e)
    }
    }
    result
  }

  /* Set the BBST Qty to zero when Delivery date change view is launched  */
  def setBBSTQtyToZero(masterList: ListBuffer[OMSDArticleOrderEntity]) {
    val bbstRecords = masterList.filter(_.distBestellTyp == RootAppConstants.BBST_TYP)
    log.info("setBBSTQtyToZero is called for Article list size  " + bbstRecords.size)
    (bbstRecords.size > 0) match {
      case true => {
        bbstRecords.foreach(artEnt => {
          if (artEnt.currDistQty > 0) {
            isBBSTQtyReset = true
            artEnt.currDistQty_=(0)
            /* val calcBaseEnty = artEnt.getCalcParamEntity
          (artEnt.currDistQty > calcBaseEnty.maxDist && artEnt.currDistQty != 0) match {
            case true => {
              var cealVal = calcBaseEnty.maxDist; val rem = cealVal % artEnt.moq
              if (rem != 0) artEnt.currDistQty_=(abs(cealVal - rem)) else artEnt.currDistQty_=(abs(cealVal))

            }
            case _ =>  Nothing to do 
          } //end of > max value 
*/
            artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine)
          }
        })
      }
      case false =>
      /**Nothing to do*/
    }

  }

  /**setting sales info and open stock info to store entites*/
  def setSalesOpenStockInfo(storeList: ListBuffer[OMSDStoreEntity], selArtEnty: OMSDArticleOrderEntity) {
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

  def setTextFieldIndex(currPageNo: Int, modifiedPageSize: Int = pageSize, refArtIndex: Int = _masterList.indexOf(selArtEnty)) = {
    val tmpRefArt = refArtIndex == _masterList.indexOf(selArtEnty) match {
      case true  => currPageNo * modifiedPageSize
      case false => refArtIndex
    }
    if (_masterList.size > 0) {
      val endIndex = (_masterList.size >= (currPageNo + 1) * modifiedPageSize) match {
        case true  => (tmpRefArt + modifiedPageSize - 1)
        case false => (_masterList.size % modifiedPageSize - 1)
      }

      textFieldIndex = 0
      for (i <- tmpRefArt to endIndex) {
        _masterList.get(i).orderList.foreach(art => textFieldIndex += 1)
        textFieldIndex +=1
      }

    }
    textFieldIndex
  }

}//end of class.