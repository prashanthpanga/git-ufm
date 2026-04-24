package net.metrosystems.ufm.ordermaintenance.xdock.comp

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
import scala.math._
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.{ IModel, Model }
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.markup.html.form.CheckBox
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDStoreEntity
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.ordermaintenance.xdock.OMXDCalcRoutine
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.base.web.component.label.MSFloatLabel
import net.metrosystems.base.web.component.textfield.FloatFormatter
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDReadGlue
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.markup.ComponentTag
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.storeadlinfo.entity.StoreUFOInfoEntity
import net.metrosystems.ufm.storequantities.entity.SQOpenOrderArticleEntity
import net.metrosystems.ufm.common.util.storeadlinfo.entity.StoreUFOGlue
import scala.concurrent._
import ExecutionContext.Implicits.global
import scala.util.Success
import scala.util.Failure
import org.apache.wicket.ajax.attributes.AjaxCallListener
import net.metrosystems.base.web.component.util._
import org.apache.wicket.ajax.form.OnChangeAjaxBehavior
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import org.apache.wicket.validation.validator.PatternValidator
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import java.text.DecimalFormatSymbols
import java.util.Locale
import java.util.regex.{Matcher, Pattern}
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.markup.html.panel.FeedbackPanel
import org.apache.wicket.util.visit.IVisitor
import org.apache.wicket.util.visit.IVisit
import net.metrosystems.base.web.component.textfield.CurrencyPatternFieldValidator
import net.metrosystems.base.web.behavior.BlockingAjaxCallWithKeysListener
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import java.lang.{ Boolean => JBoolean }
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDDCEntity

/** Companion object */
object OMXDArticlePanel {}

/** Companion class, Order Maintenance article panel  */
class OMXDArticlePanel(id: String, loggedInUserId: String,ms: OMScreen) extends Panel(id) {
  var masterList: ListBuffer[OMXDArticleEntity] = new ListBuffer()

  //var canEditPrice  = false
  //var canEditOrdQty = false
  var canEditPrOrdQty = false

  
  var calcRoutine = new OMXDCalcRoutine()
  val selFLEnty = ms.getFilterEntity()
  if (selFLEnty == None) ms.loadPageParams;
  val readGlue = new OMXDReadGlue(selFLEnty)
  masterList.appendAll(getEntityData());
 /* if (!selFLEnty.get.isRushNew) {
    masterList.map { ele => (ele.ordNo, ele.distDelDay, ele.distOrdDay) }.distinct.foreach {
      ele =>
        {
          val ordNoDelday = (ele._1.toString, DateUtil.df.format(readGlue.calLeadtimeCorrDelDateForDC(selFLEnty.get.dcNo.toInt, ele._3, ele._2)))
          selFLEnty.get.dcDeldateMap.+=(ordNoDelday)
        }
    }
  }*/

  /* Remove this additional list later */
  val _masterList: ListBuffer[OMXDArticleEntity] = new ListBuffer()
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
  /* This will be used in store details panel */
  var storeArtTile = ""
  var salesOpenStockList =(ListBuffer[StoreUFOInfoEntity](),ListBuffer[SQOpenOrderArticleEntity]())
  
  var storePromoSet = Set[(ArtVarGeb, Int)]()
  var storePromoList = ListBuffer[Int]()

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


  val omEditHeaderWmc = new WebMarkupContainer("omDelDayEditHeaderWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(!selFLEnty.get.isNewDist)
    }
    
    
  } //end of btnwmc  
  omEditHeaderWmc.setOutputMarkupId(true)
  omEditHeaderWmc.setOutputMarkupPlaceholderTag(true)
  artWmc.add(omEditHeaderWmc)
  
  val omBcHeaderWmc = new WebMarkupContainer("omBCHeaderWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(selFLEnty.get.isRushType)
    }
  }
omBcHeaderWmc.setOutputMarkupId(true)
omBcHeaderWmc.setOutputMarkupPlaceholderTag(true)
artWmc.add(omBcHeaderWmc)
   var isHeadchecksel= false
    var isAllSelected = false
    
  val blockHeadCheck = MSAjaxCheckBox("IBCheadcheck",VarModel(isHeadchecksel, (bool: Boolean) =>
    {
      isHeadchecksel=(bool); _masterList.foreach(_.setIBCheck_=(isHeadchecksel))
    }), (target: AjaxRequestTarget) => { log.debug("headcheck" + isAllSelected); 
    target add artWmc }, artWmc)(MSCompSettings(() => linkMap.get("blockLink").get.isVisible, () => (false)))

    val blockHeadCheckList =_masterList.filter(_.getIBCheck == true )
    if(blockHeadCheckList.size == _masterList.size) isHeadchecksel =true else isHeadchecksel =false
  /* This attribute holds the currently selected article for which the DC information is shown
     By making it an attribute, it is possible to access it also in the DC or Store Panel */
  var selArtEnty: OMXDArticleEntity = null

  /* Set the initial values if required, to any variables */
  doInitialize

  /* Select all articles check box component and function */
  var isAllArtsSelected = false
  MSAjaxCheckBox("selAllArticles", VarModel(isAllArtsSelected,
    (bool: Boolean) => {
      isAllArtsSelected_=(bool);
      _masterList.foreach(art => { if (art.isDCLevelSelectable()) art.isSelected_=(isAllArtsSelected) else art.isSelected_=(false) })
    }),
    //UFM-578 enhancement of Web Service to TO for resend functionality
    (target: AjaxRequestTarget) =>
      {
        ms.xdBtnPnl.enableResendStatus = (_masterList.size == _masterList.filter(eleArt => eleArt.isSelected && (eleArt.dcEntities.size == eleArt.dcEntities.filter(eleDC =>
          (eleDC.distOrdStatus == RootAppConstants.STATUS_EXP && eleDC.ordStatus == RootAppConstants.STATUS_EXP && ((eleDC.getUpdStatus == RootAppConstants.STATUS_EXP) || eleDC.getUpdStatus.isEmpty() || eleDC.getUpdStatus == null))).size)).size)
        target add ms.xdBtnPnl.artwmc; target add artWmc
      }, artWmc)(MSCompSettings(() => true, () => (ms.isFullAccess)))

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
  
  omBcHeaderWmc add createIndicatingAjaxLink("blockingCodeLnk", linkMap)
   artWmc add createIndicatingAjaxLink("blockLink", linkMap)
 // artWmc add createIndicatingAjaxLink("ordFactorLnk", linkMap)
  artWmc add createIndicatingAjaxLink("moqMultipleLnk", linkMap)
  artWmc add createIndicatingAjaxLink("mmsBubpLnk", linkMap)

  artWmc add createIndicatingAjaxLink("ufmOrdPriceLnk", linkMap)
  artWmc add createIndicatingAjaxLink("ordQtyLnk", linkMap)
 // artWmc add createIndicatingAjaxLink("ordNoLnk", linkMap)
  artWmc add createIndicatingAjaxLink("delDayLnk", linkMap)
  omEditHeaderWmc add createIndicatingAjaxLink("oldDelDayLnk", linkMap)
 // artWmc add createIndicatingAjaxLink("ordStatusLnk", linkMap)
 // artWmc add createIndicatingAjaxLink("updStatusLnk", linkMap)
 // artWmc add createIndicatingAjaxLink("distOrdStatusLnk", linkMap)
  
  //omEditHeaderWmc add createIndicatingAjaxLink("orderDelDayLink", linkMap)
  
  artWmc add createIndicatingAjaxLink("suppNoLink", linkMap)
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
          case ("sgLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.sgNr < a2.sgNr) true else false
          case ("sgLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.sgNr > a2.sgNr) true else false     
          
          case ("merchGrp") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,ms.comsOrdNUm) == 0 ) if (a1.avg.compareTo(a2.avg)<0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,ms.comsOrdNUm) < 0) true
            else  false
            

            case ("merchGrp") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,ms.comsOrdNUm) == 0 ) if (a1.avg.compareTo(a2.avg)>0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,ms.comsOrdNUm) > 0) true
            else false
                   
          case ("artNoLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.art < a2.art) true else false
          case ("artNoLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.art > a2.art) true else false
          case ("varNoLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.variant < a2.variant) true else false
          case ("varNoLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.variant > a2.variant) true else false
          case ("bundleNoLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.gebi < a2.gebi) true else false
          case ("bundleNoLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.gebi > a2.gebi) true else false
          case ("artDescLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.artDesc == null) true else if (a2.artDesc == null) false else if (a1.artDesc < a2.artDesc) true else false
          }
          case ("artDescLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.artDesc == null) false else if (a2.artDesc == null) true else if (a1.artDesc > a2.artDesc) true else false
          }

          case ("sortTextLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.sortText == null) true else if (a2.sortText == null) false else if (a1.sortText < a2.sortText) true else false
          }
          case ("sortTextLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.sortText == null) false else if (a2.sortText == null) true else if (a1.sortText > a2.sortText) true else false
          }

          case ("sizeTextLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.sizeText == null) true else if (a2.sizeText == null) false else if (a1.sizeText < a2.sizeText) true else false
          }
          case ("sizeTextLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.sizeText == null) false else if (a2.sizeText == null) true else if (a1.sizeText > a2.sizeText) true else false
          }

          case ("subSysLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.subSysNo < a2.subSysNo) true else false
          case ("subSysLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.subSysNo > a2.subSysNo) true else false
          case ("cbbLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.cbb < a2.cbb) true else false
          case ("cbbLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.cbb > a2.cbb) true else false
         case ("ptLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.pt < a2.pt) true else false
          case ("ptLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.pt > a2.pt) true else false
          
          case ("blockingCodeLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.artBlockingCode == null) true else if (a2.artBlockingCode == null) false else if (a1.artBlockingCode < a2.artBlockingCode) true else false
          }
          case ("blockingCodeLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.artBlockingCode == null) false else if (a2.artBlockingCode == null) true else if (a1.artBlockingCode > a2.artBlockingCode) true else false
          }
          
            case ("blockLink") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.getIBCheck < a2.getIBCheck) true else false
          case ("blockLink")  => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.getIBCheck > a2.getIBCheck) true else false

          

          case ("mmsBubpLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.mmsBubp < a2.mmsBubp) true else false
          case ("mmsBubpLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.mmsBubp > a2.mmsBubp) true else false
          case ("ufmOrdPriceLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.ufmOrdPrice < a2.ufmOrdPrice) true else false
          case ("ufmOrdPriceLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.ufmOrdPrice > a2.ufmOrdPrice) true else false
          /*case ("updStatusLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.distUpdStatus == null) true else if (a2.distUpdStatus == null) false else if (a1.distUpdStatus < a2.distUpdStatus) true else false
          }
          case ("updStatusLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.distUpdStatus == null) false else if (a2.distUpdStatus == null) true else if (a1.distUpdStatus > a2.distUpdStatus) true else false
          }

          case ("distOrdStatusLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.distOrdStatus == null) true else if (a2.distOrdStatus == null) false else if (a1.distOrdStatus < a2.distOrdStatus) true else false
          }
          case ("distOrdStatusLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.distOrdStatus == null) false else if (a2.distOrdStatus == null) true else if (a1.distOrdStatus > a2.distOrdStatus) true else false
          }

          case ("ordNoLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.ordNo < a2.ordNo) true else false
          case ("ordNoLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.ordNo > a2.ordNo) true else false

          case ("ordStatusLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.ordStatus == null) true else if (a2.ordStatus == null) false else if (a1.ordStatus < a2.ordStatus) true else false
          }
          case ("ordStatusLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => {
            if (a1.ordStatus == null) false else if (a2.ordStatus == null) true else if (a1.ordStatus > a2.ordStatus) true else false
          }*/
          case ("delDayLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) =>
            ((Option(a1.distDelDay).getOrElse(new Date())).compareTo(Option(a2.distDelDay).getOrElse(new Date()))) > 0
            case ("delDayLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) =>
            ((Option(a2.distDelDay).getOrElse(new Date())).compareTo(Option(a1.distDelDay).getOrElse(new Date()))) > 0

            case ("ordQtyLnk") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.ordQty < a2.ordQty) true else false
          case ("ordQtyLnk") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.ordQty > a2.ordQty) true else false

          case ("suppNoLink") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.suppNo < a2.suppNo) true else false
          case ("suppNoLink") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.suppNo > a2.suppNo) true else false
          case ("suppNameLink") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.suppName < a2.suppName) true else false
          case ("suppNameLink") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.suppName > a2.suppName) true else false
          case ("promoLink") if ascendingSort => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.promo < a2.promo) true else false
          case ("promoLink") => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => if (a1.promo > a2.promo) true else false

          case _ => (a1: OMXDArticleEntity, a2: OMXDArticleEntity) => true
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        def quantitySortAndFilter(predicate: OMXDArticleEntity => Boolean) {
          _masterList.appendAll(masterList.filter(predicate).sortWith(sortingAlg))
          _masterList.appendAll(masterList.filterNot(predicate))
        }
        this.getId() match {
          case ("ordQtyLnk") => quantitySortAndFilter(omxdArticleEntity => omxdArticleEntity.ordQty != 0)
          case _ => _masterList.appendAll(masterList.sortWith(sortingAlg))
        }

        /* tell the AJAX request target to render the container anew */
        target.add(artWmc)
        target.appendJavaScript("$('input[tabindex=" + (_masterList.size + 1) + "]').select();")
        //target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick

    } //end of MSIndicatingAjaxLink

     //to set user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)

    msiAjaxLink.setOutputMarkupId(true)

    /*On screen load  the following columns are made in-visible*/
    if (id.equalsIgnoreCase("POdelDayLink")) {
      msiAjaxLink.setVisible(false)
    }
   /* if (ms.getFilterEntity().get.isRushNew && (id.equalsIgnoreCase("ordNoLnk") || id.equalsIgnoreCase("ordStatusLnk") || id.equalsIgnoreCase("updStatusLnk") || id.equalsIgnoreCase("distOrdStatusLnk") || id.equalsIgnoreCase("ordFactorLnk"))) {
      msiAjaxLink.setVisible(false)
    }*/

    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  val ajaxSelAllCBFunct = (target: AjaxRequestTarget) => { ms.xdBtnPnl.enableResendStatus = if(_masterList.filter(_.isSelected).size > 0)true else false; target add ms.xdBtnPnl.artwmc }

  /* To create the article list data view */
  var ldv = new ListDataProvider[OMXDArticleEntity](_masterList)
  var artDataView = new DataView[OMXDArticleEntity]("artList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[OMXDArticleEntity]) {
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
      var cbSelectMSCompSettings = (MSCompSettings(() => true, () => artEnty.isDCLevelSelectable()&&  ( artEnty.distDelDay.compareTo(new Date()) >= 0 || DateUtil.isSameDay(new Date(), artEnty.distDelDay) )  ))
      val cbSelect = MSAjaxCheckBox("artSelect", VarModel(artEnty.isSelected, artEnty.isSelected_=), (target: AjaxRequestTarget) => {
        //UFM-578 enhancement of Web Service to TO for resend functionality
        ms.xdBtnPnl.enableResendStatus = (artEnty.isSelected && artEnty.dcEntities.size == artEnty.dcEntities.filter(eleDC =>
          (eleDC.distOrdStatus == RootAppConstants.STATUS_EXP && (eleDC.ordStatus == RootAppConstants.STATUS_EXP || eleDC.ordStatus == RootAppConstants.STATUS_DEL) && ((eleDC.getUpdStatus == RootAppConstants.STATUS_EXP)||(eleDC.getUpdStatus == RootAppConstants.STATUS_DEL) || eleDC.getUpdStatus.isEmpty() || eleDC.getUpdStatus == null))).size)
          target add ms.xdBtnPnl.artwmc
      }, rowWmc)(cbSelectMSCompSettings)

      var sg = getMSLabel("sg", VarModel(if(artEnty.sgNr==0)"" else artEnty.sgNr ), artEnty)
      var merchGrp = getMSLabel("merchGrp", VarModel(artEnty.merchGrp), artEnty)
      var artNo = getMSLabel("artNo", VarModel(artEnty.art), artEnty)
      var varNo = getMSLabel("varNo", VarModel(artEnty.variant), artEnty)
      var bundleNo = getMSLabel("bundleNo", VarModel(artEnty.gebi), artEnty)
      var artDesc = getMSLabel("artDesc", VarModel(artEnty.artDesc), artEnty)
      var sortText = getMSLabel("sortText", VarModel(artEnty.sortText), artEnty)
      var sizeText = getMSLabel("sizeText", VarModel(artEnty.sizeText), artEnty)
      var subSys = getMSLabel("subSys", VarModel(if(artEnty.subSysNo==0)"" else artEnty.subSysNo), artEnty)
      var cbb = getMSLabel("cbb", VarModel(artEnty.cbb), artEnty)
      var pt = getMSLabel("packingType", VarModel(artEnty.pt), artEnty)
      var bc = getMSLabel("BlockingCode", VarModel(artEnty.artBlockingCode), artEnty)
      var bubp = getMSFloatLabel("bubp", VarModel(artEnty.mmsBubp), 4, artEnty)
      /*var ordStatus = getMSLabel("ordStatus", VarModel(artEnty.ordStatus), artEnty)
      var updStatus = getMSLabel("updStatus", VarModel(artEnty.distUpdStatus), artEnty)
      var distOrdStatus = getMSLabel("distOrdStatus", VarModel(artEnty.distOrdStatus), artEnty)
      var ordNo = getMSLabel("ordNo", VarModel(( artEnty.ordStatus==null || artEnty.ordStatus.equalsIgnoreCase("") ) match { case true => "";
         case false => if (readGlue.getPaxdSupList().contains(artEnty.suppNo)){ "div"}else(artEnty.ordNo + "")   }), artEnty)*/
      var delDay = getMSLabel("delDay", VarModel(DateUtil.formatDate(artEnty.distDelDay)), artEnty)

      val omNewDelDayWmc = new WebMarkupContainer("omNewDelDayWmc") {
        override protected def onConfigure() = {
          setVisibilityAllowed(selFLEnty.get.isNewDist)
        }
      } //end of btnwmc  
      omNewDelDayWmc.setOutputMarkupId(true)
      omNewDelDayWmc.setOutputMarkupPlaceholderTag(true)
      rowWmc.add(omNewDelDayWmc)

      val omEditWmc = new WebMarkupContainer("omDelDayEditWmc") {
        override protected def onConfigure() = {
          setVisibilityAllowed(!selFLEnty.get.isNewDist)
        }
      } //end of btnwmc  
      omEditWmc.setOutputMarkupId(true)
      omEditWmc.setOutputMarkupPlaceholderTag(true)
      rowWmc.add(omEditWmc)
      
       val omBcWmc = new WebMarkupContainer("omBCWmc") {
        override protected def onConfigure() = {
          setVisibilityAllowed(selFLEnty.get.isRushType)
        }
    }
    omBcWmc.setOutputMarkupId(true)
      omBcWmc.setOutputMarkupPlaceholderTag(true)
      rowWmc.add(omBcWmc)
      
       var IBCheck =  MSAjaxCheckBox("IBCheck", VarModel(artEnty.getIBCheck, artEnty.setIBCheck_=), (target: AjaxRequestTarget) => { //stockAssignArticleEntity.setIBCheck_=(stockAssignArticleEntity.getIBCheck)
        }, rowWmc)(MSCompSettings(() => linkMap.get("blockLink").get.isVisible, () => (false)))
 

      val isDelDayEnabled = (ms.isValiduser && canEditPrOrdQty && (artEnty.distDelDay.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), artEnty.distDelDay) 
          //&& !STATUS_GRE.equals(artEnty.distOrdStatus)
          && artEnty.dcEntities.filter { dc => !dc.distOrdStatus.equals(STATUS_GRE) }.size==artEnty.dcEntities.size
          )
          )
        && (!ms.xdPnl.isEPRStatusExists() || ms.xdPnl.isDATUPDStatusExists()) 
        //&& !(artEnty.distUpdStatus == RootAppConstants.STATUS_DEL || artEnty.distUpdStatus == RootAppConstants.STATUS_PRE_DEL)
        && artEnty.dcEntities.filter { dc => !(dc.getUpdStatus.equalsIgnoreCase(RootAppConstants.STATUS_DEL) || dc.getUpdStatus.equalsIgnoreCase(RootAppConstants.STATUS_PRE_DEL) ) }.size==artEnty.dcEntities.size
        )&&//(artEnty.ordStatus==RootAppConstants.ORDER_STATUS_EXP) && 
        (artEnty.dcEntities.filter { dc => dc.distOrdStatus.equals(ORDER_STATUS_EXP) }.size==artEnty.dcEntities.size)
      
      /**
       * delDayEdit Date field is disable due to this delivery day update functionality is not yet  ready in MDLS side
       *  This field will be enabled in future releases
       *  Now delivery day update is possible for only Stock orders which have no distributions
       *  to control this field enable or disable , a new C02 parameter is introduced i.e EXPORT_OM_DEL_DAY_EXT_MDLS
       */
      var delDayEdit = MSRichDateTextField("delDayEdit", VarModel(artEnty.distDelDay, artEnty.distDelDay_=), omEditWmc)(MSCompSettings(() => linkMap.get("delDayLnk").get.isVisible, () => (isDelDayEnabled && RootApp.isOMDelDayAtMDLSAllow == "J")))

      val oldDelDayValue = if (artEnty.oldStocDelDay != null) DateUtil.formatDate(artEnty.oldStocDelDay) else ""
      var oldDelDay = getMSLabel("oldDelDay", VarModel(oldDelDayValue), artEnty)
      omEditWmc.add(oldDelDay.setVisible(linkMap.get("oldDelDayLnk").get.isVisible))

      var suppNo = getMSLabel("suppNo", VarModel(artEnty.suppNo), artEnty)
      var suppName = getMSLabel("suppName", VarModel(artEnty.suppName), artEnty)
      var promo = getMSLabel("promo", VarModel(artEnty.promo), artEnty)

      rowWmc.add(sg.setVisible(linkMap.get("sgLnk").get.isVisible))
      rowWmc.add(merchGrp.setVisible(linkMap.get("merchGrp").get.isVisible))
      rowWmc.add(artNo.setVisible(linkMap.get("artNoLnk").get.isVisible))
      rowWmc.add(varNo.setVisible(linkMap.get("varNoLnk").get.isVisible))
      rowWmc.add(bundleNo.setVisible(linkMap.get("bundleNoLnk").get.isVisible))
      rowWmc.add(artDesc.setVisible(linkMap.get("artDescLnk").get.isVisible))
      rowWmc.add(sortText.setVisible(linkMap.get("sortTextLnk").get.isVisible))
      rowWmc.add(sizeText.setVisible(linkMap.get("sizeTextLnk").get.isVisible))

      rowWmc.add(subSys.setVisible(linkMap.get("subSysLnk").get.isVisible))
      rowWmc.add(cbb.setVisible(linkMap.get("cbbLnk").get.isVisible))
      rowWmc.add(pt.setVisible(linkMap.get("ptLnk").get.isVisible))
      
      omBcWmc.add(bc.setVisible(linkMap.get("blockingCodeLnk").get.isVisible))
            
      rowWmc.add(bubp.setVisible(linkMap.get("mmsBubpLnk").get.isVisible))

     // rowWmc.add(updStatus.setVisible(linkMap.get("updStatusLnk").get.isVisible))
     // rowWmc.add(distOrdStatus.setVisible(linkMap.get("distOrdStatusLnk").get.isVisible))
     // rowWmc.add(ordNo.setVisible(linkMap.get("ordNoLnk").get.isVisible))
     // rowWmc.add(ordStatus.setVisible(linkMap.get("ordStatusLnk").get.isVisible))
      omNewDelDayWmc.add(delDay.setVisible(linkMap.get("delDayLnk").get.isVisible))

      rowWmc.add(suppNo.setVisible(linkMap.get("suppNoLink").get.isVisible))
      rowWmc.add(suppName.setVisible(linkMap.get("suppNameLink").get.isVisible))
      rowWmc.add(promo.setVisible(linkMap.get("promoLink").get.isVisible))

     // var dcOrdFactor = new MSLabel("orderFactor", VarModel(artEnty.dcMoq))
     // var dcOrdFactorChk = new CheckBox("orderFactorChk", VarModel(artEnty.dcOrdFactor, artEnty.dcOrdFactor_=))
     // rowWmc.add(dcOrdFactor.setVisible(linkMap.get("ordFactorLnk").get.isVisible))
     // rowWmc.add(dcOrdFactorChk.setVisible(linkMap.get("ordFactorLnk").get.isVisible))

      var suppOrdFactor = new MSLabel("moqMultiple", VarModel(artEnty.suppMoq))
      var suppOrdFactorChk = new CheckBox("moqMultipleChk", VarModel(artEnty.suppOrdFactor, artEnty.suppOrdFactor_=))
      rowWmc.add(suppOrdFactor.setVisible(linkMap.get("moqMultipleLnk").get.isVisible))
      rowWmc.add(suppOrdFactorChk.setVisible(linkMap.get("moqMultipleLnk").get.isVisible))

      /**check the delDay valid or not */
      delDayEdit.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          ms.removeMsg(target)
          if (!DateUtil.isPastDate(artEnty.orgDistDelDay)) { //need to work on validation
            checkDelDay(artEnty, target)
			            val result=readGlue.calLeadtimeCorrDelDateForDC(selFLEnty.get.dcNo.toInt,if(selFLEnty.get.ordDay==null)DateUtil.today else selFLEnty.get.ordDay ,artEnty.distDelDay)
                 if(selFLEnty.get.dcDeldateMap.contains(artEnty.ordNo.toString)) selFLEnty.get.dcDeldateMap.update(artEnty.ordNo.toString,DateUtil.df.format(result))
            if (!DateUtil.isSameDay(artEnty.orgDistDelDay, artEnty.distDelDay)) {
              artEnty.oldStocDelDay = (artEnty.orgDistDelDay)
              ms.xdBtnPnl.artEnSaveStatus_=(true)
              val ordArtList = ms.xdArtPnl._masterList.filter(artEntity => (artEntity.ordNo == artEnty.ordNo && !(artEntity.distUpdStatus == RootAppConstants.STATUS_DEL || artEntity.distUpdStatus == RootAppConstants.STATUS_PRE_DEL)))
              ordArtList.foreach(artEntity => {
                artEntity.oldStocDelDay_=(artEnty.orgDistDelDay)
                artEntity.distDelDay_=(artEnty.distDelDay)
                artEntity.changeType_=(StateChangeType.UPDATE) 
              })           
              target.add(artWmc)
              target.add(ms.xdBtnPnl.artwmc)
            }
          } else {artEnty.distDelDay = artEnty.orgDistDelDay; target.add(delDayEdit)}
        }
      })

      def checkDelDay(modalEnty: OMXDArticleEntity, target: AjaxRequestTarget) = {

        if (DateUtil.isSunday(modalEnty.distDelDay) && RootApp.isSundayDeliveryDay != "1") {
          setArtEnty(modalEnty, modalEnty.oldStocDelDay, modalEnty.orgDistDelDay)
          ms.showErrorMsg(ms.getKeyVal("sunisNotDelDay"), target)
        } else if (DateUtil.isSaturday(modalEnty.distDelDay) && RootApp.isSaturdayDeliveryDay != "1") {
          setArtEnty(modalEnty, modalEnty.oldStocDelDay, modalEnty.orgDistDelDay)
          ms.showErrorMsg(ms.getKeyVal("satisNotDelDay"), target)
        } else if (modalEnty.distDelDay.before(DateUtil.today)) {
          setArtEnty(modalEnty, modalEnty.orgDistDelDay, DateUtil.today)
        }
        target.add(delDayEdit)
        target.add(artWmc)
      }

      def setArtEnty(modalEnty: OMXDArticleEntity, oldStocDelDay: Date, distDelDay: Date) =
      {
        val ordArtList = ms.xdArtPnl._masterList.filter(artEntity => artEntity.ordNo == modalEnty.ordNo)
        ordArtList.foreach(artEntity => {
          artEntity.oldStocDelDay_=(oldStocDelDay)
          artEntity.distDelDay_=(distDelDay)
        })
      }

      /* Do enable disable price text field operations here */
      var ufmOrdPriceMSCSettings = MSCompSettings(linkMap.get("ufmOrdPriceLnk").get.isVisible,
        () => (ms.isValiduser && (artEnty.distDelDay.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), artEnty.distDelDay) && !STATUS_GRE.equals(artEnty.distOrdStatus) )) &&
          (ms.isNewDist || canEditPrOrdQty || artEnty.changeType == StateChangeType.ADD || artEnty.distUpdStatus.equals(STATUS_ADD)) && !STATUS_WWS.equals(artEnty.getDistUpdStatus) &&
          artEnty.dcEntities.filter { x => x.distOrdStatus==STATUS_WWS }.size==0 && 
          (artEnty.isEditable(selFLEnty.get.isBbxdType))))
     
          var vModelPrice=VarModel(artEnty.ufmOrdPrice, artEnty.ufmOrdPrice_=)
      val ufmOrdPrice = textBox("ufmOrdPrice",vModelPrice , 4, ufmOrdPriceMSCSettings, artEnty, item)
      ufmOrdPrice.add(
        new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget) {
            setSelectionData(item)
            target.add(ms.xdBtnPnl)
          }
        })
        
       
      rowWmc.add(ufmOrdPrice.setVisible(linkMap.get("ufmOrdPriceLnk").get.isVisible))

      /* Do enable disable of qty text field operations here */
      var ordQtyMSCSettings = MSCompSettings(linkMap.get("ordQtyLnk").get.isVisible,
        () => (ms.isValiduser && (artEnty.distDelDay.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), artEnty.distDelDay) && !STATUS_GRE.equals(artEnty.distOrdStatus) )) &&
          (ms.isNewDist || canEditPrOrdQty || artEnty.changeType == StateChangeType.ADD || artEnty.distUpdStatus.equals(STATUS_ADD)) && !STATUS_WWS.equals(artEnty.getDistUpdStatus) &&
          artEnty.dcEntities.filter { x => x.distOrdStatus==STATUS_WWS }.size==0 && (artEnty.isEditable(selFLEnty.get.isBbxdType))))

      val ordQty = textBox("ordQty", VarModel(artEnty.ordQty, artEnty.ordQty_=), 2, ordQtyMSCSettings, artEnty, item)
      artEnty.artlevelSel=ordQty
      ordQty.add(
        new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget) {
            setSelectionData(item)
            target.add(ms.xdBtnPnl)
          }
        })
      rowWmc.add(ordQty.setVisible(linkMap.get("ordQtyLnk").get.isVisible))

      /* To capture the selected row/object in the data view on onclick event. */
      rowWmc.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          setSelectionData(item)
          target.add(ms.xdBtnPnl)

        }
      })

      /*launch the exchange article dialog*/
      val ordQtyImgOnClick = (target: AjaxRequestTarget) => {
        log.debug("Do show store view")
        setSelectionData(item)
        setStoreViewData
        ms.xdBtnPnl.stEnSaveStatus_=(selArtEnty.getChangeType() != StateChangeType.NONE)
        ms.xdPnl.showStoreView(target)
        target.add(ms.xdBtnPnl)

      }
      val ordQtyImgOnError = (target: AjaxRequestTarget) => { log.debug("Do show store view,  throws an Error.") }
      var ordQtyImg = MSAjaxLink("ordQtyImg", ordQtyImgOnClick, ordQtyImgOnError)
      rowWmc.add(ordQtyImg.setVisible(linkMap.get("ordQtyLnk").get.isVisible))
      /** To capture the selected article in the Dc data view */
     // if (selFLEnty.get.isNewDist) {
        rowWmc.add(new AjaxEventBehavior("onclick") {
          def onEvent(target: AjaxRequestTarget) {
            doSelectOperation(item, target)
          }

        })
     // }
      item add rowWmc
    } //end of populateItem
  } //end of createDataView 
/*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  artDataView.setItemsPerPage(pageSize)
  artWmc.add(artDataView)

  //  this.add(new TableClickSelectionBehavior("#pageList", "", ""))
  artWmc.add(new TableClickSelectionBehavior("#pageList"))
  artWmc.add(new TableHighlightBehavior("#pageList"))

  /**
   * To set the store view information.
   */
  def setStoreViewData(): Unit = {
    var stViewData = HashMap[Int, List[OMXDStoreEntity]]()
     val ordersWithMultipleDcs = HashMap[Long, List[OMXDStoreEntity]]()
     val dcTitlesWithMultipleOrders = new ListBuffer[(Int, String)]()
      var multipleOrdersWithDc: Boolean = false
    if ( _masterList.nonEmpty) {
      if (selArtEnty == null) selArtEnty = _masterList.head

     // readGlue.setOpenStStock4Article(selArtEnty)
      /* Set the article title information in store view */ //omOrderNo
      val suppOrdFactor = if (selArtEnty.suppOrdFactor) "X" else " "
      val selOrdNo = selArtEnty.ordNo match { case 0l => ""; case _ => selArtEnty.ordNo + "" }
      val ordTypeInfo = selArtEnty.isSplitOrder() match {
        case true => "  " + ms.getKeyVal("artInfoOrdType") + selArtEnty.ordType
        case _    => ""
      }
      storeArtTile = (ms.getKeyVal("artInfoArticle") + selArtEnty.art + " " + ms.getKeyVal("artInfoVar") + selArtEnty.variant + " " + ms.getKeyVal("artInfoBundle") +
        selArtEnty.gebi + " " + ms.getKeyVal("artInfoDescription") + (if (selArtEnty.artDesc == null) "" else selArtEnty.artDesc.trim)
        + " / " + ms.getKeyVal("moqMultiple") + ms.numFormat.format(selArtEnty.suppMoq) + "[" + suppOrdFactor + "]")
        // ms.xdStPnl.setPromoData(selArtEnty.art, selArtEnty.variant, selArtEnty.gebi, DateUtil.toSqlDate(selFLEnty.get.delDayFrom))
      ms.xdStPnl.storePromoList = storePromoList 
      selArtEnty.dcEntities.foreach(ele => {
        selArtEnty.dcEntities.count(_.dcno == ele.dcno) > 1 match {
          case true  => multipleOrdersWithDc = true
          case false =>
        }
      })
      if (multipleOrdersWithDc) {
        selArtEnty.dcEntities.foreach { seldc =>
          var dcTitle: String = seldc.dcno + ""
          /* To set the store stock for an article, dynamically */
          /**Set sales and open stock info to store entites*/
          setSalesOpenStockInfo(seldc.stEntities, selArtEnty);
          ordersWithMultipleDcs.++=(Map(seldc.distOrderNo -> seldc.stEntities.toList))
          val ordFactor = if (seldc.orderFactor) "X" else " "
          dcTitle = (ms.getKeyVal("artInfoDC") + " " + seldc.dcno + " / "+ ms.getKeyVal("omOrderNo")+ seldc.distOrderNo + " / " + ms.getKeyVal("saOrderFactor") + ms.numFormat.format(seldc.moq) + "[" + ordFactor + "]"
            + " / " + ms.getKeyVal("ordQtyLnk") + ": " + ms.numFormat.format(seldc.assQty))
          ms.xdStPnl.setDCData(stViewData, Map(seldc.distOrderNo -> dcTitle), ordersWithMultipleDcs, isMultipleOrders = multipleOrdersWithDc)
        }
      } else {
        selArtEnty.dcEntities.foreach { seldc =>
          var dcTitle: String = seldc.dcno + ""
          /* To set the store stock for an article, dynamically */
          /**Set sales and open stock info to store entites*/
          setSalesOpenStockInfo(seldc.stEntities, selArtEnty);
          stViewData.++=(Map(seldc.dcno -> seldc.stEntities.toList))
          val ordFactor = if (seldc.orderFactor) "X" else " "
          dcTitle = (ms.getKeyVal("artInfoDC") + " " + seldc.dcno + " / "+ ms.getKeyVal("omOrderNo")+ seldc.distOrderNo + " / "  + ms.getKeyVal("saOrderFactor") + ms.numFormat.format(seldc.moq) + "[" + ordFactor + "]"
            + " / " + ms.getKeyVal("ordQtyLnk") + ": " + ms.numFormat.format(seldc.assQty))

          ms.xdStPnl.setDCData(stViewData, Map(seldc.dcno.toLong -> dcTitle), ordersWithMultipleDcs)

        }
      }
    }/* else {
      var dcTitle: String = ms.getSelDc.toInt + ""
    if (_masterList.nonEmpty) {

       To set the store stock for an article, dynamically 
     // readGlue.setOpenStStock4Article(selArtEnty)

       Set the article title information in store view  //omOrderNo
      val suppOrdFactor = if (selArtEnty.suppOrdFactor) "X" else " "
      val selOrdNo = selArtEnty.ordNo match { case 0l => ""; case _ => selArtEnty.ordNo + "" }

      val ordTypeInfo = selArtEnty.isSplitOrder() match {
        case true => "  " + ms.getKeyVal("artInfoOrdType") + selArtEnty.ordType
        case _ => ""
      }

      storeArtTile = (ms.getKeyVal("omOrderNo") + selOrdNo + "  " + ms.getKeyVal("artInfoArticle") + selArtEnty.art + " " + ms.getKeyVal("artInfoVar") + selArtEnty.variant + " " + ms.getKeyVal("artInfoBundle") +
        selArtEnty.gebi + " " + ms.getKeyVal("artInfoDescription") + (if (selArtEnty.artDesc == null) "" else selArtEnty.artDesc.trim)
        + " / " + ms.getKeyVal("moqMultiple") + ms.numFormat.format(selArtEnty.suppMoq) + "[" + suppOrdFactor + "]"
        + " / " + ms.getKeyVal("ordQtyLnk") + ": " + ms.numFormat.format(selArtEnty.ordQty) + ordTypeInfo)

      selArtEnty match {
        case null => {
          selArtEnty = _masterList.head;
          *//**Set sales and open stock info to store entites*//*
          setSalesOpenStockInfo(selArtEnty.stores, selArtEnty);
          stViewData.++=(Map(ms.getSelDc.toInt -> selArtEnty.stores.toList))
        }
        case _ => {
          *//**Set sales and open stock info to store entites*//*
          setSalesOpenStockInfo(selArtEnty.stores, selArtEnty)
          stViewData.++=(Map(ms.getSelDc.toInt -> selArtEnty.stores.toList))
        }
      }

//      val divQty = getRounded2DCSuppMOQ(selArtEnty.getRoundParams()) //UFM:276
       To prepare the title of a dc as follows   
  		 <DCNumber> / Order Factor: <MOQ of WH> || <multiple checkbox> / Rem.Stock:<Rem. Stock DC level> 
      Here Div.Qty is hidden as there is no remaining quantity(as it is BBXD) and order is raised to supplier directly
      dcTitle = (ms.getKeyVal("artInfoDC") + " " + ms.getSelDc + " / " + ms.getKeyVal("saOrderFactor") + ms.numFormat.format(selArtEnty.dcMoq) + "[" + ordFactor + "]"
        + "         [" + ms.getKeyVal("omsdDivQty") + FloatFormatter.format(divQty, 2) + "]")
     
      val ordFactor = if (selArtEnty.dcOrdFactor) "X" else " "
      dcTitle = (ms.getKeyVal("artInfoDC") + " " + ms.getSelDc + " / " + ms.getKeyVal("saOrderFactor") + ms.numFormat.format(selArtEnty.dcMoq) + "[" + ordFactor + "]")
    } //end of empty check.

    //ms.xdStPnl.setPromoData(selArtEnty.art, selArtEnty.variant, selArtEnty.gebi, DateUtil.toSqlDate(selFLEnty.get.delDayFrom))
    ms.xdStPnl.storePromoList = storePromoList 
    ms.xdStPnl.setDCData(stViewData, Map(ms.getSelDc.toInt -> dcTitle))
  
    }*/
      } //end of setStoreViewData


  /**
   * To launch the store panel for a selected subsystem article number
   */
  def launchStorePanel(artEnty: OMXDArticleEntity): Unit = {
    try {
     // if (ms.getFilterEntity().get.isRushNew) {
        var stViewData = HashMap[Int, List[OMXDStoreEntity]]()
        val ordersWithMultipleDcs = HashMap[Long, List[OMXDStoreEntity]]()
        var multipleOrdersWithDc: Boolean = false
        /* To set the store stock for an article, dynamically */
       // readGlue.setOpenStStock4Article(artEnty)

        /* Set the article title information in store view */ //omOrderNo
        val suppOrdFactor = if (artEnty.suppOrdFactor) "X" else " "

        val ordTypeInfo = artEnty.isSplitOrder() match {
          case true => "  " + ms.getKeyVal("artInfoOrdType") + artEnty.ordType
          case _    => ""
        }

        storeArtTile = (ms.getKeyVal("artInfoArticle") + artEnty.art + " " + ms.getKeyVal("artInfoVar") + artEnty.variant + " " + ms.getKeyVal("artInfoBundle") +
          artEnty.gebi + " " + ms.getKeyVal("artInfoDescription") + (if (artEnty.artDesc == null) "" else artEnty.artDesc.trim)
          + " / " + ms.getKeyVal("moqMultiple") + ms.numFormat.format(artEnty.suppMoq) + "[" + suppOrdFactor + "]")
        ms.xdStPnl.storePromoList = storePromoList
      artEnty.dcEntities.foreach(ele => {
        artEnty.dcEntities.count(_.dcno == ele.dcno) > 1 match {
          case true  => multipleOrdersWithDc = true
          case false =>
        }
      })
      if (multipleOrdersWithDc) {
        if (artEnty.dcEntities.length > 0) {
          artEnty.dcEntities.foreach { seldc =>
            var dcTitle: String = seldc.dcno + ""
            setSalesOpenStockInfo(seldc.stEntities, artEnty);
            /*
             *  UFM-583 The Store Panel in OM BBXD-Rush case is not working properly. */
            ordersWithMultipleDcs.++=(Map(seldc.distOrderNo -> seldc.stEntities.toList))
            val ordFactor = if (seldc.orderFactor) "X" else " "
            dcTitle = (ms.getKeyVal("artInfoDC") + " " + seldc.dcno + " / " + ms.getKeyVal("omOrderNo")+ seldc.distOrderNo + " / " + ms.getKeyVal("saOrderFactor") + ms.numFormat.format(seldc.moq) + "[" + ordFactor + "]"
              + " / " + ms.getKeyVal("ordQtyLnk") + ": " + ms.numFormat.format(seldc.assQty))
             ms.xdStPnl.setDCData(stViewData, Map(seldc.distOrderNo -> dcTitle), ordersWithMultipleDcs, isMultipleOrders = multipleOrdersWithDc)
          }
        }
      } else {
        if (artEnty.dcEntities.length > 0) {
          artEnty.dcEntities.foreach { seldc =>
            var dcTitle: String = seldc.dcno + ""
            setSalesOpenStockInfo(seldc.stEntities, artEnty);
            stViewData.++=(Map(seldc.dcno -> seldc.stEntities.toList))
            val ordFactor = if (seldc.orderFactor) "X" else " "
            dcTitle = (ms.getKeyVal("artInfoDC") + " " + seldc.dcno + " / "+ ms.getKeyVal("omOrderNo")+ seldc.distOrderNo + " / "  + ms.getKeyVal("saOrderFactor") + ms.numFormat.format(seldc.moq) + "[" + ordFactor + "]"
                + " / " + ms.getKeyVal("ordQtyLnk") + ": " + ms.numFormat.format(seldc.assQty))
            ms.xdStPnl.setDCData(stViewData, Map(seldc.dcno.toLong -> dcTitle), ordersWithMultipleDcs)
          }
        }
        }
      //} 
       /* else {
         To set the store stock for an article, dynamically 
        //readGlue.setOpenStStock4Article(artEnty)

         To set the header caption for stock details getKeyVal("")
        val suppOrdFactor = if (artEnty.suppOrdFactor) "X" else " "
        val selOrdNo = artEnty.ordNo match { case 0l => ""; case _ => artEnty.ordNo + "" }

        val ordTypeInfo = artEnty.isSplitOrder() match {
          case true => "  " + ms.getKeyVal("artInfoOrdType") + artEnty.ordType
          case _    => ""
        }

        storeArtTile = (ms.getKeyVal("omOrderNo") + selOrdNo + "  " + ms.getKeyVal("artInfoArticle") + artEnty.art + " " + ms.getKeyVal("artInfoVar") + artEnty.variant + " " + ms.getKeyVal("artInfoBundle") +
          artEnty.gebi + " " + ms.getKeyVal("artInfoDescription") + (if (artEnty.artDesc == null) "" else artEnty.artDesc.trim)
          + " / " + ms.getKeyVal("moqMultiple") + ms.numFormat.format(artEnty.suppMoq) + "[" + suppOrdFactor + "]"
          + " / " + ms.getKeyVal("ordQtyLnk") + ": " + ms.numFormat.format(artEnty.ordQty) + ordTypeInfo)

        *//**Set sales and open stock info to store entites*//*
        setSalesOpenStockInfo(artEnty.stores, artEnty)

         Prepare st view data 
        val stViewData = HashMap[Int, List[OMXDStoreEntity]]()
        stViewData.++=(Map(ms.getSelDc.toInt -> artEnty.stores.toList))

        //      val divQty = getRounded2DCSuppMOQ(artEnty.getRoundParams()) //UFM:276
         To prepare the title of a dc as follows   
  		 <DCNumber> / Order Factor: <MOQ of WH> || <multiple checkbox> / Rem.Stock:<Rem. Stock DC level> 

        Here Div.Qty is hidden as there is no remaining quantity(as it is BBXD) and order is raised to supplier directly
         dcTitle = (ms.getKeyVal("artInfoDC") + " " + ms.getSelDc + " / " + ms.getKeyVal("saOrderFactor") + ms.numFormat.format(artEnty.dcMoq) + "[" + ordFactor + "]"
        + "         [" + ms.getKeyVal("omsdDivQty") + FloatFormatter.format(divQty, 2) + "]")

        var dcTitle: String = ms.getSelDc + ""
        val ordFactor = if (artEnty.dcOrdFactor) "X" else " "
        dcTitle = (ms.getKeyVal("artInfoDC") + " " + ms.getSelDc + " / " + ms.getKeyVal("saOrderFactor") + ms.numFormat.format(artEnty.dcMoq) + "[" + ordFactor + "]")

       // ms.xdStPnl.setPromoData(artEnty.art, artEnty.variant, artEnty.gebi, DateUtil.toSqlDate(selFLEnty.get.delDayFrom))
         ms.xdStPnl.storePromoList = storePromoList 
        ms.xdStPnl.setDCData(stViewData, Map(ms.getSelDc.toInt -> dcTitle))
      }*/
    } catch {
      case e: Exception => {
        log.error("launchStorePanel for article (artNo, varNo, bundNo):" + artEnty.art + artEnty.variant + artEnty.gebi)
        log.error("Failed to launch the store panel:", e)
      } //end of case  		
    } //end of try
  } //end of launchStorePanel

  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: OMXDArticleEntity): MSLabel[T] = {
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
  def getMSFloatLabel(wid: String, model: IModel[Float], decPoints: Int, entity: OMXDArticleEntity): MSFloatLabel = {
    var msLbl = new MSFloatLabel(wid, model, decPoints) {
      override def onConfigure() = {
        super.onConfigure()
        this.add(getAttributeModifier(entity))
      }
    }

    msLbl
  } //getMSLabel 

  /**
   * To get the required AttributeModifier for a given OMXDArticleEntity
   */
  def getAttributeModifier(entity: OMXDArticleEntity): AttributeModifier = {
    var result: AttributeModifier = null
    entity.getChangeType match {
      case StateChangeType.DELETE => result = getRedBoldAttModifier()
      case _ => /* Nothing to do */
    } //end of change type check.

    if (result == null) {
      entity.dcEntities.filter(_.getUpdStatus.nonEmpty).map(_.getUpdStatus).filter(ele => (ele == STATUS_DEL) | (ele==STATUS_PRE_DEL)).size > 0 match {
        case true => result = getRedBoldAttModifier()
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
  def textBox(markupid: String, model: IModel[Float], scale: Int, settings: MSCompSettings, artEnt: OMXDArticleEntity, item: Item[OMXDArticleEntity]): MSRichFloatTextField = {
    val textField = MSRichFloatTextField(markupid, model, scale)(settings)
  var previous= VarModel(model.getObject).getPreviousObject

  // var present = model.getObject()
   // if( calculateDevationPer(present, previous)>0)
        
    markupid match {
      case "ufmOrdPrice" => {textField.add(new AttributeModifier("tabindex", (item.getIndex() + 1000) + ""))
      textField.add(new CurrencyPatternFieldValidator())
        textField.add(new AjaxEventBehavior("onBlur") {
          def onEvent(target: AjaxRequestTarget) {
            target.getPage().visitChildren(classOf[FeedbackPanel], new IVisitor[FeedbackPanel, Void]() {
              override def component(component: FeedbackPanel, visit: IVisit[Void]) {
                if (component.isVisibleInHierarchy() && component.anyMessage()) {
                  target.appendJavaScript("$('input[tabindex=" + (item.getIndex() + 1000) + "]').select()")
                  target.add(component);
                }
              }
            })

          }
        })
      }
      case "ordQty" => textField.add(new AttributeModifier("tabindex", (item.getIndex() + 1) + ""))
      case _ => /* only above two cases.*/
    }

    

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {

      def onUpdate(target: AjaxRequestTarget) {
        ms.removeMsg(target)
        markupid match {
          case "ufmOrdPrice" => {
            if (RootApp.priceDevPercBuyers.toFloat > 0) {
              var devPer = UFMUtils.getDeviationPercentage(artEnt.mmsBubp, artEnt.ufmOrdPrice)
              if (devPer > RootApp.priceDevPercBuyers.toFloat) target.appendJavaScript("if(!confirm( '" + ms.getKeyValue("price_deviation", HashMap("precentage" -> RootApp.priceDevPercBuyers )) + "'  )){return $('input[tabindex=" + (item.getIndex() + 1) + "]').select();}")
            }
          }
          case _ => //Nothing to do 
        }
        /* Enable save status if qty is changed, and set the UPD change type */
        (ms.isNewDist) match {
          case true => {
            if (markupid.equalsIgnoreCase("ufmOrdPrice")) {
              (abs(artEnt.ordQty) > 0) match {
                case true => {
                  ms.xdBtnPnl.artEnSaveStatus_=(true); ms.xdBtnPnl.artEnNotifyStatus_=(true); ms.xdBtnPnl.artEnExportStatus_=(true)
                }
                case false => /* Do nothing */
              }
            } else {
              /* UFM-541 Misbehaving the Save button for the default selection */
              ms.xdBtnPnl.artEnSaveStatus_=(true)
              /* when only one article saved first and again changed to zero then save enabled but sendorder and notify has to stop */
             
              if(!ms.xdPnl.isNewStatusExistsForRush()){ ms.xdBtnPnl.artEnNotifyStatus_=(false); ms.xdBtnPnl.artEnExportStatus_=(false)}
              else {ms.xdBtnPnl.artEnNotifyStatus_=(true); ms.xdBtnPnl.artEnExportStatus_=(true)}
            
            }
            /* Add it to target, to update the changed values */
            target.add(ms.xdBtnPnl.artwmc)
          }
          case false => { ms.xdBtnPnl.artEnSaveStatus_=(true); ms.xdBtnPnl.artEnExportStatus_=(true); target.add(ms.xdBtnPnl.artwmc) }
        }

        artEnt.setChangeType(StateChangeType.UPDATE)

        markupid match {
          case "ordQty" => {
          /*  if(selFLEnty.get.isNewDist)
            {*/
              /* ufm 117 as multiple dcs involved we have routine logic to distribute to DC level*/
              artEnt.ordQty_=(abs(artEnt.ordQty))
             (artEnt.ordQty > 0) match {
              case true => {
              /* To remove negative values */
                
            setOrderQuantity(artEnt)
            var balanceQty = 0f
            var preDCsQty =0f
            var remAmount = artEnt.ordQty
            
           artEnt.dcEntities.foreach(dEntity =>{
            val dCount = artEnt.dcEntities.size
            var preDCsQty =0f
            var dcF = if (artEnt.ordQty <= 0) 0f else 100 / dCount
            var dcS = dcF * (artEnt.ordQty - 0) / 100
             dEntity.wishQty =  getPossibleDist(0, dcS + balanceQty, dEntity.moq, dEntity.orderFactor)
             preDCsQty += dEntity.wishQty
             if (remAmount < preDCsQty) dEntity.wishQty = dEntity.wishQty - (preDCsQty - remAmount)
             remAmount = remAmount - dEntity.wishQty
          //  if (dcS > amount) balanceQty = balanceQty + (dcS - amount)
         }) 
         
           artEnt.dcEntities.foreach( dcEle =>{
             (selFLEnty.get.getDistributionKey, ms.yellowPanel.modalpanel.filterEnty.isPreferredSt) match {
                  case (true, false) | (true, true) =>
                    dcEle.assQty = (0f)
                    artEnt.doRunCalcRoutineForRush(artEnt.ARTICLE, calcRoutine,dcEle, isPreferredSt = ms.yellowPanel.modalpanel.filterEnty.isPreferredSt)
                    dcEle.assQty = dcEle.wishQty
                    artEnt.doRunCalcRoutineForRush(artEnt.ARTICLE, calcRoutine,dcEle, isPreferredSt = ms.yellowPanel.modalpanel.filterEnty.isPreferredSt, isDistributionKey = selFLEnty.get.getDistributionKey)
                    dcEle.assQty = dcEle.stEntities.foldLeft(0f)(_+_.distQty)
                  case (false, true) | (false, false) =>
                    if(!selFLEnty.get.getDistributionKey && !ms.yellowPanel.modalpanel.filterEnty.isPreferredSt && selFLEnty.get.disOrdTyp==RootAppConstants.BBXD_TYP){
                      dcEle.assQty = (0f)
                      artEnt.doRunCalcRoutineForRush(artEnt.ARTICLE, calcRoutine, dcEle, isPreferredSt = ms.yellowPanel.modalpanel.filterEnty.isPreferredSt)
                      dcEle.assQty = dcEle.wishQty
                      artEnt.doRunCalcRoutineForRush(artEnt.ARTICLE, calcRoutine, dcEle, isPreferredSt = ms.yellowPanel.modalpanel.filterEnty.isPreferredSt, isBBXD = true)
                      dcEle.assQty = dcEle.stEntities.foldLeft(0f)(_ + _.distQty)
                      }else {
                      dcEle.assQty = (0f)
                      artEnt.doRunCalcRoutineForRush(artEnt.ARTICLE, calcRoutine, dcEle, isPreferredSt = ms.yellowPanel.modalpanel.filterEnty.isPreferredSt)
                      dcEle.assQty = dcEle.wishQty
                      artEnt.doRunCalcRoutineForRush(artEnt.ARTICLE, calcRoutine, dcEle, isPreferredSt = ms.yellowPanel.modalpanel.filterEnty.isPreferredSt)
                      dcEle.assQty = dcEle.stEntities.foldLeft(0f)(_ + _.distQty)
                     }
           }
           })
            
           artEnt.ordQty = (artEnt.dcEntities.foldLeft(0f)(_ + _.assQty))
             }
              case _ => artEnt.clearStoreQtyForRush
            }
            /* Clear the existing child records if any */   
           ms.xdDcPanel._dcmasterList.clear()
           ms.xdDcPanel._dcmasterList.appendAll(artEnt.dcEntities.sortWith((a, b) => (a._dcno < b._dcno)))
           target.add(ms.xdDcPanel.dcwmc)
          // }
          /*  else {
             To remove negative values 
            artEnt.ordQty_=(abs(artEnt.ordQty))
             implementing moq factor for the entered qty  
            (artEnt.ordQty > 0) match {
              case true => {
                val resultMoq = getRounded2DCSuppMOQ(artEnt.getRoundParams());
                (selFLEnty.get.getDistributionKey, ms.yellowPanel.modalpanel.filterEnty.isPreferredSt) match {
                  case (true, false) | (true, true) =>
                    artEnt.ordQty_=(0f)
                    artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine, isPreferredSt = ms.yellowPanel.modalpanel.filterEnty.isPreferredSt)
                    artEnt.ordQty_=(resultMoq)
                    artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine, isPreferredSt = ms.yellowPanel.modalpanel.filterEnty.isPreferredSt, isDistributionKey = selFLEnty.get.getDistributionKey)

                  case (false, true) | (false, false) =>
                    artEnt.ordQty_=(0f)
                    artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine, isPreferredSt = ms.yellowPanel.modalpanel.filterEnty.isPreferredSt)
                    artEnt.ordQty_=(resultMoq)
                    artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine, isPreferredSt = ms.yellowPanel.modalpanel.filterEnty.isPreferredSt)

                }

                 if(ms.yellowPanel.modalpanel.filterEnty.isPreferredSt) { artEnt.ordQty_=(0f)
                artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine,isPreferredSt=ms.yellowPanel.modalpanel.filterEnty.isPreferredSt)
                artEnt.ordQty_=(resultMoq)
                artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine,isPreferredSt=ms.yellowPanel.modalpanel.filterEnty.isPreferredSt)
                }else
                {
                 artEnt.ordQty_=(resultMoq)
                artEnt.doRunCalcRoutine(artEnt.ARTICLE, calcRoutine,isPreferredSt=ms.yellowPanel.modalpanel.filterEnty.isPreferredSt)
              }
              }
              case _ => artEnt.clearStoreQty
            }
          }*/
          } //end of ordQuanity.

          case _ => /* Currently no other filed is supported here*/
        } //end of markupid check.

        target.add(textField)

      } //end of onUpdate
    })

    
    //textField.add(new OnChangeAjaxBehavior)
    if (item.getIndex() + 1 == pageSize && markupid.equals("ordQty")) {
      val javaScript =
        "if(event.keyCode == 9){ " +
          abstrBehave.getCallbackScript() +
          "}"

      textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
    }
/*select DC panel first DC data*/
  //  if (selFLEnty.get.isNewDist) {
      textField.add(
        new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget) {
            doSelectOperation(item, target)
          }
        })
   // }
    //QC41922: Row selection and highlighting on Tab through fields    
    val js = "{$('#pageList').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }" 
    textField.add(new AttributeModifier("onfocus", VarModel(js)))  
    
    textField
  } //end of textField
  
def calculateDevationPer( present:Float,previous:Float):Float={
 var percent=0f
 if(previous!=0f)
 percent=((present-previous)/previous).toInt*100
  percent.abs
  
}
  /**
   * After selecting the required articles will be prepended to the existing list of articles.
   */
  def addNewArticles(newArticles: ListBuffer[OMXDArticleEntity], target: AjaxRequestTarget): Boolean = {
    var isAdded = false
    //do add article functionality
    isAdded
  } //end of createNewPuar

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", artDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean)=>{
         /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time.  */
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
  def doSelectOperation(item: Item[OMXDArticleEntity], target: AjaxRequestTarget) = {
    setSelectionData(item)
        populateChildRecords(target, selArtEnty)
    target.add(ms.xdBtnPnl)
    if (doLaunchStorePanel) {
      doLaunchStorePanel = false
      launchStorePanel(selArtEnty)
    }
  } //end of doSelectOperation
def populateChildRecords(target: AjaxRequestTarget, selArtEntity: OMXDArticleEntity): Unit = {
    try {
      if (selArtEntity != null) {
        /** To set the article title, for store panel */
        setArticleTitleInfo(selArtEntity)
        ms.xdPnl.liDCEntities.clear()
        ms.xdPnl.artDCPanel._dcmasterList.clear()
        ms.xdPnl.artDCPanel._dcmasterList.++=(selArtEntity.dcEntities.sortWith((a, b) => (a._dcno < b._dcno)))
        ms.xdPnl.liDCEntities.++=(selArtEntity.dcEntities.sortWith((a, b) => (a._dcno < b._dcno)))
        target.add(ms.xdPnl.artDCPanel.dcwmc)
      } //end of null check.
    } catch {
      case e: Exception => {
        log.error("Selected Parent Record:" + selArtEntity)
        log.error("Population of chaild records (DC data) is failed for a selected parent record (Article)", e)
      }
    } //end of try
  } //end of populateChildRecords  

  /**
   * To set the selection data, to capture the  selected article, current art index and current art index on page
   */
  def setSelectionData(item: Item[OMXDArticleEntity]) = {
    selArtEnty = item.getModelObject()
    currArtOnPaginatorIndex = item.getIndex() + 1
    currArtIndex = _masterList.indexOf(selArtEnty)
    if (!ms.xdBtnPnl.restrictedButtons) {
      ms.xdBtnPnl.artEnAddArtStatus = !ms.xdPnl.isEPRStatusExists() && (selArtEnty.distDelDay.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), selArtEnty.distDelDay) && !STATUS_GRE.equals(selArtEnty.distOrdStatus)));
      ms.xdBtnPnl.artEnDelStatus = !ms.xdPnl.isAllRecsWithEPRStaus() && (selArtEnty.distDelDay.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), selArtEnty.distDelDay) && !STATUS_GRE.equals(selArtEnty.distOrdStatus)));
    }

  } //setSelectionData

  /**
   * To get the next subsystem number
   * If next is not there, it will return -1
   */
  def getPreviousArticle(): OMXDArticleEntity = {
    var result: OMXDArticleEntity = null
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
  def getCurrentIndexArticle: OMXDArticleEntity = {
    var result: OMXDArticleEntity = null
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
  def getNextArticle(): OMXDArticleEntity = {
    var result: OMXDArticleEntity = null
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
  def setArticleTitleInfo(artEnt: OMXDArticleEntity): String = {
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
      if(selArtEnty==null){selArtEnty=_masterList.head
      currArtIndex = _masterList.indexOf(selArtEnty)}
      /* To initiate the article title for store panel header */
      storeArtTile = setArticleTitleInfo(selArtEnty)
    } catch {
      case e: Exception => log.error(" Aricle list initialization failed:" ,e)
    }
  } //end of doInitialize

  /**
   * To add the selected articles to the selected order.
   */
  def addNewArticles(selArtLi: ListBuffer[OMXDArticleEntity], selOrdType: String) = {
    /* Prepend to the new list to the existing list of articles */
    var existing = ListBuffer[String]()
   // val existing = _masterList.map(ele => ele.avg + ":" + ele.ordNo)
    _masterList.foreach(ele => {
     existing ++= ele.dcEntities.map(eleDc => ele.avg + ":" +eleDc.distOrderNo + ":" + eleDc.dcno)
    })
    selArtLi.foreach(ele => {
      /* Clear the status if any, especially for BBXD, and set is1StAddArtcile to true */
      //ele.clearStatusForAddArt; 
      ele.is1StAddArtcile_=(true)
     val key = ele.dcEntities.size > 0 match {
        case true => (ele.avg + ":" + ele.getSelOrdForAddArt + ":" + ele.dcEntities.head.dcno)
        case false => (ele.avg + ":" + 0 + ":" + 0)
      }
      existing.contains(key) match {
        case true => { /* already exists */

          var existArtEnty = _masterList.filter(_.avg == ele.avg)(0);
          /* If the added article is exists (Only with DEL art Status is possible) 
           * take that entity and set the artStatus to ADD and change type to UPDATE */
          existArtEnty.changeType_=(StateChangeType.ADD)
          existArtEnty.distOrdStatus_=(STATUS_EPR)

          existArtEnty.stores.foreach(ele => {
            (ele.distUpdStatus.equals(STATUS_DEL)) match {
              case true => {
                ele.changeType_=(StateChangeType.ADD)
                ele.distUpdStatus_=(STATUS_ADD)
              }
              case false => ele.changeType_=(StateChangeType.NONE)
            }
          })
          existArtEnty.getDistUpdStatus
        }
        
        case false => {
          val result = _masterList.filter(_.avg == ele.avg)
          result.isEmpty match {
            case true =>
              ele.setChangeType(StateChangeType.ADD)
              selOrdType match {
                case BBXD_TYP_UI => {
                  ele.stores.foreach(st => {
                    st.changeType_=(StateChangeType.ADD)
                    st.distUpdStatus_=(STATUS_ADD)
                  })
                }
                case _ =>
              }

              _masterList.prepend(ele)
            case false =>
              val enty = result.head
              enty.setChangeType(StateChangeType.ADD)
              selOrdType match {
                case BBXD_TYP_UI => {
                  ele.stores.foreach(st => {
                    st.changeType_=(StateChangeType.ADD)
                    st.distUpdStatus_=(STATUS_ADD)
                  })
                }
                case _ =>
              }
              _masterList.foreach(eleArt => {
                if (eleArt.avg == ele.avg) {
                  eleArt.is1StAddArtcile = ele.is1StAddArtcile
                  eleArt.dcEntities ++= ele.dcEntities
                }
              })
          }
          /* ele.setChangeType(StateChangeType.ADD)
          selOrdType match {
            case BBXD_TYP_UI => {
              ele.stores.foreach(st => {
                st.changeType_=(StateChangeType.ADD)
                st.distUpdStatus_=(STATUS_ADD)
              })
            }
            case _ => 
          }

          _masterList.prepend(ele)*/
        }
      }
    })
  } //end of addNewArticles

  /** To reset the variables while refresh */
  var resetQtyOrPriceUpdVariableStatus = () => {
    canEditPrOrdQty = false; //canEditPrice = false
  }

  /* Filter criteria, to fetch the ord no and supp no map */
  val isOrderNoFilter = (ele: OMXDArticleEntity) => (ele.getChangeType == StateChangeType.DELETE ||
    ele.distOrdStatus.equalsIgnoreCase(STATUS_EPR) ||
    ele.ordStatus.equalsIgnoreCase(STATUS_DEL) ||
    ele.ordStatus.equalsIgnoreCase(STATUS_NEW) ||
    ele.ordStatus.equalsIgnoreCase(STATUS_NOTIFIED) ||
    ele.ordStatus.equalsIgnoreCase(STATUS_ORDERED))
  def getOrderMap = HashMap(_masterList.filter(ele => ele.tid > 0 && !isOrderNoFilter(ele) && (ele.distDelDay.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), ele.distDelDay) && !STATUS_GRE.equals(ele.distOrdStatus)))).map { a => (a.ordNo, a.suppNo) }: _*)

  val isArtDCOrderNoFilter = (ele: OMXDDCEntity) => (ele.getChangeType == StateChangeType.DELETE ||
    ele.distOrdStatus.equalsIgnoreCase(STATUS_EPR) ||
    ele.ordStatus.equalsIgnoreCase(STATUS_DEL) ||
    ele.ordStatus.equalsIgnoreCase(STATUS_NEW) ||
    ele.ordStatus.equalsIgnoreCase(STATUS_NOTIFIED) ||
    ele.ordStatus.equalsIgnoreCase(STATUS_ORDERED))
    
  def getArtDCOrderMap =  HashMap(_masterList.flatMap(ele => ele.dcEntities).filter(ele => ele._tid > 0 && ele.distOrderNo > 0 && !isArtDCOrderNoFilter(ele)
      &&(!ele.getUpdStatus.equals(STATUS_WWS) && !ele.ordStatus.equals(STATUS_WWS) && !ele.distOrdStatus.equals(STATUS_WWS))
      && (ele.getDistDelDate.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), ele.getDistDelDate) && !STATUS_GRE.equals(ele.distOrdStatus)))).map { a => (a._distOrderNo, a.getSupplierNo) }: _*)
  
  /**
   * To get the entity data from db/glue, based on the given criteia.
   */
  def getEntityData(isFromRefresh: Boolean = false): ListBuffer[OMXDArticleEntity] = {
    val result = readGlue.getArticles()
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

    result
  }
  
    /**setting sales info and open stock info to store entites*/
  def setSalesOpenStockInfo(storeList: ListBuffer[OMXDStoreEntity], selArtEnty: OMXDArticleEntity) {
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
  /** Set Order Quantity that satisfying MOQ values */
  def setOrderQuantity(artEnty: OMXDArticleEntity): Unit = {
    log.info("Order Quantity Entered before Moq Roundup is " + artEnty.ordQty)
    log.info("Supplier MOQ: " + artEnty.suppMoq + "and Order factor is :" + artEnty.suppOrdFactor)
    val ordFactMoqList = ListBuffer[Float]()
    val noOrdFactMoqList = ListBuffer[Float]()

    artEnty.dcEntities.foreach(dcEle => {
      log.info("DC MOQ is :" + dcEle.moq + " and multiple is " + dcEle.orderFactor)
       (dcEle.orderFactor) match {
            case JBoolean.TRUE => ordFactMoqList.+=(dcEle.moq); case _ => noOrdFactMoqList.+=(dcEle.moq)
          }
          (artEnty.suppOrdFactor) match {
            case JBoolean.TRUE => ordFactMoqList.+=(artEnty.suppMoq); case _ => noOrdFactMoqList.+=(artEnty.suppMoq)
          }
    }) 
     

    val moq = if (ordFactMoqList.size > 0) UFMUtils.lcmm(ordFactMoqList) else 0f
    val maxNoOrdFact = if (noOrdFactMoqList.size > 0) UFMUtils.lcmm(noOrdFactMoqList) else 0f

    val minValue = if (moq > 0 && maxNoOrdFact > 0 && moq < maxNoOrdFact) { val res = maxNoOrdFact / moq; if (res > res.intValue()) moq * (res.intValue() + 1) else moq * res }
    else if (moq > 0) moq else if (maxNoOrdFact > 0) maxNoOrdFact else 1f

    /** Implementing moq factor for the entered grQty */
    if (artEnty.ordQty > 0 && artEnty.ordQty <= minValue) artEnty.ordQty=(minValue)
    else if (moq > 0 && artEnty.ordQty > 0) artEnty.ordQty=(UFMUtils.getRounded2MOQNew(artEnty.ordQty.toFloat, moq, true))
    else if (maxNoOrdFact > 0 && artEnty.ordQty > minValue) artEnty.ordQty
    log.info("Order Quantity Entered after Moq RoundUp  is " + artEnty.ordQty)
  }
  
  
  /*
   * This method is used to get possible distribution w.r.t MOQ and factor  
   */
  //!!!!!!!!Test Finished
  def getPossibleDist(wish: Float, dist: Float, moq: Float, moqFlag: Boolean): Float = {
    var tDist = getRounded2MOQ(dist, moq, moqFlag)
    //    moqFlag match {
    //      case true => {
    //        if ((wish == 0 && tDist - moq >= 0) || (wish > 0)) {
    //          val rem = getOneDicimal(dist % moq)
    //          if(rem != 0) tDist = tDist - rem + moq
    ////          tDist = round(dist / moq).toFloat * moq
    //        }
    //      }
    //      case false => {
    //        if ((wish == 0 && tDist - moq >= 0) || (wish > 0)) {
    //          val rem = getOneDicimal(dist % 1f)
    //          if(rem != 0) tDist = tDist - rem + 1f          
    ////          tDist = round(dist).toFloat
    //        }
    //      }
    //    }
    tDist
  }
  
  def getRounded2MOQ(dist: Float, moq: Float, moqFlag: Boolean) = {
    var tDist = dist
    if (moqFlag) {
      val rem = getOneDicimal(dist % moq)
      if (rem != 0) tDist = getOneDicimal(tDist - rem + moq)
    } else {
      val rem = getOneDicimal(dist % 1f)
      if (rem != 0) tDist = getOneDicimal(tDist - rem + 1f)
    }
    tDist
  }
  AjaxFormValidatingBehavior.addToAllFormComponents(artForm, "onblur");

}//end of class.