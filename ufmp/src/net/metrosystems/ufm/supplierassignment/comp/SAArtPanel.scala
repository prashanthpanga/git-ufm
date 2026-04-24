package net.metrosystems.ufm.supplierassignment.comp

import java.lang.Override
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
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad }
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.label.{ MSCurrencyLabel, MSLabel }
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.calc.CalcRoutine
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.base.web.component.link.MSAjaxLink
import scala.math._
import java.lang.{ Boolean => JBoolean }
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import net.metrosystems.ufm.supplierassignment.SAScreen
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.supplierassignment.entity.SASupplierEntity
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import org.apache.wicket.model.IModel
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import net.metrosystems.ufm.supplierassignment.entity.SAOrderEntity
import net.metrosystems.base.web.component.wmc.AssortWMC
import net.metrosystems.base.web.component.textfield.MSRichCurrTextField
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import net.metrosystems.ufm.supplierassignment.entity.SAStoreEntity
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.behavior.AttributeAppender
import org.apache.wicket.model.Model
import org.apache.wicket.markup.repeater.RepeatingView
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.supplierassignment.entity.SAArtExchange
import org.apache.wicket.validation.validator.PatternValidator
import scala.util.control.Breaks._
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.markup.ComponentTag
import org.apache.wicket.devutils.debugbar.DebugBar
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import net.metrosystems.base.web.behavior.BlockingAjaxCallWithKeysListener
import org.apache.wicket.markup.html.basic.Label
import net.metrosystems.ufm.storequantities.entity.PromotionEntity
import net.metrosystems.ufm.common.util.ArticlePromotionEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import net.metrosystems.base.web.RootApp
import org.apache.wicket.util.visit.IVisitor
import net.metrosystems.base.web.component.textfield.CurrencyPatternFieldValidator
import org.apache.wicket.util.visit.IVisit
import org.apache.wicket.markup.html.panel.FeedbackPanel
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.ufm.supplierassignment.entity.SAAddStOrdRsltEntity
class SAArtPanel(id: String, var masterList: ListBuffer[SAArticleEntity], var mainPage: SAScreen) extends Panel(id) {

  val pageRef = this

  /* To capture the page number of Article list data view pager */
  var currArtListPage = 1
  /* Size of the page in page navigator for article list data view */
  var pageSize = 10
  val _masterList = ListBuffer[SAArticleEntity]()
  var errMsg = ""
  var errorBlurCounter = 0
  val emptyStr = " "
  var backToArtDc = false

  /** Sort the master list articles in ascending order(default sorting) */
  def defaultSorting() = {
    _masterList.clear
    val _tempQtyList = masterList.filter(ele => (ele.sgNr == null || ele.sgNr.trim().equals(""))).sortBy(ele => (ele.artNr, ele.subSys))
    _masterList.++=:(masterList.filter(ele => !(ele.sgNr == null || ele.sgNr.trim().equals(""))).sortBy(ele => (ele.sgNr, ele.artNr, ele.subSys))).++=:(_tempQtyList)
  } //end of defaultSorting

  /** updating _masterList(Display List) with the masterList(List from DB) */
  def sortingEntities() = {
    _masterList.foreach { dispEle =>
      for (dbEle <- masterList if (dbEle.avg == dispEle.avg)) {
        val sortedSupList = dbEle.supplierList.sortBy(_.supplierNo)
        dbEle.supplierList.clear
        sortedSupList.foreach(enty => dbEle.supplierList.+=(enty))
        _masterList.update(_masterList.indexOf(dispEle), dbEle)
      } //end of for loop
    } //end of foreach
  } //end of sortingEntities

  /**calling the sorting*/
  sortingEntities
  defaultSorting
  
  def mappingPaletFactor()={
  
  _masterList.foreach{
    ele=> {
      ele.supplierList.foreach{sup=>
        if(sup.palFactor!=null && !sup.palFactor.equals("")&& !sup.palFactor.equals("0")){
       val tup= UFMUtils.getPrePalNPosPalFactor(if(sup.palFactor!=null && !sup.palFactor.equals(""))sup.palFactor.toInt else 0,sup.orderQuantity)//    
        sup.prevPal=tup._1.toString
        sup.nextPal=tup._2.toString
        }
      }
    }
  }
  }
  mappingPaletFactor
  /* Variables which will be used in store panel functionality like, 
   * next and previous store view navigation*/
  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1
  var doLaunchStorePanel = false
  var artSelRow = 1

  /* This attribute holds the currently selected article for which the DC information is shown
     By making it an attribute, it is possible to access it also in the DC or Store Panel */
  var selectedArticle: SAArticleEntity = null
  /*var doCallNextButton = false
  def getDoCallNextButton() = doCallNextButton*/

  doInitialize

  // callback Wicket from Javascript after the tab Event on last Textfield ...

  val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      log.info("called AbstactDefaultBehavior ... ")
      /*currArtOnPaginatorIndex = 1
      currArtIndex = _masterList.indexOf(selectedArticle)*/
      //target.appendJavaScript("$('span[name=pageNumber]').filter(function(){ return $(this).text() == '" + getNextPageWithSuppliers() + "'; }).parent().click()")
      //doCallNextButton = true

      val currentPage = artListDataView.getCurrentPage()
      val (pageforTab, textIndex) = pageWithSup(currentPage.toInt, artListDataView.getPageCount().toInt)
      if ((pageforTab != 0) && (pageforTab < artListDataView.getPageCount()) && (textIndex != 0)) {
        artListPager.getPageable().setCurrentPage(pageforTab - 1)
        target.appendJavaScript("$('input[name=next]').click();")
      } else artListPager.getPageable().setCurrentPage(currentPage)
    }
  }
  add(abstrBehave)

  /* Used in store panel, to change the title while navigating articles.*/
  var storeArtTile = ""

  val saArtListForm = new Form("saArtListForm")
  this add (saArtListForm)
  saArtListForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")

  saArtListForm.add(mainwmc)
  mainwmc.setOutputMarkupId(true)

  var isHeadchecksel = false
  var isAllSelected = false
   var isSPSMHeadchecksel=false

  val blockHeadCheck = MSAjaxCheckBox("IBCheadcheck", VarModel(isHeadchecksel, (bool: Boolean) =>
    {
      isHeadchecksel = (bool); _masterList.foreach(_.setIBCheck_=(isHeadchecksel))
    }), (target: AjaxRequestTarget) => { log.debug("headcheck" + isAllSelected); blockHeadCheckFunct(target); target add mainwmc }, mainwmc)(MSCompSettings(() => linkMap.get("blockLink").get.isVisible, () => !mainPage.isHistoryData))

  val blockHeadCheckList = _masterList.filter(_.getIBCheck == true)
  if (blockHeadCheckList.size == _masterList.size) isHeadchecksel = true else isHeadchecksel = false

  
   val spsmHeadCheck = MSAjaxCheckBox("spsmheadcheck", VarModel(isSPSMHeadchecksel, (bool: Boolean) =>
    {
      isSPSMHeadchecksel = (bool); _masterList.foreach(_.setSPSMCheck_=(isSPSMHeadchecksel))
    }), (target: AjaxRequestTarget) => { log.debug("headcheck" + isSPSMHeadchecksel); spsmHeadCheckFunct(target); target add mainwmc }, mainwmc)(MSCompSettings(() => linkMap.get("spsmLink").get.isVisible, () => !mainPage.isHistoryData))

  val spsmHeadCheckList = _masterList.filter(_.getSPSMCheck == true)
  if (spsmHeadCheckList.size == _masterList.size) isSPSMHeadchecksel = true else isSPSMHeadchecksel = false

  
  /* This will be used in store details panel */
  var storeArticleLblInfo = ""

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]()
  mainwmc add createIndicatingAjaxLink("sortgroupLink", linkMap)
  mainwmc add createIndicatingAjaxLink("merchGrpLink", linkMap)
  mainwmc add createIndicatingAjaxLink("artnoLink", linkMap)
  mainwmc add createIndicatingAjaxLink("varNrLink", linkMap)
  mainwmc add createIndicatingAjaxLink("bundleNumberLink", linkMap)
  mainwmc add createIndicatingAjaxLink("subsysNumberLink", linkMap)
  mainwmc add createIndicatingAjaxLink("articleDescriptionLink", linkMap)

  mainwmc add createIndicatingAjaxLink("sortTextLink", linkMap)
  mainwmc add createIndicatingAjaxLink("sizeTextLink", linkMap)
  mainwmc add createIndicatingAjaxLink("contentBuyingBundleLink", linkMap)
  mainwmc add createIndicatingAjaxLink("sperrStatusLnk", linkMap)

  mainwmc add createIndicatingAjaxLink("storeQuantityLink", linkMap)
  mainwmc add createIndicatingAjaxLink("orderQuantityLink", linkMap)
  mainwmc add createIndicatingAjaxLink("quantityGapLink", linkMap)
  mainwmc add createIndicatingAjaxLink("supNoLink", linkMap)
  mainwmc add createIndicatingAjaxLink("stockOrderQuantityLink", linkMap)

  mainwmc add createIndicatingAjaxLink("mmsBubpLink", linkMap)
  mainwmc add createIndicatingAjaxLink("BUBPPermLink", linkMap)
  mainwmc add createIndicatingAjaxLink("promotionLink", linkMap)
  mainwmc add createIndicatingAjaxLink("blockLink", linkMap)
  mainwmc add createIndicatingAjaxLink("spsmLink", linkMap)
  mainwmc add createIndicatingAjaxLink("factorCalcLink", linkMap)
  mainwmc add createIndicatingAjaxLink("palFacLink", linkMap)
  mainwmc add createIndicatingAjaxLink("prevPalLink", linkMap)
  mainwmc add createIndicatingAjaxLink("nextPalLink", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Clear the master list */
        masterList.clear(); masterList.++=(_masterList.toList);
        _masterList.clear();

        /* prepend the newly added articles to the existing master list */
        /* _masterList.filter(_.getChangeType == StateChangeType.ADD).toList.foreach(ele => 
      	                    	           if(!masterList.contains(ele)) masterList = masterList.:::(List(ele))) */
        /* Sorting shall be done for any of the other columns 
           First clear the current list */
        var supSortAlg = (a1: SAOrderEntity, a2: SAOrderEntity) => true
        if (this.getId().equals("supNoLink")) {
          supSortAlg = this.getId() match {
            case ("supNoLink") if ascendingSort => (a1: SAOrderEntity, a2: SAOrderEntity) => if (a1.supplierNo < a2.supplierNo) true else false
            case ("supNoLink") => (a1: SAOrderEntity, a2: SAOrderEntity) => if (a1.supplierNo > a2.supplierNo) true else false
            /*case ("orderQuantityLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.orderQuantity < a2.orderQuantity) true else false
          case ("orderQuantityLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.orderQuantity > a2.orderQuantity) true else false
          case ("quantityGapLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.qtyGap < a2.qtyGap) true else false
          case ("quantityGapLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.qtyGap > a2.qtyGap) true else false*/
            case _ => (a1: SAOrderEntity, a2: SAOrderEntity) => true
          } //end of match

          _masterList.appendAll({
            masterList.foreach(art => {
              val sortedSupList = art.supplierList.sortWith(supSortAlg)
              art.supplierList.clear
              sortedSupList.foreach(enty => art.supplierList.+=(enty))
              //art.supList.++=(sortedSupList)
            })
            masterList
          })
        } else if(this.getId().equals("palFacLink")){
          
          supSortAlg = this.getId() match {
            case ("palFacLink") if ascendingSort => (a1: SAOrderEntity, a2: SAOrderEntity) => if (a1.palFactor < a2.palFactor) true else false
            case ("palFacLink") => (a1: SAOrderEntity, a2: SAOrderEntity) => if (a1.palFactor > a2.palFactor) true else false
            /*case ("orderQuantityLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.orderQuantity < a2.orderQuantity) true else false
          case ("orderQuantityLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.orderQuantity > a2.orderQuantity) true else false
          case ("quantityGapLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.qtyGap < a2.qtyGap) true else false
          case ("quantityGapLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.qtyGap > a2.qtyGap) true else false*/
            case _ => (a1: SAOrderEntity, a2: SAOrderEntity) => true
          } //end of match

          _masterList.appendAll({
            masterList.foreach(art => {
              val sortedSupList = art.supplierList.sortWith(supSortAlg)
              art.supplierList.clear
              sortedSupList.foreach(enty => art.supplierList.+=(enty))
              //art.supList.++=(sortedSupList)
            })
            masterList
          })
        
          
          
        }
        else if(this.getId().equals("prevPalLink")){
          
          supSortAlg = this.getId() match {
            case ("prevPalLink") if ascendingSort => (a1: SAOrderEntity, a2: SAOrderEntity) => if (a1.prevPal < a2.prevPal) true else false
            case ("prevPalLink") => (a1: SAOrderEntity, a2: SAOrderEntity) => if (a1.prevPal > a2.prevPal) true else false
            /*case ("orderQuantityLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.orderQuantity < a2.orderQuantity) true else false
          case ("orderQuantityLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.orderQuantity > a2.orderQuantity) true else false
          case ("quantityGapLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.qtyGap < a2.qtyGap) true else false
          case ("quantityGapLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.qtyGap > a2.qtyGap) true else false*/
            case _ => (a1: SAOrderEntity, a2: SAOrderEntity) => true
          } //end of match

          _masterList.appendAll({
            masterList.foreach(art => {
              val sortedSupList = art.supplierList.sortWith(supSortAlg)
              art.supplierList.clear
              sortedSupList.foreach(enty => art.supplierList.+=(enty))
              //art.supList.++=(sortedSupList)
            })
            masterList
          })
        
          
          
        }
        else if(this.getId().equals("nextPalLink")){
          
          supSortAlg = this.getId() match {
            case ("nextPalLink") if ascendingSort => (a1: SAOrderEntity, a2: SAOrderEntity) => if (a1.nextPal < a2.nextPal) true else false
            case ("nextPalLink") => (a1: SAOrderEntity, a2: SAOrderEntity) => if (a1.nextPal > a2.nextPal) true else false
            /*case ("orderQuantityLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.orderQuantity < a2.orderQuantity) true else false
          case ("orderQuantityLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.orderQuantity > a2.orderQuantity) true else false
          case ("quantityGapLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.qtyGap < a2.qtyGap) true else false
          case ("quantityGapLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.qtyGap > a2.qtyGap) true else false*/
            case _ => (a1: SAOrderEntity, a2: SAOrderEntity) => true
          } //end of match

          _masterList.appendAll({
            masterList.foreach(art => {
              val sortedSupList = art.supplierList.sortWith(supSortAlg)
              art.supplierList.clear
              sortedSupList.foreach(enty => art.supplierList.+=(enty))
              //art.supList.++=(sortedSupList)
            })
            masterList
          })
        
          
          
        }else {
          var sortingAlg = this.getId() match {
            case ("sortgroupLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => {
              if (a1.sgNr == null) true else if (a2.sgNr == null) false else if (a1.sgNr < a2.sgNr) true else false
            }
            case ("sortgroupLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => {
              if (a1.sgNr == null) false else if (a2.sgNr == null) true else if (a1.sgNr > a2.sgNr) true else false
            }

            case ("merchGrpLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) =>
              if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) == 0) if (a1.avg.compareTo(a2.avg) < 0) true else false
              else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) < 0) true
              else false

              case ("merchGrpLink") => (a1: SAArticleEntity, a2: SAArticleEntity) =>
              if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) == 0) if (a1.avg.compareTo(a2.avg) > 0) true else false
              else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) > 0) true
              else false

              case ("artnoLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.artNr < a2.artNr) true else false
            case ("artnoLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.artNr > a2.artNr) true else false
            case ("bundleNumberLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.gebiNr < a2.gebiNr) true else false
            case ("bundleNumberLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.gebiNr > a2.gebiNr) true else false
            case ("subsysNumberLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.subSys < a2.subSys) true else false
            case ("subsysNumberLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.subSys > a2.subSys) true else false
            case ("articleDescriptionLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => {
              if (a1.desc == null) true else if (a2.desc == null) false else if (a1.desc < a2.desc) true else false
            }
            case ("articleDescriptionLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => {
              if (a1.desc == null) false else if (a2.desc == null) true else if (a1.desc > a2.desc) true else false
            }
            case ("varNrLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => {
              if (a1.varDesc == null) true else if (a2.varDesc == null) false else if (a1.varDesc < a2.varDesc) true else false
            }
            case ("varNrLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => {
              if (a1.varDesc == null) false else if (a2.varDesc == null) true else if (a1.varDesc > a2.varDesc) true else false
            }
            case ("sortTextLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => {
              if (a1.sortText == null) true else if (a2.sortText == null) false else if (a1.sortText < a2.sortText) true else false
            }
            case ("sortTextLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => {
              if (a1.sortText == null) false else if (a2.sortText == null) true else if (a1.sortText > a2.sortText) true else false
            }

            case ("sizeTextLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => {
              if (a1.sizeText == null) true else if (a2.sizeText == null) false else if (a1.sizeText < a2.sizeText) true else false
            }
            case ("sizeTextLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => {
              if (a1.sizeText == null) false else if (a2.sizeText == null) true else if (a1.sizeText > a2.sizeText) true else false
            }
            case ("contentBuyingBundleLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.cbb < a2.cbb) true else false
            case ("contentBuyingBundleLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.cbb > a2.cbb) true else false
            case ("storeQuantityLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.wishQuantity < a2.wishQuantity) true else false
            case ("storeQuantityLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.wishQuantity > a2.wishQuantity) true else false
            case ("stockOrderQuantityLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.stockOrderQuantity < a2.stockOrderQuantity) true else false
            case ("stockOrderQuantityLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.stockOrderQuantity > a2.stockOrderQuantity) true else false
            /*case ("supNoLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.supplierNo < a2.supplierNo) true else false
          	case ("supNoLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.supplierNo > a2.supplierNo) true else false*/
            case ("orderQuantityLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.orderQuantity < a2.orderQuantity) true else false
            case ("orderQuantityLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.orderQuantity > a2.orderQuantity) true else false
            case ("quantityGapLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.quantityGapForDisplay < a2.quantityGapForDisplay) true else false
            case ("quantityGapLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.quantityGapForDisplay > a2.quantityGapForDisplay) true else false
            case ("promotionLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) =>
              if (a1.promotion == null) false else if (a2.promotion == null) true else if (a1.promotion < a2.promotion) true else false
              case ("promotionLink") => (a1: SAArticleEntity, a2: SAArticleEntity) =>
              if (a1.promotion == null) true else if (a2.promotion == null) false else if (a1.promotion > a2.promotion) true else false
              case ("sperrStatusLnk") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.sperrStatus < a2.sperrStatus) true else false
            case ("sperrStatusLnk") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.sperrStatus > a2.sperrStatus) true else false
            case ("factorCalcLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.quantityGapForDisplay < a2.quantityGapForDisplay) true else false
            case ("factorCalcLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.quantityGapForDisplay > a2.quantityGapForDisplay) true else false

            case ("blockLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.getIBCheck < a2.getIBCheck) true else false
            case ("blockLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.getIBCheck > a2.getIBCheck) true else false
           
            case ("spsmLink") if ascendingSort => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.getSPSMCheck < a2.getSPSMCheck) true else false
            case ("spsmLink") => (a1: SAArticleEntity, a2: SAArticleEntity) => if (a1.getSPSMCheck > a2.getSPSMCheck) true else false
            
            case _ => (a1: SAArticleEntity, a2: SAArticleEntity) => true
          } //end of match
          def quantitySortAndFilter(predicate: SAArticleEntity => Boolean) {
            _masterList.appendAll(masterList.filter(predicate).sortWith(sortingAlg))
            _masterList.appendAll(masterList.filterNot(predicate))
          }

          this.getId() match {
            case ("storeQuantityLink") => quantitySortAndFilter(_.wishQuantity != 0)
            case ("orderQuantityLink") => quantitySortAndFilter(_.orderQuantity != 0)
            case _                     => _masterList.appendAll(masterList.sortWith(sortingAlg))
          }

        }

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort

        /* now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
        //        mainwmc.addOrReplace(artListDataView)

        /* tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=" + (_masterList.size + 1) + "]').select();")
        //target.appendJavaScript("$('input[tabindex=0]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    //to set user preferred column in panel 
    mainPage.rootSession.setUserPreferedColInPanel(msiAjaxLink, id, this)

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  /* To create the article list data view */
  var ldv = new ListDataProvider[SAArticleEntity](_masterList)

  /* **********
   *	article sql
   */
  lazy val modalWindow = new ModalWindow("modalPromo");
  val artExOnError = (target: AjaxRequestTarget) => { log.debug("Lauch article exchange panel,  throw an Error.") }
  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  var cssClass = false
  var tabIndex = 1
  var textFieldIndex = 0
  var artListDataView = new DataView[SAArticleEntity]("artList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())
    tabIndex = _masterList.size + 1
    setTextFieldIndex(getCurrentPage().toInt)

    @Override
    def populateItem(item: Item[SAArticleEntity]) {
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

      /* This WebMarkupContainer will hold a master record and all of the detail records
	         this is necessary if one needs to do something which shall effect a master record 
	         and all its detail records e.g. even/odd colorscheme */
      val artWmc = new RowWMC("artWmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedArticle)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      artWmc.setOutputMarkupId(true)
      item add artWmc

      val saArtEnty = item.getModelObject()
      artWmc.add(new MSLabel("sortgroup", VarModel((saArtEnty.sgNr) match { case "0" => "" case _ => saArtEnty.sgNr })).setVisible(linkMap.get("sortgroupLink").get.isVisible))
      artWmc.add(new MSLabel("merchGrp", VarModel(saArtEnty.merchGrp)).setVisible(linkMap.get("merchGrpLink").get.isVisible))
      artWmc.add(new MSLabel("artno", VarModel(saArtEnty.artNr)).setVisible(linkMap.get("artnoLink").get.isVisible))
      artWmc.add(new MSLabel("bundleNumber", VarModel(saArtEnty.gebiNr)).setVisible(linkMap.get("bundleNumberLink").get.isVisible))
      artWmc.add(new MSLabel("subsysNumber", VarModel(if (saArtEnty.subSys == 0) "" else saArtEnty.subSys)).setVisible(linkMap.get("subsysNumberLink").get.isVisible))
      artWmc.add(new MSLabel("articleDescription", VarModel(saArtEnty.desc)).setVisible(linkMap.get("articleDescriptionLink").get.isVisible))
      artWmc.add(new MSLabel("varNr", VarModel(saArtEnty.varNr)).setVisible(linkMap.get("varNrLink").get.isVisible))
      artWmc.add(new MSLabel("sortText", VarModel(saArtEnty.sortText)).setVisible(linkMap.get("sortTextLink").get.isVisible))
      artWmc.add(new MSLabel("sizeText", VarModel(saArtEnty.sizeText)).setVisible(linkMap.get("sizeTextLink").get.isVisible))
      artWmc.add(new MSLabel("contentBuyingBundle", VarModel(saArtEnty.cbb)).setVisible(linkMap.get("contentBuyingBundleLink").get.isVisible))
      artWmc.add(new MSLabel("sperrStatus", VarModel(if (saArtEnty.sperrStatus == 2) "2" else "")).setVisible(linkMap.get("sperrStatusLnk").get.isVisible))
      mainwmc.add(modalWindow)
      var promo = new MSCheckBox("promotion", VarModel(!saArtEnty.promotion.isEmpty()))
      artWmc.add(MSAjaxLink("promoDetailLink",
        (target: AjaxRequestTarget) => {
          selectedArticle = item.getModelObject()
          promoInfoDetails(selectedArticle.promotion, modalWindow)
          modalWindow.show(target);
        }).add(promo.setVisible(linkMap.get("promotionLink").get.isVisible)))

      var IBCheck = MSAjaxCheckBox("IBCheck", VarModel(saArtEnty.getIBCheck, saArtEnty.setIBCheck_=), (target: AjaxRequestTarget) => {
        saArtEnty.setIBCheck_=(saArtEnty.getIBCheck)
        mainPage.buttonPanel.enableArtDcSaveStatus_=(true);
        target add mainPage.buttonPanel.stWmc
        target add mainPage.buttonPanel.artWmc
      }, artWmc)(MSCompSettings(() => linkMap.get("blockLink").get.isVisible, () => !mainPage.isHistoryData))
    
      
       var SPSMCheck = MSAjaxCheckBox("spsmCheck", VarModel(saArtEnty.getSPSMCheck, saArtEnty.setSPSMCheck_=), (target: AjaxRequestTarget) => {
        saArtEnty.setSPSMCheck_=(saArtEnty.getSPSMCheck)
        //mainPage.buttonPanel.enableArtDcSaveStatus_=(true);
        target add mainPage.buttonPanel.stWmc
        target add mainPage.buttonPanel.artWmc
      }, artWmc)(MSCompSettings(() => linkMap.get("spsmLink").get.isVisible, () => !mainPage.isHistoryData))
    
     
      
      artWmc.add(MSAjaxLink("callStorePanelLink",
        (target: AjaxRequestTarget) => {
          mainPage.removeMsg(target)
          doLaunchStorePanel = true
          /* If history, the store panel has to be launched for  store qty link click.*/
          doSelectOperation(item, target)
        }).add(new MSLabel("storeQuantity", VarModel(saArtEnty.wishQuantity)).setVisible(linkMap.get("storeQuantityLink").get.isVisible)))
 
      // ufm -544 used/remaining qty
      val rem=  saArtEnty.dcList.flatMap(_.stockList.filter(_.dbStockQuantity>0)).map(ele=> (ele.remainingQuantity)).sum
      val dbstock=    saArtEnty.dcList.flatMap(_.stockList.filter(_.dbStockQuantity>0)).map(ele=> (ele.dbStockQuantity)).sum
     
      val stockMap=saArtEnty.dcList.flatMap(_.stockList.filter(_.dbStockQuantity>0)).map(ele=> (ele.orderNo,ele.dbStockQuantity)).toMap
     
      val dt=saArtEnty.dcList.flatMap(_.nwStockList.map(ele=> (ele.stOrdNo.toString,ele.remQty))).toMap
     
      val list=saArtEnty.dcList.flatMap(_.nwStockList.map(ele=> (ele.stOrdNo.toString,ele.remQty))).toMap.++(stockMap).map(_._2).sum+rem
      val roundValue4StockOrdQty=UFMUtils.RoundFloat((saArtEnty.stockOrderQuantity),2).formatted("%.2f")
      val roundValue4TotalStock=UFMUtils.RoundFloat((list-saArtEnty.stockOrderQuantity),2).formatted("%.2f")
      artWmc.add(new MSLabel("stocOrderQuantity", VarModel(roundValue4StockOrdQty+"/"+(roundValue4TotalStock))).setVisible(linkMap.get("stockOrderQuantityLink").get.isVisible))
      artWmc.add(new MSLabel("orderQuantity", VarModel(saArtEnty.orderQuantity)).setVisible(linkMap.get("orderQuantityLink").get.isVisible))
      artWmc.add(new MSLabel("quantityGap", VarModel(saArtEnty.quantityGapForDisplay)).setVisible(linkMap.get("quantityGapLink").get.isVisible))
      artWmc.add(MSAjaxLink("img_green_circle", (target: AjaxRequestTarget) => (), (target: AjaxRequestTarget) => ())(MSCompSettings(() => (saArtEnty.isQuantityGapBalanced() && linkMap.get("quantityGapLink").get.isVisible), () => true)))
      artWmc.add(MSAjaxLink("img_red_circle", (target: AjaxRequestTarget) => (), (target: AjaxRequestTarget) => ())(MSCompSettings(() => (!saArtEnty.isQuantityGapBalanced() && linkMap.get("quantityGapLink").get.isVisible), () => true)))
      /*launch the Add Supplier dialog*/
      val doAddSupFunc = (target: AjaxRequestTarget) => {
        log.debug("Do show Add Supplier view")
        setSelectionData(item)
        mainPage.level_=("ArtLevel")
        val supSrchPanel = new SASuppSrchPanel(mainPage.modal.getContentId(), mainPage.modal, mainPage)
        supSrchPanel.doSupSrchExecute(target)
        mainPage.modal.setInitialWidth(610)
        mainPage.modal.setInitialHeight(250)
        mainPage.modal.setContent(supSrchPanel)
        //        target.appendJavaScript("Wicket.Window.get().center();")
        mainPage.openModal(supSrchPanel, target)
      }

      /*launch the Art Exchange dialog*/
      val doartExFunc = (target: AjaxRequestTarget) => {
        log.debug("Do show ArtEx view")
        setSelectionData(item)
        mainPage.saArtEx = new SAArtExchange(mainPage)
        val artEX = mainPage.saArtEx.getArtExPanel
        if (artEX.articleSPanelSuppAss.isExchArtLbEmpty) mainPage.showInfoMsg(mainPage.getKeyVal("osArticleNotFound"), target)
        mainPage.modal.setInitialWidth(920)
        mainPage.modal.setInitialHeight(600)
        mainPage.modal.setContent(artEX)
        mainPage.openModal(artEX, target)
      }

      val addSupDisable = MSAjaxLink("addSupDisable", doDisableFunc, doErrorFunc, artWmc)(MSCompSettings(() => mainPage.isHistoryData, () => false))
      val addSup = MSAjaxLink("addSup", doAddSupFunc, doErrorFunc, artWmc)(MSCompSettings(() => !mainPage.isHistoryData, () => !mainPage.isHistoryData))
      val isArtExEnable = (!mainPage.isHistoryData && saArtEnty.wishQuantity > 0)
      val artExDisable = MSAjaxLink("artExDisable", doDisableFunc, doErrorFunc, artWmc)(MSCompSettings(() => !isArtExEnable, () => false))
      val artEx = MSAjaxLink("artEx", doartExFunc, doErrorFunc, artWmc)(MSCompSettings(() => isArtExEnable, () => isArtExEnable))

      val dokeyFunc = (target: AjaxRequestTarget) => {

        setSelectionData(item)
        var diffQty = saArtEnty.orderQuantity - saArtEnty.wishQuantity
        var stkdif = if (saArtEnty.stockOrderQuantity >= diffQty) diffQty else saArtEnty.stockOrderQuantity

        val dcgap1 = saArtEnty.dcList.filter { _._quantityGap > 0 }.map { x => (x.dcNo, x.quantityGap) }
        if (stkdif > 0) {
          saArtEnty.dcList.foreach { x =>
            x.stockList.foreach {
              saOrd => doRunCalcRoutine(target, RootAppConstants.DC, saOrd, dcNo = x.dcNo, iskey = true)
            }
          }
        }
        if (diffQty != stkdif) {
          saArtEnty.dcList.foreach { x =>
            x.supplierList.foreach {
              saOrd => doRunCalcRoutine(target, RootAppConstants.DC, saOrd, dcNo = x.dcNo, iskey = true)
            }
          }
        }

        val dcgap2 = saArtEnty.dcList.filter { _._quantityGap > 0 }.map { x => (x.dcNo, x.quantityGap) }

        var gap = dcgap1 filterNot (dcgap2.contains((_)))
        var str = gap.foldLeft("")((c, r) => c + r._1 + ":" + r._2 + "  ")

        if (gap.size > 0 && mainPage.getSelFilterEntity().assortType != RootAppConstants.BBXDDSD) mainPage.showInfoMsg("Following DC's are removed with push qty after key distribution due to no maintenance of store share value " + str, target)
        else if (gap.size > 0) mainPage.showInfoMsg("Extra push qty after key distribution is removed for the stores those are not assigned with any share value", target)

        mainPage.buttonPanel.enableArtDcSaveStatus_=(true); mainPage.buttonPanel.enableNotifySuppStatus_=(true)
        mainPage.buttonPanel.enableSendOrdStatus_=(true); mainPage.buttonPanel.enableStoreSaveStatus_=(true)
        val iskey = _masterList.filter { x => x.dcList.filter { x => x.quantityGap > 0 }.size > 0 }.size > 0
        mainPage.buttonPanel.setArtDcKeyDist(iskey, target)

        populateChildRecords(target, saArtEnty)
        target add mainPage.buttonPanel.stWmc
        target add mainPage.buttonPanel.artWmc
        //        target add mainwmc

      }
      def getStores = saArtEnty.dcList.filter(x => x.quantityGap > 0).flatMap(_.stores).map(_.storeHierLfd).distinct
      val map = RootApp.getDistStList(mainPage.getSelFilterEntity.puar)
      def isStexists = getStores.filter { x => map.contains(x) }.size > 0

      def iskeyEnable = (!mainPage.isHistoryData && saArtEnty.dcList.filter { x => x.quantityGap>0 }.size>0)
      val key = MSAjaxLink("key", dokeyFunc, doErrorFunc, artWmc)(MSCompSettings(() => ((iskeyEnable && isStexists) && linkMap.get("factorCalcLink").get.isVisible), () => (iskeyEnable && isStexists)))
      val keyDisable = MSAjaxLink("keyDisable", doDisableFunc, doErrorFunc, artWmc)(MSCompSettings(() => ((!iskeyEnable || !isStexists) && linkMap.get("factorCalcLink").get.isVisible), () => false))

      /* @tobedone row highlight for repeatable view */

      //to generate alternate even odd rows whether it is article row or supplier row
      artWmc.add(new AttributeModifier("class", getCssClass(item.getIndex())))
      artWmc.add(new AttributeModifier("tabindex", (_masterList.indexOf(saArtEnty) + 1) + ""))

      val supRV = new RepeatingView("supList")
      saArtEnty.supplierList.foreach(supEle => generateSupRows(supEle, item, supRV, artWmc))
      item add (supRV)

      /** To capture the selected article in the data view */
      artWmc.add(new AjaxEventBehavior("onclick") {
        override def updateAjaxAttributes(attributes: AjaxRequestAttributes) {

          super.updateAjaxAttributes(attributes);

          attributes.getAjaxCallListeners().add(BlockingAjaxCallWithKeysListener());
        }
        def onEvent(target: AjaxRequestTarget) {
          doSelectOperation(item, target)
        }

      })

      <!-- MBO201204 -->
      artWmc.add(new TableClickSelectionBehavior("#pageList"))
      artWmc.add(new TableHighlightBehavior("#pageList"))

      item add artWmc
    }
  } //end of art list DataView object
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  artListDataView.setItemsPerPage(pageSize)
  if(mainPage.selFLEnty!=null){
  if( mainPage.selFLEnty.pageNo!=0)
  artListDataView.setCurrentPage(mainPage.selFLEnty.pageNo)
  }
  //end of createDataView  
  mainwmc.add(artListDataView)
  // the second parameter ensures that onClick on the table row the input field is selected
  // if that click is on the callStorePanelLink, a flag is set for this event, then the focus is set via this select, and in the onFocus 
  // the event for clicking on the link is handled
  mainwmc.add(new TableClickSelectionBehavior("#pageList")) //(this).find('input.inputdefault').select();
  mainwmc.add(new TableHighlightBehavior("#pageList"))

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
  def promoInfoDetails(promoId: String, window: ModalWindow) = {
    window.setTitle("Promotion");
    window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
      def onCloseButtonClicked(target: AjaxRequestTarget) = {
        true;
      }
    });
    var promoDetail: ArticlePromotionEntity = null
    if (!promoId.isEmpty()) {
      val promoDetailOption = new PromotionInfoGlue().getArtListPromoInfo(DateUtil.today, selectedArticle.avg, false).headOption
      promoDetailOption match {
        case Some(x) => promoDetail = promoDetailOption.head
        case None    => //Nothing to do
      }
      //promoDetail=mainPage.getSAReadGlue.getPromotionForOneArticle(selectedArticle)
    }
    var panel = new SAPromotionPanel(window, "content", selectedArticle, promoDetail)
    window.setContent(panel)
  }
  def generateSupRows(supEnty: SAOrderEntity, item: Item[SAArticleEntity], supRV: RepeatingView, parentRowWmc: RowWMC[_]) = {
    val supList = new RowWMC(supRV.newChildId(), item)
    supList.setOutputMarkupId(true)
    //to generate alternate even odd rows whether it is article row or supplier row
    supList.add(new AttributeModifier("class", getCssClass()))
    supRV.add(supList)

    val supWmc = MSWebMarkupContainer("supWmc")

    var supMSCSettings = MSCompSettings(() => linkMap.get("supNoLink").get.isVisible, () => true)
    val supNoWmc = MSWebMarkupContainer("supNoWmc", supEnty.supplierName)(supMSCSettings)
    supNoWmc.setOutputMarkupId(true)
    supNoWmc.setOutputMarkupPlaceholderTag(true)

    supNoWmc.add(MSRichGenTextField("supplierNo", VarModel(supEnty.supplierNo)).setVisible(linkMap.get("supNoLink").get.isVisible))
    supWmc add supNoWmc

    val isEditable = (!mainPage.isHistoryData && !(supEnty.ordStatus.equals(RootAppConstants.STATUS_ORDERED) || supEnty.ordStatus.equals(RootAppConstants.STATUS_EXP)))
    var oqMSCSettings = MSCompSettings(() => linkMap.get("orderQuantityLink").get.isVisible, () => isEditable)
    var ordQtyTxtBx = textBox("ordQtyTxt", VarModel(supEnty.orderQuantity, supEnty.orderQuantity_=), 2, oqMSCSettings, supEnty, item, parentRowWmc,supNoWmc)
    //ordQtyTxtBx.add(new PatternValidator("^(?=.+)(?:[1-9]\\d*|0)?(?:\\.\\d+)?$"))
    ordQtyTxtBx.isOldValReq_=(true)
    supWmc.add(ordQtyTxtBx)

    /*supWmc.add(new MSLabel("quantityGap", VarModel(supEnty.qtyGap)).setVisible(linkMap.get("quantityGapLink").get.isVisible))
    supWmc.add(new TrafficLight("taffLight", mainPage.getSignalCode(supEnty.qtyGap >= 0f)).setVisible(linkMap.get("quantityGapLink").get.isVisible))*/
val palfactor =new MSLabel("palFacNr", VarModel(supEnty.palFactor)).setVisible(linkMap.get("palFacLink").get.isVisible)
supEnty.saOrderPalFacNr_=(palfactor)
palfactor.setOutputMarkupId(true)
    palfactor.setOutputMarkupPlaceholderTag(true)

    supWmc.add(palfactor)
    val prevPal=new MSLabel("prePalNr", VarModel(supEnty.prevPal)).setVisible(linkMap.get("prevPalLink").get.isVisible)
    supEnty.saOrderPrevPal_=(prevPal)
    prevPal.setOutputMarkupId(true)
    prevPal.setOutputMarkupPlaceholderTag(true)

    supWmc.add(prevPal)
      val nextPal=new MSLabel("nextPalNr", VarModel(supEnty.nextPal)).setVisible(linkMap.get("nextPalLink").get.isVisible)
      supEnty.saOrderNextPal_=(nextPal)
        nextPal.setOutputMarkupId(true)
    nextPal.setOutputMarkupPlaceholderTag(true)
    supWmc.add(nextPal)

    
    
    var bubpMSCSettings = MSCompSettings(() => linkMap.get("mmsBubpLink").get.isVisible, () => isEditable)
    var bubuTxtBx = textBox("bubpTxt", VarModel(supEnty.bubp, supEnty.bubp_=), 4, bubpMSCSettings, supEnty, item, parentRowWmc,supWmc)
    //bubuTxtBx.add(new PatternValidator("^(?=.+)(?:[1-9]\\d*|0)?(?:\\.\\d+)?$"))
    supWmc.add(bubuTxtBx)
    
    supEnty.setOldBubp_=(supEnty.bubp) //UFM-461
    
    /*UFM-457: BUBP permanent Maintenance*/
    var cbBUBPPerm =  MSAjaxCheckBox("BUBPPerm", VarModel(supEnty.getBUBPPerm, supEnty.setBUBPPerm_=), (target: AjaxRequestTarget) => { supEnty.setBUBPPerm_=(supEnty.getBUBPPerm)}, supWmc)(MSCompSettings(() => true, () => (supEnty.getBUBPToCB)))
    cbBUBPPerm.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      override def onUpdate(target: AjaxRequestTarget) {
        supEnty.setBUBPPerm_=(supEnty.getBUBPPerm)
      }
    })

    val doDelSupFunc = (target: AjaxRequestTarget) => {
      try {
        log.info("Delete Supplier called at ARTICLE Level to supplier " + supEnty.supplierNo + " form article " + item.getModelObject().artNr)
        if (mainPage.saArtList._masterList.filter(ele => ele.getChangeType == StateChangeType.UPDATE || ele.getPriceChangeType == StateChangeType.UPDATE).size > 0) {
          log.info("SA Article save called before Supplier Delete Call")
          mainPage.getSACUDGlue.doSync4ArtLevel(mainPage.saArtList._masterList)
        }
        mainPage.getSACUDGlue.doDeleteSuplr(supEnty.tid_lief, supEnty.supplierNo, item.getModelObject().proArtId, item.getModelObject(), null)
        mainPage.operations.doArtDCRefresh(target)
        setArticleSelection(target)
      } catch {
        case e: Exception => {
          log.error("Selected Supplier Record:" + supEnty.supplierNo)
          log.error("Deletion of suppliers records is failed for a selected parent record (Article)", e)
        }
      }

    }

    val delSupDisable = MSAjaxLink("delSupDisable", doDisableFunc, doErrorFunc, supWmc)(MSCompSettings(() => !isEditable, () => false))
    val delSup = MSAjaxLink("delSup", doDelSupFunc, doErrorFunc, supWmc)(MSCompSettings(() => isEditable, () => isEditable))
    supList.add(supWmc)
  }

  /**
   * To do the selection operation
   */
  def doSelectOperation(item: Item[SAArticleEntity], target: AjaxRequestTarget) = {
    setSelectionData(item)
    populateChildRecords(target, selectedArticle)
    if (doLaunchStorePanel) {
      doLaunchStorePanel = false
      launchStorePanel(target, selectedArticle)
    }
  } //end of doSelectOperation

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", artListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) =>
      c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) =>
      {
        /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
    To re render the screen with same columns when user launches the screen next time.   */
        mainPage.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
        c.setVisible(s)
      },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)

      /* Set the proper parent once the page is changed.*/
      //      setProperParent(true, target)
      //      <!-- MBO201204-->
      doInitialize     
      selectedArticle = _masterList.isDefinedAt(artListDataView.getCurrentPage().toInt * pageSize) match {
        case true  => _masterList.get(artListDataView.getCurrentPage().toInt * pageSize)
        case false => log.error("Could not get the next page article"); null
      }

      populateChildRecords(target, selectedArticle)
      tabIndex = _masterList.size + 1
      setTextFieldIndex(artListDataView.getCurrentPage().toInt)
      artSelRow = 1
      target add mainwmc
      if (backToArtDc) {
        if (mainPage.artPage != 0) {
          artListDataView.setCurrentPage(mainPage.artPage)
          target.appendJavaScript("$('#pageList > tbody:nth-of-type(" + ((currArtIndex % pageSize) + 1) + ") > tr').click();")
        }
        backToArtDc_=(false)
      } else
        target.appendJavaScript("$('input[tabindex=" + (_masterList.size + 1) + "]').select();")

      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      //target.appendJavaScript("$('input[tabindex=0]').select();")
    } //end of onAjaxEvent 
  };
  mainwmc.add(artListPager)

  /**
   *  This method creates an ajax enabled input field
   */
  def textBox(markupid: String, model: IModel[Float], scale: Int, settings: MSCompSettings,
              supEnt: SAOrderEntity, item: Item[SAArticleEntity], wmc: RowWMC[_],supNoWmc: MSWebMarkupContainer): MSRichFloatTextField = {
    var textField: MSRichFloatTextField = null

    if (markupid.equals("ordQtyTxt")) {
      textField = MSRichFloatTextField(markupid, model, scale)(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1
    } else if (markupid.equals("bubpTxt")) {
      textField = MSRichFloatTextField(markupid, model, scale)(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      textField.add(new CurrencyPatternFieldValidator())
      textField.add(new AjaxEventBehavior("onBlur") {
        def onEvent(target: AjaxRequestTarget) {
          target.getPage().visitChildren(classOf[FeedbackPanel], new IVisitor[FeedbackPanel, Void]() {
            override def component(component: FeedbackPanel, visit: IVisit[Void]) {
              if (component.isVisibleInHierarchy() && component.anyMessage()) {
                target.appendJavaScript("$('input[tabindex=" + (tabIndex - 1) + "]').select()")
                target.add(component);
              }
            }
          })

        }
      })
      tabIndex += 1
    }

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        mainPage.removeMsg(target)
        val artEnty = item.getModelObject()
        // set Order Quantity that satisfying MOQ values
        markupid match {
          case "ordQtyTxt" => {
            var noDistStores = 0
            var fixedQty = 0f
            artEnty.dcList.foreach(ele => {
              noDistStores = noDistStores + ele.stores.filter(!_.fixed).size
            })
            val oldValue = textField.oldVal.getOrElse(0).toString.toFloat
            if (noDistStores > 0) {
              setOrderQuantity(artEnty, supEnt)
              if (oldValue != supEnt.orderQuantity) doRunCalcRoutine(target, RootAppConstants.ARTICLE, supEnt, wmc)
              mainPage.buttonPanel.enableArtDcSaveStatus_=(true); mainPage.buttonPanel.enableNotifySuppStatus_=(true)
              mainPage.buttonPanel.enableSendOrdStatus_=(true); mainPage.buttonPanel.enableStoreSaveStatus_=(true)

              target add mainPage.buttonPanel.stWmc
            } else {
              supEnt.orderQuantity_=(oldValue)
              mainPage.showInfoMsg(mainPage.getKeyVal("distIsNotAllowed"), target)
            }
            if(supEnt.palFactor !=null && !supEnt.palFactor.equals("") && !supEnt.palFactor.equals("0")){
            val tup=UFMUtils.getPrePalNPosPalFactor(if(supEnt.palFactor!=null && !supEnt.palFactor.equals(""))supEnt.palFactor.toInt else 0, supEnt.orderQuantity)
            supEnt.prevPal=tup._1.toString
            supEnt.nextPal=tup._2.toString
            mainPage.saDCPanel.mappingPaletFactor()
            }
          }
          case "bubpTxt" => {
            if (RootApp.priceDevPercBuyers.toFloat > 0 && (supEnt.bubp != 0.0 && (supEnt.bubp != supEnt.getOldBubp))) {
              var devPer = UFMUtils.getDeviationPercentage(supEnt.mmsBubp, supEnt.bubp)
              if (devPer > RootApp.priceDevPercBuyers.toFloat) target.appendJavaScript("if(!confirm( ' " + mainPage.getKeyValue("price_deviation", HashMap("precentage" -> RootApp.priceDevPercBuyers)) + "'  )){return $('input[tabindex=" + (tabIndex - 1) + "]').select();}")
              mainPage.buttonPanel.enableArtDcSaveStatus_=(true)
            } else {
              supEnt.bubp_=(supEnt.getOldBubp) //UFM-461
            }
          }
          case _ => //Nothing to do
        }
       // target add palfactor
        //target.add(supNoWmc)
        target.add(textField)
        target add mainPage.buttonPanel.artWmc
       // target add mainPage.saDCPanel.dcwmc
        target add (supEnt.saOrderNextPal,supEnt.saOrderPalFacNr,supEnt.saOrderPrevPal)
        target add wmc
       // target add mainwmc
        val iskey = _masterList.filter { x => x.dcList.filter { x => x.quantityGap > 0 }.size > 0 }.size > 0
        mainPage.buttonPanel.setArtDcKeyDist(iskey, target)
      } //end of onUpdate
      override def updateAjaxAttributes(attributes: AjaxRequestAttributes) {

        super.updateAjaxAttributes(attributes);

        attributes.getAjaxCallListeners().add(BlockingAjaxCallWithKeysListener());
      }
    })

    textField.add(
      new AjaxEventBehavior("onfocus") {
        def onEvent(target: AjaxRequestTarget) {
          doSelectOperation(item, target)
        }
      })

    if (tabIndex == _masterList.size + textFieldIndex + 1) {

      val javaScript =
        " if(event.keyCode == 9){ " +
          abstrBehave.getCallbackScript() +
          " } "

      textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
    }

    //QC41922,QC42447: Row selection and highlighting on Tabbing through fields    
    val js = "{ if ($(':focus').attr('id').indexOf('ordQtyTxt')==-1 || $(':focus').attr('id').indexOf('ordQtyTxt')==0) {" +
      "var element = $(':focus').parent().parent().parent().parent().children()[0];" +
      "if (!element.classList.contains('selected')){" +
      " $('#pageList > tbody > tr').removeClass('selected');" +
      "element.className = element.className + ' selected';" +
      "$('input:text').focus(function () { $(this).select(); } );" +
      " }" +
      "}" +
      "else if ($(':focus').attr('id').indexOf('bubpTxt')==-1 || $(':focus').attr('id').indexOf('bubpTxt')==0){" +
      "var element = $(':focus').parent().parent().parent().children()[0];" +
      "if (!element.classList.contains('selected')){" +
      "$('#pageList > tbody > tr').removeClass('selected');" +
      "element.className = element.className + ' selected';" +
      "$('input:text').focus(function () { $(this).select(); } );" +
      "}" +
      "}" +
      "}"

    textField.add(new AttributeModifier("onfocus", VarModel(js)))
    textField
  } //end of textField

  def setTextFieldIndex(currPageNo: Int, modifiedPageSize: Int = pageSize, refArtIndex: Int = _masterList.indexOf(selectedArticle)) = {
    val tmpRefArt = refArtIndex == _masterList.indexOf(selectedArticle) match {
      case true  => currPageNo * modifiedPageSize
      case false => refArtIndex
    }
    if (_masterList.size > 0) {
      val endIndex = (_masterList.size >= (currPageNo + 1) * modifiedPageSize) match {
        case true  => (tmpRefArt + modifiedPageSize - 1)
        case false => (_masterList.size % modifiedPageSize - 1)
      }
      textFieldIndex = 0
      for (i <- tmpRefArt to endIndex)
        _masterList.get(i).supplierList.foreach(art => textFieldIndex += 2)
    }
    textFieldIndex
  }

  /**
   * Run the calculation routine, and update the values accordingly.
   */
  def doRunCalcRoutine(target: AjaxRequestTarget, level: String, saOrd: SAOrderEntity, wmc: RowWMC[_] = null, dcNo: Int = -1, iskey: Boolean = false): Unit = {
    /** Call the calculation routine here and to the respective operations.*/
    log.debug("Calc routine begin")
    var map: Map[Int, Float] = null
    if (iskey) map = RootApp.getDistStList(mainPage.getSelFilterEntity.puar)
    /** Article assigned value is changed, call the calc routine, on article level */
    selectedArticle.doRunCalcRoutine(level, mainPage.calcRoutine, saOrd, dcNo, iskey = iskey, map = map)
    log.debug("Calc routine ends")
    /** To set the calculation fields, based on the newly modified wish and assigned stock */
    selectedArticle.evaluateCalcFields

    (wmc != null) match {
      case true => {
        (dcNo == -1) match {
          case true => populateChildRecords(target, selectedArticle)
          case false =>
            populateChildRecords(target, selectedArticle);
            saOrd.tempRemainingQuantity_=(saOrd.remainingQuantity - (saOrd.orderQuantity - saOrd.dbStockQuantity)); target add mainwmc
        }
        target add wmc
        target.appendJavaScript("$('#dcList > tbody > tr .findParents[tabindex=" + (mainPage.saDCPanel.currTabIndex + 1) + "]').select();")
      }
      case false => {
        populateChildRecords(target, selectedArticle)
        saOrd.tempRemainingQuantity_=(saOrd.remainingQuantity - (saOrd.orderQuantity - saOrd.dbStockQuantity))
        target add mainwmc
      }
    }

    tabIndex = _masterList.size + 1
    //target.appendJavaScript("$('#pageList > tbody:nth-of-type(" + selectedRow + ") > tr').click();")
    target.appendJavaScript("$('#pageList > tbody > tr').removeClass('selected');")
    target.appendJavaScript("$('#pageList > tbody:nth-of-type(" + artSelRow + ") ').find('tr:first').addClass('selected');")
  } //end of doRunCalcRoutine  

  /** Set Order Quantity that satisfying MOQ values */
  def setOrderQuantity(artEnty: SAArticleEntity, supEnt: SAOrderEntity): Unit = {
    log.info("Order Quantity Entered before Moq Roundup is " + supEnt.orderQuantity)
    log.info("Supplier MOQ: " + supEnt.supplierMoq + "and Order factor is :" + supEnt.supplierOrderFactor)
    val ordFactMoqList = ListBuffer[Float]()
    val noOrdFactMoqList = ListBuffer[Float]()

    artEnty.dcList.foreach(dcEle => {
      log.info("DC MOQ is :" + dcEle.dcMoq + " and multiple is " + dcEle.dcOrderFactor)
      dcEle.supplierList.foreach(supEle => (supEle.supplierNo == supEnt.supplierNo) match {
        case true => {
          (dcEle.dcOrderFactor) match {
            case JBoolean.TRUE => ordFactMoqList.+=(dcEle.dcMoq); case _ => noOrdFactMoqList.+=(dcEle.dcMoq)
          }
          (supEle.supplierOrderFactor) match {
            case JBoolean.TRUE => ordFactMoqList.+=(supEle.supplierMoq); case _ => noOrdFactMoqList.+=(supEle.supplierMoq)
          }
        }
        case _ =>
        /**Nothing done*/
      })
    })

    val moq = if (ordFactMoqList.size > 0) UFMUtils.lcmm(ordFactMoqList) else 0f
    val maxNoOrdFact = if (noOrdFactMoqList.size > 0) UFMUtils.lcmm(noOrdFactMoqList) else 0f

    val minValue = if (moq > 0 && maxNoOrdFact > 0 && moq < maxNoOrdFact) { val res = maxNoOrdFact / moq; if (res > res.intValue()) moq * (res.intValue() + 1) else moq * res }
    else if (moq > 0) moq else if (maxNoOrdFact > 0) maxNoOrdFact else 1f

    /** Implementing moq factor for the entered grQty */
    if (supEnt.orderQuantity > 0 && supEnt.orderQuantity <= minValue) supEnt.orderQuantity_=(minValue)
    else if (moq > 0 && supEnt.orderQuantity > 0) supEnt.orderQuantity_=(UFMUtils.getRounded2MOQNew(supEnt.orderQuantity.toFloat, moq, true))
    else if (maxNoOrdFact > 0 && supEnt.orderQuantity > minValue) supEnt.orderQuantity
    log.info("Order Quantity Entered after Moq RoundUp  is " + supEnt.orderQuantity)
  }

  /**
   * To set the selection data, to capture the  selected article, current art index and current art index on page
   */
  def setSelectionData(item: Item[SAArticleEntity]) = {
    selectedArticle = item.getModelObject()
    artSelRow = item.getIndex() + 1
    currArtOnPaginatorIndex = item.getIndex() + 1
    currArtIndex = _masterList.indexOf(selectedArticle)
  }

  /**
   * To set the selection data, to capture the  selected article, current art index and current art index on page
   */
  def setSupSelectionData(item: Item[SAOrderEntity]) = {
    currArtOnPaginatorIndex = item.getIndex() + 1
    // currArtIndex = _masterList.indexOf(selArtEnty)
  } //setSelectionData

  /**
   * To populate the list of child records (CutOffTimes) based on the selected parent
   */
  def populateChildRecords(target: AjaxRequestTarget, selArtEntity: SAArticleEntity): Unit = {
    try {
      if (selArtEntity != null) {
        /** To set the article title, for store panel */
        setArticleTitleInfo(selectedArticle)
        mainPage.saDCPanel.dcmasterList.clear
        mainPage.saDCPanel.dcmasterList.++=(selArtEntity.dcList)
        /** Clear the existing child records if any */
        mainPage.saDCPanel.sortingEntities
        mainPage.saDCPanel.txtFieldIndex = mainPage.saDCPanel.dcPanelStartIndex + mainPage.saDCPanel._dcmasterList.size + 1
        target.add(mainPage.saDCPanel.dcwmc)
      } //end of null check.
    } catch {
      case e: Exception => {
        log.error("Selected Parent Record:" + selectedArticle)
        log.error("Population of chaild records (DC data) is failed for a selected parent record (Article)", e)
      }
    } //end of try
  } //end of populateChildRecords  

  /**
   * For any initialization operations.
   */
  def doInitialize = {
    try {
      if (_masterList.size > 0) {
        if (selectedArticle == null) selectedArticle = _masterList.head
        currArtIndex = _masterList.indexOf(selectedArticle)
      } //end of size check.

      /* To initiate the article title for store panel header */
      storeArtTile = setArticleTitleInfo(selectedArticle)
    } catch {
      case e: Exception => log.error(" Aricle list initialization failed:", e)
    }
  } //end of doInitialize

  /**
   * To get the next subsystem number
   * If next is not there, it will return -1
   */
  def getPreviousArticle(): SAArticleEntity = {
    var result: SAArticleEntity = null
    try {
      if (selectedArticle != null) {
        if (currArtIndex > 0) {
          currArtIndex = (currArtIndex - 1)
          result = _masterList.get(currArtIndex)
          setArticleTitleInfo(result)
          log.debug("Previous Selected Art No:" + result.artNr)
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
  def getCurrentIndexArticle(): SAArticleEntity = {
    var result: SAArticleEntity = null
    try {
      if (selectedArticle != null && currArtIndex >= 0) {
        result = _masterList.get(currArtIndex)
        //log.debug("Current index article: Art No:" + result.artNr)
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
  def getNextArticle(): SAArticleEntity = {
    var result: SAArticleEntity = null
    try {
      if (selectedArticle != null) {
        if (currArtIndex < (_masterList.size - 1)) {
          currArtIndex = (currArtIndex + 1)
          result = _masterList.get(currArtIndex)
          setArticleTitleInfo(result)
          // log.debug("Next Selected Art No:" + result.artNr)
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
  def setArticleTitleInfo(artEnt: SAArticleEntity): String = {
    if (selectedArticle != null) {
      storeArtTile = (mainPage.getKeyVal("artInfoArticle") + emptyStr + artEnt.artNr + emptyStr + mainPage.getKeyVal("artInfoVar") + emptyStr + artEnt.varNr + emptyStr + mainPage.getKeyVal("artInfoBundle") +
        emptyStr + artEnt.gebiNr + emptyStr + mainPage.getKeyVal("artInfoSubSysNo") + emptyStr + artEnt.subSys + emptyStr + mainPage.getKeyVal("artInfoDescription") +
        emptyStr + artEnt.desc)
    }
    storeArtTile
  } //end of getArticleTitleInfo

  /**
   * To launch the store panel for a selected subsystem article number
   */
  def launchStorePanel(target: AjaxRequestTarget, selArtEnty: SAArticleEntity): Unit = {
    try {
      /* To set the header caption for stock details getKeyVal("")*/
      storeArticleLblInfo = (mainPage.getKeyVal("artInfoArticle") + selArtEnty.artNr + " " + mainPage.getKeyVal("artInfoVar") + selArtEnty.varNr + " " + mainPage.getKeyVal("artInfoBundle") +
        selArtEnty.gebiNr + " " + mainPage.getKeyVal("artInfoDescription") + (if (selArtEnty.desc == null) "" else selArtEnty.desc.trim) + " ")
      //  + (if (selArtEnty.sortText == null) "" else selArtEnty.sortText.trim) + "/" + (if (selArtEnty.sizeText == null) "" else selArtEnty.sizeText.trim))

      mainPage.getSAReadGlue.getArtLvlStrComments(selArtEnty.proArtId, selArtEnty.dcList)

      /*@tobedone, can be done in one line */
      val dcMap = new HashMap[Int, List[SAStoreEntity]]()
      selArtEnty.dcList.foreach(ele => {
        mainPage.setSalesOpenStockInfo(ele.stores, selArtEnty)
        dcMap.put(ele.dcNo, ele.stores.toList)
      })

      /* To prepare the title of each dc as follows, gives the map[dc_id, dc_title]   
  		 <DCNumber> / Order Factor: <MOQ of WH> || <multiple checkbox> / Rem.Stock:<Rem. Stock DC level> */
      var dcTitlesMap = getCurrentIndexArticle.dcList.groupBy(_.dcNo).mapValues(f => {
        val ordFactor = if (f(0).dcOrderFactor) "X" else " "
        (mainPage.getKeyVal("artInfoDC") + " " + f(0).dcNo + " / " + mainPage.getKeyVal("saOrderFactor") + mainPage.numFormat.format(f(0).dcMoq) + "[" + ordFactor + "]")
      })

      var isStorePanelShown = false
      dcMap.foreach(ele => if (ele._2.size > 0) isStorePanelShown = true else dcMap.-=(ele._1))

      if (isStorePanelShown) {
        /* Get the Access to the StorePanel and call the method to set the new DCData */
        val storePanel = mainPage.storeBlock.get("saStorePanel").asInstanceOf[SAStorePanel]
         storePanel.storePromoList = mainPage.storePromoList
       // storePanel.setPromoData(selArtEnty.artNr, selArtEnty.varNr, selArtEnty.gebiNr, mainPage.selFLEnty.deliveryDaySID)
        storePanel.setDCData(dcMap, dcTitlesMap)
        selectedArticle = selArtEnty
        /* To show the store view */
        mainPage.showStoreView(target, selArtEnty.supplierList.filter(enty => enty.getChangeType == StateChangeType.UPDATE).size > 0)
      } else mainPage.showInfoMsg("No Stores available.!", target)

      //To select the store view article in artDC page of SA

      /* To set the store save and export button status in next/previous navigation or direct launch, 
	     * based on modified/updated store status */
      /*  mainPage.setStoreSaveBtnStatus(selArtEnty.isStoreUpdated(), target)
      if (selArtEnty.isStoreCaclRequired()) {
        mainPage.setStoreSaveBtnStatus(true, target)
        selArtEnty.setStoreUpdateStatus()
        mainPage.setCalcBtnStatus(true, target)
      }*/
    } catch {
      case e: Exception => {
        log.error("Selected article (artNo, varNo, bundNo):" + selArtEnty.artNr + selArtEnty.varNr + selArtEnty.gebiNr)
        log.error("Failed to launch the store panel:", e)
      } //end of case  		
    } //end of try
  } //end of launchStorePanel
  /**To preserve selection of article after refresh opration*/
  def setArticleSelection(target: AjaxRequestTarget) {
    target.appendJavaScript("$('#pageList > tbody:nth-of-type(" + artSelRow + ") > tr').click();")
  }

  def getNextPageWithSuppliers() = {
    var pageWithSuppliers = artListDataView.getPageCount()
    var artRef = artListDataView.getCurrentPage().toInt * pageSize
    var flag = false
    for (i <- artListDataView.getCurrentPage().toInt + 1 to artListDataView.getPageCount().toInt) {
      if (!flag) {
        artRef += pageSize
        setTextFieldIndex(i, refArtIndex = artRef) >= 2 match {
          case true => {
            pageWithSuppliers = i
            flag = true
          }
          case false => /* Nothing to do */
        }
      }
    }
    (pageWithSuppliers + 1)
  }

  def pageWithSup(currPg: Int, totalPages: Int) = {
    var currPage = currPg
    var textIndex = 0
    var nxtPage = 0
    breakable {
      while (textIndex == 0) {
        textIndex = 0
        ((currPage + 1) < totalPages) match {
          case true => {
            artListDataView.setCurrentPage(currPage + 1)
            nxtPage = artListDataView.getCurrentPage().toInt
            log.info("nxtPage " + nxtPage)
            val rowCount = artListDataView.getViewSize().toInt
            val artIndex = nxtPage * pageSize.toInt
            for (i <- artIndex until (artIndex + rowCount))
              _masterList.get(i).supplierList.foreach(art => textIndex += 2)
            currPage = nxtPage
          }
          case false => break
        }
      }
    }
    (nxtPage, textIndex)
  }

  /** This method is used to set button status in button panel based on selection of IBC headCheck boxes */
  def blockHeadCheckFunct(target: AjaxRequestTarget) {
    if (_masterList != null || !_masterList.isEmpty) {
      _masterList.foreach { ele =>
        ele.changeType = StateChangeType.UPDATE
      }
      mainPage.buttonPanel.enableArtDcSaveStatus_=(true)
      target add mainPage.buttonPanel.stWmc
      target add mainPage.buttonPanel.artWmc
      target add mainwmc

    }

  }
   
  
   /** This method is used to set button status in button panel based on selection of IBC headCheck boxes */
  def spsmHeadCheckFunct(target: AjaxRequestTarget) {
    if (_masterList != null || !_masterList.isEmpty) {
      
      target add mainPage.buttonPanel.stWmc
      target add mainPage.buttonPanel.artWmc
      target add mainwmc

    }

  }
}