package net.metrosystems.ufm.stockassignment.comp
import net.metrosystems.base.web._
import java.lang.Override
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConversions.seqAsJavaList
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import scala.math._
import scala.math.BigDecimal
import org.apache.wicket.Component
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.markup.html.form.AjaxCheckBox
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.model.IModel
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.image.FairShareCalc
import net.metrosystems.base.web.component.image.TrafficLight
import net.metrosystems.base.web.component.label.MSFloatLabel
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.calc.CalcRoutine
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import net.metrosystems.ufm.stockassignment.entity.StockAssignArtListPromoEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignArticleEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignDCEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignStoreEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignmentArticleGlue
import org.apache.wicket.AttributeModifier
import net.metrosystems.ufm.stockassignment.entity.StockAssignStockDetailsGlue
import net.metrosystems.ufm.stockassignment.entity.StockOrderEntity
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.UFMLogger
import StockAssignmentArtList.log
import org.apache.wicket.spring.injection.annot.SpringBean
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.order.dao.OrderService
import org.joda.time.DateTime
import org.apache.wicket.behavior.AttributeAppender
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.markup.ComponentTag
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.ufm.common.util.ArticlePromotionEntity
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import net.metrosystems.ufm.stockassignment.entity.StockAssignArticleEntity
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.converter.BigDecimalConverter
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.model.Model
import net.metrosystems.base.web.component.image.FactorCalc
import net.metrosystems.ufm.stockassignment.entity.StockAssignStoreEntity
import net.metrosystems.ufm.stockassignment.entity.SplitEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignDCEntity
import scala.util.control.Breaks.{ break, breakable }

/** Companion object */
object StockAssignmentArtList {
  val redCircle = new ContextRelativeResource("img/icons/red-circle.png")
  val greenCircle = new ContextRelativeResource("img/icons/green-circle.png")
  val log = UFMLogger.namedLog(classOf[StockAssignmentArtList].getCanonicalName())  
}

/** Companion class */
class StockAssignmentArtList(id: String, var masterList: List[StockAssignArticleEntity], mainPage: StockAssignmentScreen) extends StockAssignArtDCBasePanel(id) {
  var articleGlue = new StockAssignmentArticleGlue()
  var calcRoutine = new CalcRoutine()
  var articlePromoList: ListBuffer[ArticlePromotionEntity] = ListBuffer()
  var isNegStockExist = false
  val filterEntity = mainPage.getSelFilterEntity()

  val emptyStr = " "
  val modalPromoDia = new MSModalWindow("modalPromoDia")
  val modalPromoPanel = new StockAssignPromoPanel(modalPromoDia.getContentId, modalPromoDia)
  modalPromoDia.setContent(modalPromoPanel)
  override def onInitialize() {
    super.onInitialize()
    this.add(modalPromoDia)
  }

  var errMsg = ""
  var errorBlurCounter = 0
  /* To capture the page number of Article list data view pager */
  var currArtListPage = 1
  /* Size of the page in page navigator for article list data view */
  var pageSize = 20
  val _masterList: ListBuffer[StockAssignArticleEntity] = new ListBuffer()
  //if(masterList.size > 4) _masterList.++=:(masterList.slice(0, 4)) else //only for testing
  /* Sort the master list articles in ascending order */
  _masterList.++=:(masterList.sortWith((a, b) => (a._artNo < b._artNo)))

  /*To get negative remStock articles and shown on top of the screen for UFM-295*/
  def mixedArtList(artList: ListBuffer[StockAssignArticleEntity]) = {
    val negativeRemStockList = artList.map(eleArt => {
      eleArt.dcEntities.flatMap(eleDC => eleDC.orderList
        .map(eleOrd => if (eleOrd.remStock() < (-eleDC.moq)) { eleArt.negativeRemStock_=(true); eleOrd } ));
      eleArt
    }).filter(_.isNegativeRemStockExist)
    val finalMasterList = negativeRemStockList ++ (artList diff negativeRemStockList)
    finalMasterList
  }
 val result = mixedArtList(_masterList)
  _masterList.clear
  _masterList.++=(result)
  /* Variables which will be used in store panel functionality like, 
   * next and previous store view navigation*/
  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1
  var doLaunchStorePanel = false

  // callback Wicket from Javascript after the tab Event on last Textfield ...

  val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      log.info("called AbstactDefaultBehavior ... ")
      currArtOnPaginatorIndex = 1
      currArtIndex = _masterList.indexOf(selectedArticle)
      target.appendJavaScript("$('input[name=next]').click();")
    }
  }

  val abstrBehave1 = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      log.info("called AbstactDefaultBehavior ... ")
      currArtOnPaginatorIndex = 1
      currArtIndex = _masterList.indexOf(selectedArticle)
      target.appendJavaScript("$('input[name=previous]').click();")
    }
  }
  add(abstrBehave)
  add(abstrBehave1)

  /* Used in store panel, to change the title while navigating articles.*/
  var storeArtTile = ""

  val stockAssignmentArtListForm = new Form("stockAssignmentArtListForm")
  this add (stockAssignmentArtListForm)
  stockAssignmentArtListForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")

  mainwmc.setOutputMarkupId(true)
  stockAssignmentArtListForm.add(mainwmc)

  /* This attribute holds the currently selected article for which the DC information is shown
     By making it an attribute, it is possible to access it also in the DC or Store Panel */
  var selectedArticle: StockAssignArticleEntity = null

  /* This will be used in store details panel */
  var storeArticleLblInfo = ""
  var isHeadchecksel= false
  var isAllSelected = false
    
  val blockHeadCheck = MSAjaxCheckBox("IBCheadcheck",VarModel(isHeadchecksel, (bool: Boolean) =>
    {
      isHeadchecksel=(bool); _masterList.foreach(_.setIBCheck_=(isHeadchecksel))
    }), (target: AjaxRequestTarget) => { log.debug("headcheck" + isAllSelected);  blockHeadCheckFunct(target);
      mainPage.setArtDcSaveBtnStatus(true, target)
    target add mainwmc }, mainwmc)(MSCompSettings(() => linkMap.get("blockLink").get.isVisible, () => !mainPage.isHistoryData))

    val blockHeadCheckList =_masterList.filter(_.getIBCheck == true )
    if(blockHeadCheckList.size == _masterList.size) isHeadchecksel =true else isHeadchecksel =false
  /**
   *  Create a exchange article modal window component and add it to the Panel
   */
  var modal = new ModalWindow("modal")
  stockAssignmentArtListForm.add(modal)

  /* Set the initial values if required, to any variables */
  doInitialize

  /* Create Header List
   The Header is created by adding AJAX Links to a WebMarkupContainer
   Additionally we add the IDs of the Links to a ListMap
   This ListMap is later used during the population of the data to decide if the column shall be visible or not
   If the Header column is visible then the data column shall also be visible 
   and the other way round. */

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();
  mainwmc add createIndicatingAjaxLink("sortgroupLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("merchandizegroupLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bundleNumberLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("subsysNumberLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("articleDescriptionLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sortTextLnk", linkMap)
  var sizetext=createIndicatingAjaxLink("sizeTextLnk", linkMap)
  mainwmc add sizetext
  mainwmc add createIndicatingAjaxLink("contentBuyingBundleLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sperrStatusLnk", linkMap)

  mainwmc add createIndicatingAjaxLink("storeQuantityLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("assignedStockQtyLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("fairShareCalcLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("factorCalcLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("quantityGapLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("availableStockLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("advertisementIdLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("blockLink", linkMap)
  mainwmc add createIndicatingAjaxLink("artExchangeLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("ufmStockLnk", linkMap)

  //mainwmc add createIndicatingAjaxLink("stocOrdReqLnk", linkMap)

  /* Select all articles check box component and function */
  var allArtReqForOrd = false
  MSAjaxCheckBox("ordReqCheck", VarModel(allArtReqForOrd,
    (bool: Boolean) => {
      allArtReqForOrd_=(bool);
      _masterList.foreach(_.stocOrdReq_=(allArtReqForOrd))

    }),
    (target: AjaxRequestTarget) => {
      mainPage.setStocOrdReqBtnStatus(allArtReqForOrd, target)
      target add mainwmc
    }, mainwmc)(MSCompSettings(() => true, () => (!mainPage.isHistoryData)))
    
     /** This method is used to set button status in button panel based on selection of IBC headCheck boxes */
  def blockHeadCheckFunct(target: AjaxRequestTarget){
    if (_masterList!= null || !_masterList.isEmpty){
    _masterList.foreach{ele =>
        ele.changeType = StateChangeType.UPDATE
      }     
     mainPage.setStoreSaveBtnStatus(true,target)
       target add mainwmc
    }   
  }
  
  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable], addToMap: Boolean = true) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Clear the master list */
        masterList = Nil; masterList.++=(_masterList.toList);
        _masterList.clear();

        /* prepend the newly added articles to the existing master list */
        /* _masterList.filter(_.getChangeType == StateChangeType.ADD).toList.foreach(ele => 
                                         if(!masterList.contains(ele)) masterList = masterList.:::(List(ele))) */
        /* Sorting shall be done for any of the other columns 
           First clear the current list */
        /* _masterList.clear(); */

        var sortingAlg = this.getId() match {
          case ("sortgroupLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.sortgroup < a2.sortgroup) true else false
          case ("sortgroupLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.sortgroup > a2.sortgroup) true else false
          case ("merchandizegroupLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) == 0) if (a1.avg.compareTo(a2.avg) < 0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) < 0) true
            else false
            case ("merchandizegroupLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) == 0) if (a1.avg.compareTo(a2.avg) > 0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) > 0) true
            else false

          case ("artnoLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.artNo < a2.artNo) true else false
          case ("artnoLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.artNo > a2.artNo) true else false
          case ("varnoLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.varNo < a2.varNo) true else false
          case ("varnoLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.varNo > a2.varNo) true else false
          case ("bundleNumberLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.bundleNo < a2.bundleNo) true else false
          case ("bundleNumberLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.bundleNo > a2.bundleNo) true else false
          case ("subsysNumberLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.subSysNo < a2.subSysNo) true else false
          case ("subsysNumberLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.subSysNo > a2.subSysNo) true else false
          case ("articleDescriptionLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => {
            if (a1.articleDesc == null) true else if (a2.articleDesc == null) false else if (a1.articleDesc < a2.articleDesc) true else false
          }
          case ("articleDescriptionLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => {
            if (a1.articleDesc == null) false else if (a2.articleDesc == null) true else if (a1.articleDesc > a2.articleDesc) true else false
          }
          case ("sortTextLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => {
            if (a1.sortText == null) true else if (a2.sortText == null) false else if (a1.sortText < a2.sortText) true else false
          }
          case ("sortTextLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => {
            if (a1.sortText == null) false else if (a2.sortText == null) true else if (a1.sortText > a2.sortText) true else false
          }
          case ("sizeTextLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => {
            if (a1.sizeText == null) true else if (a2.sizeText == null) false else if (a1.sizeText < a2.sizeText) true else false
          }
          case ("sizeTextLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => {
            if (a1.sizeText == null) false else if (a2.sizeText == null) true else if (a1.sizeText > a2.sizeText) true else false
          }
          case ("contentBuyingBundleLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.cbb < a2.cbb) true else false
          case ("contentBuyingBundleLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.cbb > a2.cbb) true else false
          case ("storeQuantityLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.wishQty < a2.wishQty) true else false
          case ("storeQuantityLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.wishQty > a2.wishQty) true else false
          case ("assignedStockQtyLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.assQty < a2.assQty) true else false
          case ("assignedStockQtyLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.assQty > a2.assQty) true else false
          case ("fairShareCalcLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.quantityGapForDisplay < a2.quantityGapForDisplay) true else false
          case ("fairShareCalcLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.quantityGapForDisplay > a2.quantityGapForDisplay) true else false
          
          case ("factorCalcLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.quantityGapForDisplay < a2.quantityGapForDisplay) true else false
          case ("factorCalcLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.quantityGapForDisplay > a2.quantityGapForDisplay) true else false
//          
          
          case ("quantityGapLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.quantityGapForDisplay < a2.quantityGapForDisplay) true else false
          case ("quantityGapLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.quantityGapForDisplay > a2.quantityGapForDisplay) true else false
          case ("availableStockLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.remQty < a2.remQty) true else false
          case ("availableStockLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.remQty > a2.remQty) true else false
          //case ("stocOrdReqLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.stocOrdReq < a2.stocOrdReq) true else false
          //case ("stocOrdReqLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.stocOrdReq > a2.stocOrdReq) true else false
          case ("ufmStockLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.ufmStock < a2.ufmStock) true else false
          case ("ufmStockLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.ufmStock > a2.ufmStock) true else false
          
          case ("advertisementIdLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => {
            if (isInPromotion(articlePromoList, a1)) true else !(isInPromotion(articlePromoList, a2))
          }
          case ("advertisementIdLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => {
            if (isInPromotion(articlePromoList, a1)) false else (isInPromotion(articlePromoList, a2))
          }
          case ("sperrStatusLnk") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.sperrStatus < a2.sperrStatus) true else false
          case ("sperrStatusLnk") => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.sperrStatus > a2.sperrStatus) true else false

          case ("blockLink") if ascendingSort => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.getIBCheck < a2.getIBCheck) true else false
          case ("blockLink")  => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => if (a1.getIBCheck > a2.getIBCheck) true else false

          
          case _ => (a1: StockAssignArticleEntity, a2: StockAssignArticleEntity) => true
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        //quantity specific filtering
        def quantitySortAndFilter(predicate: StockAssignArticleEntity => Boolean) {
          _masterList.appendAll(masterList.filter(predicate).sortWith(sortingAlg))
          _masterList.appendAll(masterList.filterNot(predicate))
        }

        this.getId() match {
          case ("storeQuantityLnk")    => quantitySortAndFilter(_.wishQty != 0)
          case ("assignedStockQtyLnk") => quantitySortAndFilter(_.assQty != 0)
          case _                       => _masterList.appendAll(masterList.sortWith(sortingAlg))
        }

        /* now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
        //        mainwmc.addOrReplace(artListDataView)

        /* tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    //to set user preferred column in panel 
    mainPage.rootSession.setUserPreferedColInPanel(msiAjaxLink, id, this)

    msiAjaxLink.setOutputMarkupId(true)
    if (addToMap) linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  /* To create the article list data view */
  var ldv = new ListDataProvider[StockAssignArticleEntity](_masterList)

  /* **********
   *  article sql
   */

  val artExOnError = (target: AjaxRequestTarget) => { log.debug("Lauch article exchange panel,  throw an Error.") }
  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  var artListDataView = new DataView[StockAssignArticleEntity]("artList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[StockAssignArticleEntity]) {
      /* Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      /* This WebMarkupContainer will hold a master record and all of the detail records
           this is necessary if one needs to do something which shall effect a master record 
           and all its detail records e.g. even/odd colorscheme */
      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedArticle)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      wmc.setOutputMarkupId(true)
      item add wmc

      val stockAssignArticleEntity = item.getModelObject()
      /*To get negative remStock articles and shown on top of the screen with red color for UFM-295*/
      stockAssignArticleEntity.isNegativeRemStockExist match {
        case true  => wmc add (getReDistActive2AttModifier)
        case false =>
      }
      /* Creating columns for the master record in the article table. 
           dummy columns are necessary, as some columns will have no values in the master record, 
           but it is needed to be able to hide and show the columns. */
      wmc.add(new MSLabel("sortgroup", VarModel(if (stockAssignArticleEntity.sortgroup == 0) "" else stockAssignArticleEntity.sortgroup)).setVisible(linkMap.get("sortgroupLnk").get.isVisible))
      wmc.add(new MSLabel("merchandizegroup", VarModel(stockAssignArticleEntity.merchGrp)).setVisible(linkMap.get("merchandizegroupLnk").get.isVisible))
      wmc.add(new MSLabel("artno", VarModel(stockAssignArticleEntity.artNo)).setVisible(linkMap.get("artnoLnk").get.isVisible))
      wmc.add(new MSLabel("varno", VarModel(stockAssignArticleEntity.varNo)).setVisible(linkMap.get("varnoLnk").get.isVisible))
      wmc.add(new MSLabel("bundleNumber", VarModel(stockAssignArticleEntity.bundleNo)).setVisible(linkMap.get("bundleNumberLnk").get.isVisible))
      wmc.add(new MSLabel("articleDescription", VarModel(stockAssignArticleEntity.articleDesc)).setVisible(linkMap.get("articleDescriptionLnk").get.isVisible))
      wmc.add(new MSLabel("subsysNumber", VarModel(if (stockAssignArticleEntity.subSysNo == 0) "" else stockAssignArticleEntity.subSysNo)).setVisible(linkMap.get("subsysNumberLnk").get.isVisible))
      if(RootApp.sortFullTextCheck(filterEntity.puar)!=null){
       var str=""
       val sortText = if (stockAssignArticleEntity.fullsortText != null) stockAssignArticleEntity.fullsortText else ""
       if(sortText.length>=60){
        str=sortText.substring(0,29)+"\n"+sortText.substring(29,60)
        log.info("hhhhh"+str)
       }
       else if(sortText.length<60 && sortText.length>29){
        str=sortText.substring(0,29)+"\n"+sortText.substring(29,sortText.length)
       }
       else{ str=sortText}
      wmc.add(new MSLabel("sortText", VarModel(str)).add(new AttributeModifier("title", sortText)).setVisible(linkMap.get("sortTextLnk").get.isVisible))
      var sizeTextMSCSettings = MSCompSettings(()=>false)
      sizetext.setVisible(false)
      wmc.add(MSLabel("sizeText", VarModel(stockAssignArticleEntity.sizeText))(sizeTextMSCSettings))
      }
      else{
       wmc.add(new MSLabel("sortText", VarModel(stockAssignArticleEntity.sortText)).setVisible(linkMap.get("sortTextLnk").get.isVisible))
       wmc.add(new MSLabel("sizeText", VarModel(stockAssignArticleEntity.sizeText)).setVisible(linkMap.get("sizeTextLnk").get.isVisible))
      }
      wmc.add(new MSLabel("contentBuyingBundle", VarModel(stockAssignArticleEntity.cbb)).setVisible(linkMap.get("contentBuyingBundleLnk").get.isVisible))
      wmc.add(new MSLabel("sperrStatus", VarModel(if (stockAssignArticleEntity.sperrStatus == 2) "2" else "")).setVisible(linkMap.get("sperrStatusLnk").get.isVisible))
      // via javascript is clicking on the row selecting the textbox. therefore the onfocus of that is called.
      // if the Link would remove the correspondend textbox, an InternalServerError would come up
      // therefore the link only sets a flag and the real event (calling anohter page) is handled in the onfocus method of the textbox

      val callStorePanelLnk = MSAjaxLink("callStorePanelLnk",
        (target: AjaxRequestTarget) => {
          /* If history, the store panel has to be launched for  store qty link click.*/
          //          if (!mainPage.isHistoryData) {
          doLaunchStorePanel = true
          doSelectOperation(item, target)

          //          }
        })

      def getBoxQtyModel = {
        if (RootApp.sqsBoxCap(filterEntity.puar.toInt).equalsIgnoreCase("1") && stockAssignArticleEntity.dcEntities.head.orderFactor == true && stockAssignArticleEntity.kgPiece == 1) {
       //   val wishQtyList = stockAssignArticleEntity.dcEntities.map(ele => if(ele.orderFactor ) mainPage.getOneDicimal(ele.wishQty / ele.moq) else ele.wishQty)
       //   val tempWishQty = wishQtyList.foldLeft(0f)(_ + _)
       //   stockAssignArticleEntity.wishQtyTemp_=(tempWishQty)
           val wishQty = stockAssignArticleEntity.wishQty
          val tempWishQty = UFMUtils.getTwoDicimal1(wishQty / stockAssignArticleEntity.dcEntities.head.moq)
          VarModel(tempWishQty)
        } else VarModel(UFMUtils.getTwoDicimal1(stockAssignArticleEntity.wishQty))

      }
      val modelBoxOrNot = getBoxQtyModel
      val storeQuantity = getMSFloatLabel("storeQuantity", modelBoxOrNot, 2)
      callStorePanelLnk.setEnabled(!mainPage.isHistoryData)
      callStorePanelLnk.add(storeQuantity.setVisible(linkMap.get("storeQuantityLnk").get.isVisible))
      wmc.add(callStorePanelLnk)

      var assQtyMSCSettings = (MSCompSettings(() => true, () => (if(mainPage.pushthrough) false else if(mainPage.isHistoryData) false else true)))
      if(RootApp.sqsBoxCap(filterEntity.puar.toInt).equalsIgnoreCase("1") && stockAssignArticleEntity.dcEntities.head.orderFactor == true && stockAssignArticleEntity.kgPiece==1){
      val dcMoq = stockAssignArticleEntity.dcEntities.head.moq
      if(stockAssignArticleEntity.assQty >0) {
        
        val tempAssQty = mainPage.getOneDicimal(stockAssignArticleEntity.assQty /dcMoq)
        
        stockAssignArticleEntity.assQtyTemp_=(tempAssQty)
      }else stockAssignArticleEntity.assQtyTemp=0
      var txt = textBox1("assignedStockQty", stockAssignArticleEntity.assQtyTemp, stockAssignArticleEntity.assQtyTemp_=, classOf[Float], item, wmc, assQtyMSCSettings,VarModel(stockAssignArticleEntity.assQtyTemp, stockAssignArticleEntity.assQtyTemp_=),wmc)
      wmc.add(txt.setVisible(linkMap.get("assignedStockQtyLnk").get.isVisible))
      }
      else{
        var txt = textBox1("assignedStockQty", stockAssignArticleEntity.assQty, stockAssignArticleEntity.assQty_=, classOf[Float], item, wmc, assQtyMSCSettings,VarModel(stockAssignArticleEntity.assQty, stockAssignArticleEntity.assQty_=),wmc)
        wmc.add(txt.setVisible(linkMap.get("assignedStockQtyLnk").get.isVisible))
      }
     
      
      
      
     // var txt = textBox1("assignedStockQty", stockAssignArticleEntity.assQty, stockAssignArticleEntity.assQty_=, classOf[Float], item, wmc, assQtyMSCSettings,VarModel(stockAssignArticleEntity.assQty, stockAssignArticleEntity.assQty_=),wmc)
      
      
      

      var stocOrdReqMSCS = MSCompSettings(() => true, () => (if(mainPage.pushthrough) false else if(mainPage.isHistoryData) false else true))
      wmc.add(getAjaxCheckBox("stocOrdReq", VarModel(stockAssignArticleEntity.stocOrdReq, stockAssignArticleEntity.stocOrdReq_=), stocOrdReqMSCS, wmc))
      
      def getQtygap:Float={
        var qtyGap = 0f
      if(RootApp.sqsBoxCap(filterEntity.puar.toInt).equalsIgnoreCase("1")&& stockAssignArticleEntity.dcEntities.head.orderFactor ==true && stockAssignArticleEntity.kgPiece ==1){
       val dcMoq = stockAssignArticleEntity.dcEntities.head.moq
         qtyGap = if (dcMoq != 0.0)stockAssignArticleEntity.quantityGapForDisplay/dcMoq else stockAssignArticleEntity.quantityGapForDisplay
      }
      else qtyGap =stockAssignArticleEntity.quantityGapForDisplay
      qtyGap
      }
      val quantityGapForDisplay = getQtygap
      wmc.add(getMSFloatLabel("quantityGap", VarModel(quantityGapForDisplay), 2).setVisible(linkMap.get("quantityGapLnk").get.isVisible))
      /* To add the traffic light */
      val trafficLightGap = new TrafficLight("taffLight", getSignalCodeForQuantityGap(stockAssignArticleEntity.isQuantityGapBalanced()))
      trafficLightGap.setOutputMarkupId(true)
      wmc.add(trafficLightGap.setVisible(linkMap.get("quantityGapLnk").get.isVisible))

      def getStores=stockAssignArticleEntity.dcEntities.filter ( x => x.quantityGap>0 ).flatMap ( _.stEntities.map ( _.hier_lfd ) ).distinct 
      val map =RootApp.getDistStList(mainPage.getSelFilterEntity.puar)
      def isStexists = getStores.filter { x => map.contains(x) }.size>0
      def isPustDist = (!mainPage.isHistoryData && stockAssignArticleEntity.dcEntities.filter { x => x.quantityGap>0 }.size>0 )
      var fairShareCalc = new TrafficLight("fairShareCalc", getSignalCodeForFairShareCalc(if (stockAssignArticleEntity.isNegativeRemStockExist) false else stockAssignArticleEntity.isQuantityGapBalanced()))
      var factorCalc = new TrafficLight("factorCalc", getSignalCodeForFactorShareCalc(if (!isPustDist || !isStexists) false else isPustDist&&isStexists ))
      fairShareCalc.setEnabled(!mainPage.pushthrough)
      
      if (fairShareCalc.get("img_req").isInstanceOf[FairShareCalc]) {

        val link = MSAjaxLink("img_fair_share",
          (target: AjaxRequestTarget) => {
            setSelectionData(item)
            //update the orders to be included when doing recalculation
            //it is essential that this is done before calling fairshare distribution
            updateStockOrdersOnFairShareCalculation(target)
            /**
             * QC 30547 - UFM - STAS - after STAS to STOCK not all articles can be distributed
             *  Commented the below code for the fix of above QC
             */
            //IM21441259 Fair Share is working correctly 
            val assQty = selectedArticle.assQty
            //issue calculation routine to clear all the distributions done by import or user by making assigned quantity to 0
            selectedArticle.assQty = 0
            performCalcRoutine(target, wmc)
            var qtyTobeRemoved = 0f
            /*UFM-342 Misbehaving Recalc all button in the STAS screen*/
           // var ordRem = 0f
            selectedArticle.dcEntities.foreach(dcEnty => {
              val remQty = dcEnty.assQty + (dcEnty.orderList.filter(_.remStock() > 0).foldLeft(0f)(_+_.remStock()))
              val wishQty = dcEnty.wishQty
             /* ordRem = scala.math.abs(ordRem + dcEnty.orderList.filter(ele => (ele.remStock() < (-dcEnty.moq))).foldLeft(0f)(_ + _.remStock()))*/
              dcEnty.orderList.foreach(ele =>  if(ele.remStock() < (-dcEnty.moq)) ele.isSelected = false)
              qtyTobeRemoved = qtyTobeRemoved + (if (remQty >= wishQty) 0 else wishQty - remQty)
            })

            selectedArticle.assQty = if (selectedArticle.wishQty > assQty) (selectedArticle.wishQty - qtyTobeRemoved) /*- ordRem*/ else (assQty /*- ordRem*/)
            //  issue the calculation routine to perform fair share distributions
            setRecalcFlag(selectedArticle)
            val dcMoq = selectedArticle.dcEntities.head.moq
            var isDecimal=false
          if(dcMoq% 1 != 0){
            isDecimal=true
          }
          else{
            isDecimal=false
          }
             var boxArtCalCheck = if(isDecimal ==true && selectedArticle.boxDisplay && selectedArticle.dcEntities.head.orderFactor == false && selectedArticle.kgPiece == 1)true else false
             var zeroMoqCheck = if(selectedArticle.dcEntities.head.moq==0 && RootApp.sqsBoxCap(filterEntity.puar.toInt).equalsIgnoreCase("1")&& selectedArticle.kgPiece == 1)true else false
            performCalcRoutine(target, wmc,isBoxArtCalCheck =boxArtCalCheck,isZeroMoq = zeroMoqCheck)
            removeRecalcFlag(selectedArticle)
            val isRecalcStatus = (_masterList.filter(ele => (ele.quantityGap < 0 || 
                ele.dcEntities.filter(eleDC => eleDC.orderList.filter(_.remStock() < (-eleDC.moq)).size > 0).size  > 0)).size > 0)
            mainPage.btnPanel.setArtDcRecalc(isRecalcStatus, target)
          })(MSCompSettings(() => true))
        link.setOutputMarkupId(true)
        
        fairShareCalc.get("img_req").asInstanceOf[FairShareCalc] add link
       
      }
      
      fairShareCalc.setOutputMarkupId(true)
      wmc.add(fairShareCalc.setVisible(linkMap.get("fairShareCalcLnk").get.isVisible))

      if (factorCalc.get("img_req").isInstanceOf[FactorCalc]) {

        val link = MSAjaxLink("img_factor_share",
          (target: AjaxRequestTarget) => {
            setSelectionData(item)
         
            doKeyDistribution(selectedArticle)
            printCalEntity(selectedArticle)
            
            selectedArticle.evaluateCalcFields()
            populateChildRecords(target, selectedArticle)
            target.add(mainwmc)
            currArtIndex = _masterList.indexOf(selectedArticle)
            currArtOnPaginatorIndex=currArtIndex+1
            target.appendJavaScript("$('input[tabindex=" + currArtOnPaginatorIndex + "]').select();")
             
            mainPage.setArtDcSaveBtnStatus(true, target)
            val isRecalcStatus = _masterList.filter(_.quantityGap < 0).size > 0
            mainPage.btnPanel.setArtDcRecalc(isRecalcStatus, target)
            val iskey = _masterList.flatMap { x => x.dcEntities.filter { x => x.quantityGap > 0 } }.size > 0
            mainPage.btnPanel.setArtDcKeyDist(iskey, target)
          })(MSCompSettings(() => true))
        link.setOutputMarkupId(true)
        
        factorCalc.get("img_req").asInstanceOf[FactorCalc] add link
       
      }
       factorCalc.setOutputMarkupId(true)
      wmc.add(factorCalc.setVisible(linkMap.get("factorCalcLnk").get.isVisible))
      
      wmc.add(getMSFloatLabel("availableStock", VarModel(stockAssignArticleEntity.remQty), 2).setVisible(linkMap.get("availableStockLnk").get.isVisible))

      var pmVal = false
      val pmCheck = new MSCheckBox("advertisementId", VarModel(pmVal))
      pmCheck.add(new AttributeAppender("onclick", "this.parentNode.parentNode.parentNode.click();"))

       var IBCheck =  MSAjaxCheckBox("IBCheck", VarModel(stockAssignArticleEntity.getIBCheck, stockAssignArticleEntity.setIBCheck_=), (target: AjaxRequestTarget) => { stockAssignArticleEntity.setIBCheck_=(stockAssignArticleEntity.getIBCheck)
          mainPage.setArtDcSaveBtnStatus(true, target)
        target add wmc
        }, wmc)(MSCompSettings(() => linkMap.get("blockLink").get.isVisible, () => !mainPage.isHistoryData))
      wmc.add(getMSFloatLabel("ufmStock", VarModel(stockAssignArticleEntity.ufmStock), 2).setVisible(linkMap.get("ufmStockLnk").get.isVisible))

      /*
       * Art Promo List
       */

      pmVal = isInPromotion(articlePromoList, stockAssignArticleEntity)

      val pmLnk = MSAjaxLink("callPromoDia",
        (target: AjaxRequestTarget) => {
          openModal(modalPromoPanel, target, stockAssignArticleEntity, getSession().asInstanceOf[RootSession].dateFormat.parse(mainPage.pageParameters.get("ddsid").toString))
        },
        (target: AjaxRequestTarget) => {
          log.error("error on call modallink")
        }).add(pmCheck.setVisible(linkMap.get("advertisementIdLnk").get.isVisible))
      pmLnk.setEnabled(pmVal)
      wmc.add(pmLnk)

      /* To open article exchange model dialog */
      def artExOnClick = (target: AjaxRequestTarget) => {
        
        mainPage.stockAssignArtList.selectedArticle = stockAssignArticleEntity
        try {
          log.info(s"${RootAppConstants.TRANS_BEGIN} STAS Article Exchange Search  process started.")
          var artSearch = new StockAssignmentExchangeArtSearchModel(mainPage.modal.getContentId(), mainPage.modal, mainPage, mainPage.getSelFilterEntity)
          mainPage.modal.setContent(artSearch)
          mainPage.modal.setInitialHeight(350)
          mainPage.modal.setInitialWidth(1080)
          mainPage.openModalSearch(artSearch, target)
          log.info(s"${RootAppConstants.TRANS_END} STAS  Article Exchange Search process ended.")
        } catch { case e: Throwable => log.error("", e) }
      }
      /* QC_21135 fix, To decide whether the article exchange operation will be given to the user or not */
      var isVisible = (stockAssignArticleEntity.wishQty > 0f && !stockAssignArticleEntity.getChangeType().toString().equalsIgnoreCase("ADD") && !mainPage.isHistoryData)
      isVisible = if(mainPage.pushthrough) false else if(mainPage.isHistoryData) false else isVisible
      
      var btnArtEx = MSAjaxLink("articleExchange", artExOnClick, artExOnError)(MSCompSettings(() => (isVisible && linkMap.get("artExchangeLnk").get.isVisible), () => true))
      wmc.add(btnArtEx)

      var btnArtExDisable = MSAjaxLink("artExDisable", doDisableFunc, doErrorFunc)(MSCompSettings(() => (!isVisible && linkMap.get("artExchangeLnk").get.isVisible), () => false))
      wmc.add(btnArtExDisable)

      wmc.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          doSelectOperation(item, target)
        }
      })

      item add wmc
    } //end of populateItem
  } //end of art list DataView object

  val ajaxCBFunct = (target: AjaxRequestTarget) => {} //do nothing 

  /**
   * To create the AjaxCheckBox component.
   */
  def getAjaxCheckBox[Boolean](wid: String, model: IModel[java.lang.Boolean], settings: MSCompSettings, wmc: RowWMC[_]): AjaxCheckBox = {
    val cbAjax: AjaxCheckBox = MSAjaxCheckBox(wid, model, ajaxCBFunct)(settings)

    cbAjax.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {

        if (cbAjax.getId().equalsIgnoreCase("stocOrdReq")) {
          (_masterList.filter(_.stocOrdReq).nonEmpty) match {
            case true  => mainPage.setStocOrdReqBtnStatus(true, target)
            case false => mainPage.setStocOrdReqBtnStatus(false, target)
          }
        }

        target.add(cbAjax);

        /* QC_24502 fix, to avoid save and calc buttons in store view 
        mainPage.setStoreSaveBtnStatus(true, target)
        mainPage.setCalcBtnStatus(true, target) */
      } //end of onUpdate
    })

    cbAjax.add(new AttributeAppender("onclick", "this.parentNode.parentNode.click();"))

    cbAjax
  } //end of getAjaxCheckBox

  /**
   * To get the getMSFloatLabel
   */
  def getMSFloatLabel(wid: String, model: IModel[Float], decPoints: Int): MSFloatLabel = MSFloatLabel(wid, model, decPoints)
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  artListDataView.setItemsPerPage(pageSize)
   if(mainPage.getSelFilterEntity!=null){
  if( mainPage.getSelFilterEntity.pageNo!=0)
  artListDataView.setCurrentPage(mainPage.getSelFilterEntity.pageNo)
  }
  artListDataView
  //end of createDataView  
  mainwmc.add(artListDataView)
  // the second parameter ensures that onClick on the table row the input field is selected
  // if that click is on the callStorePanelLnk, a flag is set for this event, then the focus is set via this select, and in the onFocus 
  // the event for clicking on the link is handled
  //  this.add(new TableClickSelectionBehavior("#pageList", "", "$(this).find('input.inputdefault').select();")) //(this).find('input.inputdefault').select();
  mainwmc.add(new TableClickSelectionBehavior("#pageList")) //(this).find('input.inputdefault').select();
  mainwmc.add(new TableHighlightBehavior("#pageList"))

  /**
   * To get the traffic light signal related code to the quantity gap.
   */
  def getSignalCodeForQuantityGap(param: Boolean): Byte = if (param) 1 else 2

  /**
   * To get the traffic light signal related code to the fair share.
   */
  def getSignalCodeForFairShareCalc(param: Boolean): Byte = if (param) 6 else 7
def getSignalCodeForFactorShareCalc(param: Boolean): Byte = if (param) 10 else 9
  /**
   * To populate the list of child records (CutOffTimes) based on the selected parent
   */
  def populateChildRecords(target: AjaxRequestTarget, selArtEntity: StockAssignArticleEntity): Unit = {
    try {
      if (selArtEntity != null) {
        /* To set the article title, for store panel */
        setArticleTitleInfo(selectedArticle)

        /* Clear the existing child records if any */
        mainPage.stockAssignDCPanel._dcmasterList.clear()

        mainPage.stockAssignDCPanel._dcmasterList.appendAll(selArtEntity.dcEntities.sortWith((a, b) => (a._dcno < b._dcno)))

        target.add(mainPage.stockAssignDCPanel.dcwmc)

      } //end of null check.
    } catch {
      case e: Exception => {
        log.error("Selected Parent Record:" + selectedArticle)
        log.error("Population of chaild records (DC data) is failed for a selected parent record (Article)", e)
      }
    } //end of try
  } //end of populateChildRecords  

  /**
   * To launch the store panel for a selected subsystem article number
   */
  def launchStorePanel(target: AjaxRequestTarget, selArtEnty: StockAssignArticleEntity): Unit = {
    try {
      /* To set the header caption for stock details getKeyVal("")*/
      storeArticleLblInfo = (mainPage.getKeyVal("artInfoArticle") + selArtEnty.artNo + " " + mainPage.getKeyVal("artInfoVar") + selArtEnty.varNo + " " + mainPage.getKeyVal("artInfoBundle") +
        selArtEnty.bundleNo + " " + mainPage.getKeyVal("artInfoDescription") + (if (selArtEnty.articleDesc == null) "" else selArtEnty.articleDesc.trim) + " " +
        (if (selArtEnty.sortText == null) "" else selArtEnty.sortText.trim) + "/" + (if (selArtEnty.sizeText == null) "" else selArtEnty.sizeText.trim))

      /*@tobedone, can be done in one line */
      val dcMap = new HashMap[Int, List[StockAssignStoreEntity]]()
      selArtEnty.dcEntities.foreach(ele => {
        mainPage.setSalesOpenStockInfo(ele.stEntities, selArtEnty)
        dcMap.put(ele.dcno, ele.stEntities.toList)
      })
       var isZeroMoq= false
      /* To prepare the title of each dc as follows, gives the map[dc_id, dc_title]   
       <DCNumber> / Order Factor: <MOQ of WH> || <multiple checkbox> / Rem.Stock:<Rem. Stock DC level> */
      var dcTitlesMap = getCurrentIndexArticle.dcEntities.groupBy(_.dcno).mapValues(f => {
        if(f(0).moq==0f && selArtEnty.kgPiece==1 &&  RootApp.sqsBoxCap(filterEntity.puar.toInt).equalsIgnoreCase("1"))
        {
          isZeroMoq= true
        }
        val ordFactor = if (f(0).orderFactor) "X" else " "
        (mainPage.getKeyVal("artInfoDC") + " " + f(0).dcno + " / " + mainPage.getKeyVal("saOrderFactor") + mainPage.numFormat.format(f(0).moq) + "[" + ordFactor + "]"
          + " / " + mainPage.getKeyVal("saRemStock") + mainPage.numFormat.format(UFMUtils.RoundFloat2BigDec(f(0).remQty, 1,isZeroMoq=isZeroMoq)))
      })

      /* Get the Access to the StorePanel and call the method to set the new DCData */
      val storePanel = mainPage.storeBlock.get("stockAssignStorePanel").asInstanceOf[StockAssignStorePanel]

      storePanel.setDCData(dcMap, dcTitlesMap)
      storePanel.storePromoList = mainPage.storePromoList
     /* storePanel.setPromoData(selArtEnty.artNo, selArtEnty.varNo, selArtEnty.bundleNo,
        getSession().asInstanceOf[RootSession].dateFormat.parse(mainPage.pageParameters.get("ddsid").toString))*/

      /* QC29883: In-correct store stock in STAS
       * Set store stock by calling the below method.
       */
     // storePanel.setArticlesStoresStock(selArtEnty)

      /* To show the store view */
      mainPage.showStoreView(target)

      /* To set the store save and export button status in next/previous navigation or direct launch, 
       * based on modified/updated store status */
      mainPage.setStoreSaveBtnStatus((selArtEnty.isStoreUpdated()&& !(selArtEnty.isArtExchange)), target)
      mainPage.setStoreRefreshBtnStatus(!(selArtEnty.isArtExchange), target)
      if (selArtEnty.isStoreCaclRequired()) {
        mainPage.setStoreSaveBtnStatus(true && !(selArtEnty.isArtExchange), target)
        selArtEnty.setStoreUpdateStatus()
        mainPage.setCalcBtnStatus(true, target)
      }
    } catch {
      case e: Exception => {
        log.error("Selected article (artNo, varNo, bundNo):" + selArtEnty.artNo + selArtEnty.varNo + selArtEnty.bundleNo)
        log.error("Failed to launch the store panel:", e)
      } //end of case     
    } //end of try
  } //end of launchStorePanel

  /**
   * After selecting the required articles will be prepended to the existing list of articles.
   */
  def addNewArticles(newArticles: ListBuffer[StockAssignArticleEntity], target: AjaxRequestTarget): Boolean = {
    var isAdded = false
    try {
      if (newArticles != null && newArticles.size > 0) {
        /* Prepend to the new list to the existing list of articles */
        _masterList.prependAll(newArticles)

        //log.debug("After appending to the list" + _masterList.size)
        target.add(mainwmc)

        /* Show the first page, as the record is added in first page.*/
        artListPager.getPageable().setCurrentPage(0)

        /* Set the newly created puar as selected one */
        selectedArticle = _masterList.head
        currArtIndex = _masterList.indexOf(selectedArticle)

        /* To populate the child records, of a newly created PUAR */
        populateChildRecords(target, selectedArticle)

        isAdded = true
      } //end of null check
    } catch {
      case e: Exception => {
        log.error("Add article operation is failed, reason:", e)
        mainPage.showErrorMsg(mainPage.getKeyVal("newAritlceSaveFailed") + ":" + e.getMessage(), target)
      }
    } //end of try

    isAdded
  } //end of createNewPuar

  //set store wishes for source & target articles after calculation
  //this block of code is moved to 1 place as it is using multiple times while exchange
  def assignValues(exchangeStEle: StockAssignStoreEntity, selStEle: StockAssignStoreEntity,selectedDC: StockAssignDCEntity,exdc: StockAssignDCEntity, tmpWishQty: (Float, Float, Float, Float, Float, Float),boxCal:Boolean =false) {
    /* For exchangable Article store level wish qty handling */
    exchangeStEle.wishQty1_=(exchangeStEle.wishQty1 + tmpWishQty._3)
    exchangeStEle.wishQty2_=(exchangeStEle.wishQty2 + tmpWishQty._4)
    exchangeStEle.wishQty3_=(exchangeStEle.wishQty3 + tmpWishQty._5)
    exchangeStEle.wishQty4_=(exchangeStEle.wishQty4 + tmpWishQty._6)
    
    var tmpDiff1 =0f
    var tmpDiff2 =0f
    var tmpDiff3 =0f
    var tmpDiff4 =0f
    
    if(!boxCal){
     /* selected article wish to be  deducted as it is replaced with  another article/articles qty */
    tmpDiff1 = if (selStEle.wishQty1 > tmpWishQty._3) selStEle.wishQty1 - tmpWishQty._3 else 0
    tmpDiff2 = if (selStEle.wishQty2 > tmpWishQty._4) selStEle.wishQty2 - tmpWishQty._4 else 0
    tmpDiff3 = if (selStEle.wishQty3 > tmpWishQty._5) selStEle.wishQty3 - tmpWishQty._5 else 0
    tmpDiff4 = if (selStEle.wishQty4 > tmpWishQty._6) selStEle.wishQty4 - tmpWishQty._6 else 0 
    }else{
    
     var boxSelectedARtWish1 = (tmpWishQty._3 /exdc.moq) * selectedDC.moq
     var boxSelectedARtWish2 = (tmpWishQty._4 /exdc.moq) * selectedDC.moq
     var boxSelectedARtWish3 = (tmpWishQty._5 /exdc.moq) * selectedDC.moq
     var boxSelectedARtWish4 = (tmpWishQty._6 /exdc.moq) * selectedDC.moq
    /* selected article wish to be  deducted as it is replaced with  another article/articles qty */
    tmpDiff1 = if (selStEle.wishQty1 > tmpWishQty._3) selStEle.wishQty1 - boxSelectedARtWish1 else 0
    tmpDiff2 = if (selStEle.wishQty2 > tmpWishQty._4) selStEle.wishQty2 - boxSelectedARtWish2 else 0
    tmpDiff3 = if (selStEle.wishQty3 > tmpWishQty._5) selStEle.wishQty3 - boxSelectedARtWish3 else 0
    tmpDiff4 = if (selStEle.wishQty4 > tmpWishQty._6) selStEle.wishQty4 - boxSelectedARtWish4 else 0
    
    }
    if (tmpWishQty._1 != 0) {
      if (tmpDiff1 >= selStEle.assQty1) selStEle.wishQty1_=(tmpDiff1)
      else if (selStEle.assQty1 > 0) selStEle.wishQty1_=(selStEle.assQty1)
      else selStEle.wishQty1_=(tmpDiff1)

      if (tmpDiff2 >= selStEle.assQty2) selStEle.wishQty2_=(tmpDiff2)
      else if (selStEle.assQty2 > 0) selStEle.wishQty2_=(selStEle.assQty2)
      else selStEle.wishQty2_=(tmpDiff2)

      if (tmpDiff3 >= selStEle.assQty3) selStEle.wishQty3_=(tmpDiff3)
      else if (selStEle.assQty3 > 0) selStEle.wishQty3_=(selStEle.assQty3)
      else selStEle.wishQty3_=(tmpDiff3)

      if (tmpDiff4 >= selStEle.assQty4) selStEle.wishQty4_=(tmpDiff4)
      else if (selStEle.assQty4 > 0) selStEle.wishQty4_=(selStEle.assQty4)
      else selStEle.wishQty4_=(tmpDiff4)
    }
  }
  def rollbackExcesswish(diffQty: Float, exDCEle: StockAssignDCEntity,selDCEle:StockAssignDCEntity): Float = {

    val stlst = exDCEle.stEntities.filter(st => (st.wishQty1 + st.wishQty2 + st.wishQty3 + st.wishQty4) > 0).sortBy {st=> -(st.wishQty1 + st.wishQty2 + st.wishQty3 + st.wishQty4) }
    val dcMoq = exDCEle.moq
    var diff = diffQty
    
    stlst.foreach { st =>
     val selst:StockAssignStoreEntity= selDCEle.stEntities.filter { x => x.sid==st.sid }.headOption match{
       case Some(s)=>s
       case _=>  log.info("ArtExch: store not match while rollback extra wish , new store entity is created:"+st.sid) 
         StockAssignStoreEntity(exDCEle.dcno, st.sid, false, st.storeName,
	                st.wishQty1, st.wishQty2, st.wishQty3, st.wishQty4, st.assQty1, st.assQty2, st.assQty3, st.assQty4, 
	                st.quantityGap, st.hier_lfd, -1, -1, -1, 0f)
      }
     
      var sptMap = Map(1 -> (st.wishQty1 - st.assQty1), 2 -> (st.wishQty2 - st.assQty2), 3 -> (st.wishQty3 - st.assQty3), 4 -> (st.wishQty4 - st.assQty4)).filter(_._2 > 0)

      for (a <- sptMap if (diff > 0)) {
        var isdone = false
        a._1 match {
          case 1 => {
            if (diff >= dcMoq) {
              st.wishQty1_=(st.wishQty1 - dcMoq)
              if(dcMoq==1)selst.wishQty1_=(selst.wishQty1 + dcMoq)
              diff = diff - dcMoq
            } else {
              st.wishQty1_=(st.wishQty1 - dcMoq)
              if(dcMoq==1)selst.wishQty1_=(selst.wishQty1 + dcMoq)
              diff = 0
            }
            isdone = true
          }
          case 2 => if (!isdone) {
            if (diff >= dcMoq) {
              st.wishQty2_=(st.wishQty2 - dcMoq)
              if(dcMoq==1)selst.wishQty2_=(selst.wishQty2 + dcMoq)
              diff = diff - dcMoq
            } else {
              st.wishQty2_=(st.wishQty2 - dcMoq)
              if(dcMoq==1)selst.wishQty2_=(selst.wishQty2 + dcMoq)
              diff = 0
            }
            isdone = true
          }
          case 3 => if (!isdone) {
            if (diff >= dcMoq) {
              st.wishQty3_=(st.wishQty3 - dcMoq)
              if(dcMoq==1)selst.wishQty3_=(selst.wishQty3 + dcMoq)
              diff = diff - dcMoq
            } else {
              st.wishQty3_=(st.wishQty3 - dcMoq)
              if(dcMoq==1)selst.wishQty3_=(selst.wishQty3 + dcMoq)
              diff = 0
            }
            isdone = true
          }
          case 4 => if (!isdone) {
            if (diff >= dcMoq) {
              st.wishQty4_=(st.wishQty4 - dcMoq)
              if(dcMoq==1)selst.wishQty4_=(selst.wishQty4 + dcMoq)
              diff = diff - dcMoq
            } else {
              st.wishQty4_=(st.wishQty4 - dcMoq)
              if(dcMoq==1)selst.wishQty4_=(selst.wishQty4 + dcMoq)
              diff = 0
            }
            isdone = true
          }
        }

      }
    }

    diff
  }
  /**
   * After selecting the required exchange articles will be prepended to the existing list of articles.
   */
  def addExcahngeArticles(exArtLb: ListBuffer[StockAssignArticleEntity], target: AjaxRequestTarget, isFromBBD:Boolean =false, boxCal:Boolean =false,isArtExchange:Boolean = false): Boolean = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} addExcahngeArticles STAS process started. exArtLb size:"+exArtLb.size)
    var isAdded = false
    var existingStLb: ListBuffer[StockAssignStoreEntity] = new ListBuffer()
    var selDCLb: ListBuffer[StockAssignDCEntity] = new ListBuffer()
    var storesMisMatched = false

    try {

      val selectedArt = mainPage.stockAssignArtList.selectedArticle
      log.info("  stockAssignArtList.selectedArticle.artNo: " + selectedArt.artNo)
      selectedArt.dcEntities.foreach(dcEle =>
        dcEle.stEntities.foreach(stEle => {

          if (selectedArt.wishQty > 0) {
            /*round the percentage  to two decimal places */
            val qtyGap = if (dcEle.quantityGap < 0f) math.abs(dcEle.quantityGap) else dcEle.wishQty
            val tmpPerct = (((stEle.wishQty - stEle.assQty) * 100) / qtyGap).toFloat
            stEle.artDistPerct_=(tmpPerct)
            /*assign parent article wish qty to temp wish qty for push qty for the child articles  */
            stEle.exArtTempWishQty_=(dcEle.wishQty)
            log.info(" selected article => " + selectedArt.avg + " store wish Qty: " + stEle.wishQty + "store ass Qty:" + stEle.assQty + " store :" + stEle.sid + "  DCNr:" + dcEle._dcno + "DC moq: " + dcEle.moq + " stEle.artDistPerct: " + stEle.artDistPerct + " qtyGap :" + qtyGap)
          }
        }))

      /* Participated in article exchange as parent. */
      selectedArt.isArtExchange_=(true)
      calcRoutine.reqPerc = selectedArt.reqPerc

      selDCLb = selectedArt.dcEntities
      if (exArtLb != null && exArtLb.size > 0) {
        /* loop through each exchangeable article to set qty at store level*/
        exArtLb.foreach(exArtEle => {
          var artLevelAssigQty = 0f
          var dcLevelAssigQty = 0f
          var blnIsExsts = false
          var blnChek4RemQtyFound = true
          if (!_masterList.map(ele => ele.avg).contains(exArtEle.avg) && exArtEle.tid != -1) _masterList.prepend(exArtEle)
          /* loop through each master list to check whether exchangeable article exists in master list.*/
          _masterList.foreach(masArt => {

            /*  UPDATE  BLOCK */
            /*check exchangeable article in master list.If exists update the wish qty*/
            if (exArtEle.avg == masArt.avg) {
              log.info("ArtExchangeStas: source art: " + selectedArt.avg + " => target art: " + masArt.avg)
              blnIsExsts = true
              /*qc17778 */
              if (masArt.dcEntities.filter(_.remQty == 0).size > 0) {
                selDCLb.foreach(selDCEle => {
                  masArt.dcEntities.foreach(exDCEle => {
                    var dcAllocationQty = 0f
                    if (exArtEle.dcEntities.filter(_.dcno == selDCEle.dcno).size > 0) dcAllocationQty = exArtEle.dcEntities.filter(_.dcno == selDCEle.dcno).get(0).exDCAllocate
                    if(isFromBBD) exDCEle.remQty = UFMUtils.roundQtyToMoqBasedonPerc(exDCEle.remQty, exDCEle.moq, exDCEle.orderFactor, selectedArt.reqPerc)
                    if (selDCEle.dcno == exDCEle.dcno && dcAllocationQty > 0f && (exDCEle.remQty == 0 || exDCEle.remQty < dcAllocationQty)) {
                      blnChek4RemQtyFound = false
                      mainPage.showErrorMsg(mainPage.getKeyVal("stockDeficit") + " For Article AVG:" + masArt.avg, target)

                    }
                  })
                })
              }

              if (blnChek4RemQtyFound) {
                selDCLb.foreach(selDCEle => {
                  masArt.dcEntities.foreach(exDCEle => {
                    var dcExchdWish = 0f
                    var dcRemQty = exDCEle.remQty 
                    dcRemQty = UFMUtils.roundQtyToMoqBasedonPerc(dcRemQty, exDCEle.moq, exDCEle.orderFactor, selectedArt.reqPerc)                   
                     
                    var dcAllocationQty = 0f
                    var actualDcAllocatiomQty =0f
                    if (isFromBBD && selDCEle.dcno == exDCEle.dcno) 
                      {
                      val exdc = exArtEle.dcEntities.filter(_.dcno == selDCEle.dcno).get(0)
                      if(exdc.exDCAllocate >0){
                      /* setting only gre orders and orderst map to the existing article in the main list*/
                      /*exDCEle.orderList.clear(); exDCEle.ordStMap.clear()
                      exDCEle.orderList = exdc.orderList
                      exDCEle.ordStMap = exdc.ordStMap
                      exDCEle.remQty = exdc.remQty*/
                    //  dcRemQty = if( exdc.remQty >= exdc.exDCAllocate) exdc.exDCAllocate else exdc.exDCAllocate
                      dcRemQty = UFMUtils.roundQtyToMoqBasedonPerc(dcRemQty, exDCEle.moq, exDCEle.orderFactor, selectedArt.reqPerc)                   
                    
                     // dcRemQty = exdc.remQty
                      dcAllocationQty = exdc.exDCAllocate
                      actualDcAllocatiomQty = exdc.exDCAllocate
                      }
                      }
                    else if(selDCEle.dcno == exDCEle.dcno){
                      val exdc = exArtEle.dcEntities.filter(_.dcno == selDCEle.dcno).get(0)
                      dcAllocationQty = exdc.exDCAllocate
                    }
                    if (selDCEle.dcno == exDCEle.dcno && dcAllocationQty > 0f) {
                      val selArtQapStores = selDCEle.stEntities.filter(_.quantityGap < 0).map(_.sid)
                      val exArtStores = exDCEle.stEntities.map(_.sid)
                      selArtQapStores.foreach(ele => {
                        if (!exArtStores.contains(ele)) storesMisMatched = true
                      })
                      var _1moqqty = selArtQapStores.size * exDCEle.moq
                      val salst = selDCEle.stEntities.filter(_.artDistPerct > 0)
                      val exalst = exDCEle.stEntities.filter { esa => salst.filter { _.sid == esa.sid }.size > 0 }
                      //do 1moq first
                      log.info("dcAllocationQty before 1moq " + dcAllocationQty)
                     /*if ((dcAllocationQty <= _1moqqty) || isFromBBD || true)*/
                     if ((dcAllocationQty <= _1moqqty) || true)	// code change ufm-1011
                        exalst.foreach { ex =>
                          salst.filter(a => (a.sid == ex.sid && a.exArtTempWishQty > 0)).foreach { selStEle =>
                            var tmpWishQty = calExArtStoreQty(exDCEle, selDCEle, selStEle, selStEle.artDistPerct,
                              dcAllocationQty, exDCEle.moq, exDCEle.orderFactor, dcRemQty, true)
                            masArt.isArtExchange_=(true)
                            masArt.isExchangeDone_=(false)
                            dcAllocationQty = dcAllocationQty - tmpWishQty._1
                            dcRemQty = tmpWishQty._2
                            artLevelAssigQty += tmpWishQty._1
                            dcLevelAssigQty += tmpWishQty._1
                            assignValues(ex, selStEle,selDCEle ,exDCEle, tmpWishQty,boxCal=boxCal )
                            //                            selStEle.wishQty_=(selStEle.wishQty1+selStEle.wishQty2+selStEle.wishQty3+selStEle.wishQty4)
                            //                      println(ex.wishQty1+" "+selStEle.wishQty1+" "+selStEle.assQty1+" "+dcRemQty)
                          }
                        }
                      log.info("dcAllocationQty after 1moq " + dcAllocationQty)
                      /* distribute for from higher percentage  */
                      selDCEle.stEntities.sortBy(_.artDistPerct).reverse.foreach(selStEle => {
                        
                       exDCEle.stEntities.foreach(exchangeStEle => {
                           /*for BBD flow when two articles excahnging to same sgnr target article we have to distingusih stores so setting dist % to store entity */
                             if(isFromBBD && selStEle.sid == exchangeStEle.sid){
                             exchangeStEle.artDistPerct_=(selStEle.artDistPerct)
                          }

                         // compare selected article store sid and wishQty greater than zero with the exchangeable articles 
                          if (selStEle.exArtTempWishQty > 0 && selStEle.sid == exchangeStEle.sid) {

                            /* Participated in article exchange as exchangable /chaild. */
                            masArt.isArtExchange_=(true)
                            masArt.isExchangeDone_=(false)
                            masArt.setChangeType(StateChangeType.UPDATE)
                           
                         //calculate the store with qty for the exchangeble article based on the wish percentage of original/selected article to be replaced 
                            var tmpWishQty = calExArtStoreQty(exDCEle, selDCEle, selStEle, selStEle.artDistPerct, dcAllocationQty, exDCEle.moq, exDCEle.orderFactor, dcRemQty, dcExchdWish = dcExchdWish,isFromBBD=isFromBBD,boxCal=boxCal)
                            log.info(" source art: " + selectedArt.avg + " update=> target artNr:" + masArt.avg + "  selStEle.artDistPerct:" + selStEle.artDistPerct + " selStEle.sid: " + selStEle.sid + " dcRemQty:" + dcRemQty + " tmpWishQty: " + tmpWishQty + " exDCEle.moq:" + exDCEle.moq + " exDCEle.orderFactor:" + exDCEle.orderFactor + " exDCEle.exDCAllocate:" + dcAllocationQty)
                            dcRemQty = tmpWishQty._2
                            artLevelAssigQty += tmpWishQty._1
                            dcLevelAssigQty += tmpWishQty._1
                            assignValues(exchangeStEle, selStEle,selDCEle ,exDCEle, tmpWishQty,boxCal=boxCal)
                            dcExchdWish += tmpWishQty._1
                          } // end of sid Comparison
                        }) // end of exDCEle.stEntities.foreach
                      }) // end of selDCEle.stEntities.foreach
                      if (dcAllocationQty > 0 && dcLevelAssigQty > dcAllocationQty && (dcLevelAssigQty - dcAllocationQty >= exDCEle.moq) && !isFromBBD && !boxCal) {
//                        println("---came into rollback -- dcAllocationQty,dcLevelAssigQty " + dcAllocationQty + "," + dcLevelAssigQty)
                      /* val diff = dcLevelAssigQty - dcAllocationQty
                        var rem = rollbackExcesswish(diff, exDCEle, selDCEle)
                        if (rem > 0) log.info(" ArtExch: remaing excess allocated wish that is unable to remove from target art: " + rem)
                        artLevelAssigQty -= diff - rem
                        dcLevelAssigQty -= diff - rem
                        dcRemQty += diff */
                      }
                      
                     /* if(isFromBBD && dcRemQty >= exDCEle.moq && selDCEle.stEntities.filter(_.wishQty1 >0).size > 0) oneMoqDistForMissedStores
                      
                      def oneMoqDistForMissedStores{
                      log.info("inside oneMoqDistForMissedStores")
                      if(isFromBBD && dcRemQty >= exDCEle.moq && selDCEle.stEntities.filter(_.wishQty1 >0).size > 0){
                      
                      selDCEle.stEntities.filter(_.wishQty1 >0).foreach(selStEle => {
                      val exalst = exDCEle.stEntities.filter(_.sid == selStEle.sid)
                      //do 1moq first
                      log.info("dcAllocationQty before 1moq " + dcAllocationQty)
                    
                      exalst.foreach(ex =>{
                          
                            var tmpWishQty = calExArtStoreQty(exDCEle, selDCEle, selStEle, selStEle.artDistPerct,
                              dcAllocationQty, exDCEle.moq, exDCEle.orderFactor, dcRemQty, true)
                            masArt.isArtExchange_=(true)
                            masArt.isExchangeDone_=(false)
                            dcAllocationQty = dcAllocationQty - tmpWishQty._1
                            dcRemQty = tmpWishQty._2
                            artLevelAssigQty += tmpWishQty._1
                            dcLevelAssigQty += tmpWishQty._1
                            assignValues(ex, selStEle, tmpWishQty)
                            //                            selStEle.wishQty_=(selStEle.wishQty1+selStEle.wishQty2+selStEle.wishQty3+selStEle.wishQty4)
                            //                      println(ex.wishQty1+" "+selStEle.wishQty1+" "+selStEle.assQty1+" "+dcRemQty)
                          
                        })
                      })
                      oneMoqDistForMissedStores
                      }
                     
                      } */
                      exDCEle.tmpDCExAllocate_=(dcLevelAssigQty)
                      dcLevelAssigQty = 0f

                    } // end of dcno Comparison

                  }) // end of exArtEle.dcEntities.foreach
                }) // end of existingDCLb.foreach         

                /*set the article level temporary allocated qty for selected article and existing article to  further use*/
                selectedArt.tmpExAllocate_=(selectedArt.tmpExAllocate + artLevelAssigQty)
                masArt.tmpExAllocate_=(artLevelAssigQty)
              } // end of Remaining stock check  
            } // end of article Comparison with master list
          }) // end of  _masterList.foreach

          /*  ADD BLOCK */
          /*if article not existing in master list append the exchange article */
          if (!blnIsExsts) {
            /* Participated in article exchange as exchangable /chaild. */
            exArtEle.isArtExchange_=(true)
            exArtEle.isExchangeDone_=(false)
            exArtEle.setChangeType(StateChangeType.ADD)
            log.info("ArtExchangeStas: source art: " + selectedArt.avg + " => target art: " + exArtEle.avg)
            selDCLb.foreach(selDCEle => {

              exArtEle.dcEntities.foreach(exDCEle => {
                var dcExchdWish = 0f
                var dcRemQty = exDCEle.remQty
                var dcAllocationQty = exDCEle.exDCAllocate
                if (selDCEle.dcno == exDCEle.dcno && dcAllocationQty > 0) {
                  val selArtQapStores = selDCEle.stEntities.filter(_.quantityGap < 0).map(_.sid)
                  val exArtStores = exDCEle.stEntities.map(_.sid)
                  selArtQapStores.foreach(ele => {
                    if (!exArtStores.contains(ele)) storesMisMatched = true
                  })

                  var _1moqqty = selArtQapStores.size * exDCEle.moq
                  val salst = selDCEle.stEntities.filter(_.artDistPerct > 0)
                  val exalst = exDCEle.stEntities.filter { esa => salst.filter { _.sid == esa.sid }.size > 0 }
                  //do 1moq first
                  log.info("dcAllocationQty before 1moq " + dcAllocationQty)
                  if (dcAllocationQty <= _1moqqty)
                    exalst.foreach { ex =>
                      salst.filter(a => (a.sid == ex.sid && a.exArtTempWishQty > 0)).foreach { selStEle =>
                        var tmpWishQty = calExArtStoreQty(exDCEle, selDCEle, selStEle, selStEle.artDistPerct,
                          dcAllocationQty, exDCEle.moq, exDCEle.orderFactor, dcRemQty, true)
                        exArtEle.isArtExchange_=(true)
                        exArtEle.isExchangeDone_=(false)
                        dcAllocationQty = dcAllocationQty - tmpWishQty._1
                        dcRemQty = tmpWishQty._2
                        artLevelAssigQty += tmpWishQty._1
                        dcLevelAssigQty += tmpWishQty._1
                        assignValues(ex, selStEle,selDCEle ,exDCEle, tmpWishQty)
                        //                      println(ex.wishQty1+" "+selStEle.wishQty1+" "+dcRemQty)
                      }
                    }
                  /* distribute for heighter */
                  selDCEle.stEntities.sortBy(_.artDistPerct).reverse.foreach(selStEle => {
                    exDCEle.stEntities.foreach(exchangeStEle => {
                      /*compare store sid and wishQty greater than zero */
                      if (selStEle.exArtTempWishQty > 0 && selStEle.sid == exchangeStEle.sid) {

                        /* calculate the store with qty for the exchangeble article based on the wish percentage of original/selected article to be replaced */
                        var tmpWishQty = calExArtStoreQty(exDCEle, selDCEle, selStEle, selStEle.artDistPerct, dcAllocationQty, exDCEle.moq, exDCEle.orderFactor, dcRemQty, dcExchdWish = dcExchdWish)

                        log.info(" source art: " + selectedArt.avg + "  add=> taret Article:" + exArtEle.avg + " selStEle.artDistPerct:" + selStEle.artDistPerct + " selStEle.sid: " + selStEle.sid + " dcRemQty:" + dcRemQty + " tmpWishQty: " + tmpWishQty + " exDCEle.moq:" + exDCEle.moq + " exDCEle.orderFactor:" + exDCEle.orderFactor + " exDCEle.exDCAllocate:" + dcAllocationQty)
                        dcRemQty = tmpWishQty._2
                        artLevelAssigQty += tmpWishQty._1
                        dcLevelAssigQty += tmpWishQty._1
                        assignValues(exchangeStEle, selStEle, selDCEle ,exDCEle,tmpWishQty)
                        dcExchdWish += tmpWishQty._1
                      } // end of sid Comparison
                    }) // end of exDCEle.stEntities.foreach
                  }) // end of selDCEle.stEntities.foreach
                  if (dcAllocationQty > 0 && dcLevelAssigQty > dcAllocationQty && (dcLevelAssigQty - dcAllocationQty >= exDCEle.moq)) {
//                    println("---came into rollback -- dcAllocationQty,dcLevelAssigQty " + dcAllocationQty + "," + dcLevelAssigQty)
                    val diff = dcLevelAssigQty - dcAllocationQty
                    var rem = rollbackExcesswish(diff, exDCEle, selDCEle)
                    if (rem > 0) log.info(" ArtExch: remaing excess allocated wish that is unable to remove from target art: " + rem)
                    artLevelAssigQty -= diff - rem
                    dcLevelAssigQty -= diff - rem
                    dcRemQty += diff
                  }
                  exDCEle.tmpDCExAllocate_=(dcLevelAssigQty)
                  dcLevelAssigQty = 0f
                } // end of dcno Comparison
              }) // end of exArtEle.dcEntities.foreach
            }) // end of existingDCLb.foreach

            selectedArt.tmpExAllocate_=(selectedArt.tmpExAllocate + artLevelAssigQty)
            exArtEle.tmpExAllocate_=(artLevelAssigQty)

            /* Prepend to the new list to the existing list of articles */
            _masterList.prepend(exArtEle)
          } // end of  if(!blnIsExsts)
        }) // end of  exArtLb.foreach

        /* call evaluation after store level wish qty completed */
        _masterList.toList.foreach(ele => ele.evaluateCalcFields())

        val tourlist = RootApp.getSplitAndexcludeToursList(mainPage.getSelFilterEntity.puar)
        val tourmap = if (tourlist(0)) RootApp.getStoreTourList(mainPage.getSelFilterEntity.puar)
          .filter(p => (p._2.productIterator.toList).count { x => x == 1 } > 0)
        else null

        /* call doRunCalcRoutine after assigning the assigned qty*/
        _masterList.toList.foreach(artEle => {
          val changeType = artEle.getChangeType
          if (!artEle.isExchangeDone) {
            artEle.isExchangeDone = true
            changeType match {
              case StateChangeType.ADD => {
                artEle.dcEntities.foreach(dcELe => {
                  (dcELe.tmpDCExAllocate) > 0 match {
                    case true => {
                      dcELe.assQty_=(dcELe.tmpDCExAllocate)
                      artEle.doRunCalcRoutine(artEle.DC, calcRoutine, dcELe.dcno, tourlist = tourlist, tourmap = tourmap)
                      dcELe.tmpDCExAllocate = 0
                    }
                    case _ => /* if allocation not done from the given DC*/
                  }
                })

                artEle.assQty_=(artEle.tmpExAllocate)
                artEle.doRunCalcRoutine(artEle.ARTICLE, calcRoutine, tourlist = tourlist, tourmap = tourmap)
                artEle.evaluateCalcFields()
              }
              case StateChangeType.UPDATE => {
                artEle.dcEntities.foreach(dcELe => {
                  (dcELe.tmpDCExAllocate) > 0 match {
                    case true => {
                      dcELe.assQty_=(dcELe.assQty + dcELe.tmpDCExAllocate)
                      artEle.doRunCalcRoutine(artEle.DC, calcRoutine, dcELe.dcno, tourlist = tourlist, tourmap = tourmap,reqPerc =calcRoutine.reqPerc,isFromBBD=isFromBBD,isArtExchange=isArtExchange)
                      dcELe.tmpDCExAllocate = 0
                    }
                    case _ => /* if allocation not done from the given DC*/
                  }

                })

                artEle.assQty_=(artEle.assQty + artEle.tmpExAllocate)
                //              artEle.doRunCalcRoutine(artEle.ARTICLE, calcRoutine)
                artEle.evaluateCalcFields()
              }
              case _ => {}
            } // end of match 
          } // end of if
        }) // end of  _masterList.toList.foreach 

        log.info(" Before assigned at art level => selectedArt.assQty:" + selectedArt.assQty + " selectedArt.tmpExAllocate:" + selectedArt.tmpExAllocate)
        
        exArtLb.foreach(exArtsEle => {
        if (storesMisMatched) mainPage.showInfoMsg(mainPage.getKeyVal("ArtexchangeStoresMismatched")+ selectedArt.avg +" and targeted article: "+exArtsEle.avg, target)
        })
        
        /* after recalculating the assigned qty for selected article call the doRunCalcRoutine at article level */
        //var tmpDiffAssign = if ( (selectedArt.assQty - selectedArt.tmpExAllocate ) >= 0 ) selectedArt.assQty - selectedArt.tmpExAllocate else 0

        selectedArt.dcEntities.foreach(dcELe => {
          var tmpDiffAssign = if ((dcELe.assQty - dcELe.wishQty) >= 0) dcELe.wishQty else dcELe.assQty
          dcELe.assQty_=(tmpDiffAssign)
          selectedArt.doRunCalcRoutine(selectedArt.DC, calcRoutine, dcELe.dcno, tourlist = tourlist, tourmap = tourmap)
        })

        var tmpDiffAssign = if ((selectedArt.assQty - selectedArt.wishQty) >= 0) selectedArt.wishQty else selectedArt.assQty
        selectedArt.assQty_=(tmpDiffAssign)

        selectedArt.doRunCalcRoutine(selectedArt.ARTICLE, calcRoutine, tourlist = tourlist, tourmap = tourmap)
        selectedArt.evaluateCalcFields()

        target.add(mainwmc)

        /* Show the first page, as the record is added in first page.*/
        artListPager.getPageable().setCurrentPage(0)

        /* Set the newly created puar as selected one */
        selectedArticle = _masterList.head
        currArtIndex = _masterList.indexOf(selectedArticle)

        /* To populate the child records, of a newly created PUAR */
        populateChildRecords(target, selectedArticle)

        isAdded = true
      } //end of null check

    } catch {
      case e: Exception => {
        log.error("Add article operation is failed, reason:", e)
        mainPage.showErrorMsg(mainPage.getKeyVal("addExcahngeArticles failed") + ":" + e.getMessage(), target)
      }
    } //end of try
    log.info(s"${RootAppConstants.TRANS_END} addExcahngeArticles STAS process ended.")
    isAdded
  } //end of addExcahngeArticles

  /*
   * calculate the store with qty for the excahngeble article based on the wish percentage of original/selected article to be replaced   
   */
  def calExArtStoreQty(exdc:StockAssignDCEntity,seldc:StockAssignDCEntity,st:StockAssignStoreEntity,artDistPerct: Float, allocatedQty: Float, dcMoq: Float, dcMoqFactor: Boolean,dcRemQty:Float,isMoq:Boolean=false,dcExchdWish:Float=0f,isFromBBD:Boolean= false, boxCal:Boolean =false): (Float,Float,Float,Float,Float,Float )= {
    var calResult = 0f
    var dcqty = dcRemQty
    calResult = (allocatedQty * artDistPerct) / 100
    /*
     * implementing moq factor for the entered Qty 
     */
    if (dcMoqFactor && calResult > 0) {
      calResult = UFMUtils.getRounded2MOQNew(calResult, dcMoq, dcMoqFactor)
      if (calResult != (st.wishQty - dcMoq) && exdc.moq == seldc.moq) {
        if (st.wishQty != dcMoq)  calResult= st.wishQty - dcMoq
      }
      
      if (exdc.moq != seldc.moq && st.wishQty > dcMoq) {
        calResult = (st.wishQty - st.assQty) / dcMoq
        calResult = ceil(calResult).toFloat
        if (st.wishQty != dcMoq) calResult = (calResult * dcMoq) - dcMoq
      } else if (exdc.moq != seldc.moq && st.wishQty < dcMoq) {
        calResult = exdc.moq.toFloat
      }
      log.debug(" after moq implement -=>  :" + calResult)
    } else if (calResult > 0 && calResult < dcMoq) {
      calResult = dcMoq
      log.debug(" else after moq :" + calResult)
    }
    /*rouding up the result value */
    if (dcMoqFactor == false) {
      calResult = ceil(calResult).toFloat
      if (calResult != (st.wishQty - dcMoq) && exdc.moq == seldc.moq) {
        if (st.wishQty != dcMoq) calResult = (st.wishQty - dcMoq)
      }
       if (exdc.moq != seldc.moq && st.wishQty > dcMoq) {
        calResult = st.wishQty.toFloat - dcMoq
      } else if (exdc.moq != seldc.moq && st.wishQty < dcMoq) {
        calResult = exdc.moq.toFloat
      }
    }
    if (exdc.moq == seldc.moq || exdc.moq==1) {
     var diff = (st.wishQty1+st.wishQty2+st.wishQty3+st.wishQty4) - st.assQty
     if (calResult > diff)  calResult = (diff) 
     else if(diff-calResult==1 && allocatedQty-(dcExchdWish+calResult)==1)calResult=calResult+1
     }
     var tmpQty=calResult
    if (dcRemQty >= tmpQty) dcqty = dcqty - tmpQty
    else if(isFromBBD && dcRemQty<=tmpQty)
    {
      tmpQty = dcRemQty
      dcqty = dcqty - tmpQty
      tmpQty = UFMUtils.getCeiled2MOQ(tmpQty, dcMoq, dcMoqFactor)
      
    }
    else {
      /*QC18408*/
      if (dcRemQty >= exdc.moq) {
        tmpQty = dcRemQty
        dcqty = 0
      } else {
//        if (dcqty != 0 && dcqty > 0) st.wishQty1_=(selStEle.wishQty1 + tmpWishQty)
        tmpQty = 0
      }

    }
   
    var t1=0f
    var t2=0f
    var t3=0f
    var t4=0f
    var sptMap = Map(1 -> (st.wishQty1-st.assQty1), 2 -> (st.wishQty2-st.assQty2), 3 -> (st.wishQty3-st.assQty3), 4 -> (st.wishQty4-st.assQty4)).filter(_._2 > 0)
    
    //do onemoq first
    var tobeQty=0f
    if(isMoq){
      tobeQty =sptMap.size*dcMoq
      tobeQty = if(tmpQty>=tobeQty)tobeQty else tmpQty
      dcqty =dcRemQty-tobeQty
    }
    for(a<-sptMap if(isMoq && tobeQty>0)){
      a._1 match {
        case 1 => {
          t1 = dcMoq;tobeQty=tobeQty-dcMoq
        }
        case 2 => {
          t2 = dcMoq;tobeQty=tobeQty-dcMoq
        }
        case 3 => {
          t3 = dcMoq;tobeQty=tobeQty-dcMoq
        }
        case 4 => {
          t4 = dcMoq;tobeQty=tobeQty-dcMoq
        }
      }
    }
    
    var tSptQty = sptMap.foldLeft(0f)((a, b) => a + b._2)
    var rQty = tmpQty
    for(a<-sptMap if(tmpQty>0 && !isMoq)) {

      val stpF = (a._2 / tSptQty) * 100
      var crem = 0f
      var fStk = (tmpQty * stpF / 100)
      if (dcMoqFactor && fStk > 0) {
        crem = UFMUtils.getRounded2MOQNew(fStk, dcMoq, dcMoqFactor)
        log.debug(" after moq implement =>  :" + crem)
      } else if (fStk > 0 && fStk < dcMoq) {
        crem = dcMoq
        log.debug(" else after moq :" + crem)
      }else {
		crem = fStk 
	}

      a._1 match {
        case 1 => {
          t1 = crem
          rQty = rQty - crem

        }
        case 2 => {

          t2 = crem
          rQty = rQty - crem
        }
        case 3 => {

          t3 = crem
          rQty = rQty - crem
        }
        case 4 => {

          t4 = crem
          rQty = rQty - crem
        }
      }

    }
   for(a<-sptMap if(rQty>0 && !isMoq)){
     
          a._1 match {
            case 1 => {
              if(rQty>=dcMoq){t1=t1+dcMoq
                rQty = rQty - dcMoq
              }else{
                t1=t1+rQty
                rQty = 0
              }
                
            }
            case 2 => {
               if(rQty>=dcMoq){t2=t2+dcMoq
                rQty = rQty - dcMoq
              }else{
                t2=t2+rQty
                rQty = 0
              }
            }
            case 3 => {
               if(rQty>=dcMoq){t3=t3+dcMoq
                rQty = rQty - dcMoq
              }else{
                t3=t3+rQty
                rQty = 0
              }
            }
            case 4 => {
               if(rQty>=dcMoq){t4=t4+dcMoq
                rQty = rQty - dcMoq
              }else{
                t4=t4+rQty
                rQty = 0
              }
            }
          }
        
   }
   var spt = ListMap(Map(1 -> t1, 2 -> t2, 3 -> t3, 4 -> t4).filter(_._2 > 0).toSeq.sortBy(_._2):_*)
   var diff = (t1+t2+t3+t4)-tmpQty
   var extraWish =(t1+t2+t3+t4)-tSptQty
   if(extraWish>0)dcqty=dcqty+extraWish
   /*val canReduce =if(dcExchdWish+(t1+t2+t3+t4)>allocatedQty) true else false*/

     val canReduce = if (exdc.moq == seldc.moq) {
      if (dcExchdWish + (t1 + t2 + t3 + t4) > allocatedQty) true
      else false
    } 
    else false

    for(a<-spt if( (diff>0 || (extraWish>0&&canReduce)) && !isMoq && exdc.moq == seldc.moq)) {
          a._1 match {
            case 1 => {
              if(diff>=dcMoq || extraWish>=dcMoq){t1=t1-dcMoq
                diff = diff - dcMoq
               if(extraWish>0&&t1>dcMoq) extraWish=extraWish-dcMoq
              }else{
                t1=t1-diff
                if(extraWish>0&&extraWish<dcMoq && t1>dcMoq){t1=t1-dcMoq;extraWish=0}
                diff = 0;
              }
                
            }
            case 2 => {
              if(diff>=dcMoq || extraWish>=dcMoq){t2=t2-dcMoq
                diff = diff - dcMoq
                if(extraWish>0&&t2>dcMoq) extraWish=extraWish-dcMoq
              }else{
                t2=t2-diff
                diff = 0;
                if(extraWish>0&&extraWish<dcMoq&&t2>dcMoq){t2=t2-dcMoq;extraWish=0}
              }
            }
            case 3 => {
              if(diff>=dcMoq || extraWish>=dcMoq){t3=t3-dcMoq
                diff = diff - dcMoq
                if(extraWish>0&&t3>dcMoq) extraWish=extraWish-dcMoq
              }else{
                t3=t3-diff
                diff = 0
                if(extraWish>0&&extraWish<dcMoq&&t3>dcMoq){t3=t3-dcMoq;extraWish=0}
              }
            }
            case 4 => {
              if(diff>=dcMoq || extraWish>=dcMoq){t4=t4-dcMoq
                diff = diff - dcMoq
                if(extraWish>0&&t4>dcMoq) extraWish=extraWish-dcMoq
              }else{
                t4=t4-diff
                diff = 0
                if(extraWish>0&&extraWish<dcMoq&&t4>dcMoq){t4=t4-dcMoq;extraWish=0}
              }
            }
          }
        
   
   }
   
   
     if(boxCal && (dcExchdWish+(t1+t2+t3+t4)>allocatedQty)){
       val excess = dcExchdWish+(t1+t2+t3+t4) - allocatedQty
       t1 = t1 - excess
       
       t1 = UFMUtils.getRounded2MOQNew(t1, dcMoq, dcMoqFactor)
       
     }
   
   
   ((t1+t2+t3+t4),dcqty,t1,t2,t3,t4)
  } //calExArtStoreQty

  /**
   * Respond on button panel ArtDC view refresh button
   * To refresh/sync the data with DB, unsaved changes are lost
   */
  def doRefresh(target: AjaxRequestTarget, artList: List[StockAssignArticleEntity]) {
    log.debug("Start art dc refresh")
    try {
      _masterList.clear
      if (mainPage.addedArtList.size > 0) {
        /** Filter not added articles and added to the master list */
        _masterList.++=(artList.filter(ele => !mainPage.addedArtList.contains(ele.avg)).sortWith((a, b) => (a._artNo < b._artNo)))
        /** Filter added articles and added to the master list begin */
        _masterList.++=:(artList.filter(ele => mainPage.addedArtList.contains(ele.avg)).sortWith((a, b) => (a._artNo < b._artNo)))
        /**To get negative remStock articles and shown on top screen for UFM-295*/
       val result = mixedArtList(_masterList)
       _masterList.clear()
       _masterList.++=(result)
        mainPage.addedArtList.clear
      } else {
        _masterList.appendAll(artList.sortWith((a, b) => (a._artNo < b._artNo)))
        /**To get negative remStock articles and shown on top screen for UFM-295*/
        val result = mixedArtList(_masterList)
        _masterList.clear()
        _masterList.++=(result)
      }

      doInitialize
      target.add(mainwmc)
      currArtOnPaginatorIndex = 1
      target.appendJavaScript("document.getElementsByName('first')[0].click();$('input.[tabIndex=1]').select();")
      populateChildRecords(target, selectedArticle)

      /* To reload the exported and unexported dcs.*/
      mainPage.yellowPanel.setExportedDcs(mainPage.getExportedDCs)
      mainPage.yellowPanel.setUnExportedDcs(mainPage.getUnExportedDCs)
      target.add(mainPage.yellowPanel.wmc)
    } catch {
      case e: Exception => {
        log.error("Re-sync article and dc with DB is failed, reason:", e)
        mainPage.showErrorMsg(mainPage.getKeyVal("refreshArtDCViewFailed") + ":" + e.getMessage(), target)
      }
    } //end of try
  } //end of doRefresh

  /**
   * Respond on button panel ArtDC view refresh button
   * To refresh/sync the data with DB, unsaved changes are lost
   */
  def doStoreRefresh(target: AjaxRequestTarget, artList: List[StockAssignArticleEntity]) {
    log.debug("Start store refresh")
    try {
      val selIndex = _masterList.indexOf(getCurrentIndexArticle)
      if (selIndex != -1 && artList != null && artList.size > 0) {
        /* Update the master list entity with db entity, 
         * and then launch the store panel */
        _masterList(selIndex) = artList.get(0)
        /* Set the selected article, as newly fetched article from DB */
        //this.selectedArticle = artList.get(0)
        launchStorePanel(target, artList.get(0))

        /* Set the current article index after store refresh*/
        currArtIndex = selIndex
      } //end of index and db entity check      
    } catch {
      case e: Exception => {
        log.error("Re-sync store (including dc and store) with DB is failed, reason:", e)
        mainPage.showErrorMsg(mainPage.getKeyVal("refreshStoreViewFailed") + ":" + e.getMessage(), target)
      }
    } //end of try
  } //end of doRefresh

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", artListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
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
      //      mainwmc.add(artListDataView)
      target add mainwmc

      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  };
  mainwmc.add(artListPager)

  /**
   * To do the selection operation
   */
  def doSelectOperation(item: Item[StockAssignArticleEntity], target: AjaxRequestTarget) = {
    setSelectionData(item)
    populateChildRecords(target, selectedArticle)

    if (doLaunchStorePanel) {
      doLaunchStorePanel = false
      launchStorePanel(target, selectedArticle)
    }
  } //end of doSelectOperation

  /**
   * To set the selection data, to capture the  selected article, current art index and current art index on page
   */
  def setSelectionData(item: Item[StockAssignArticleEntity]) = {
    selectedArticle = item.getModelObject()
    currArtOnPaginatorIndex = item.getIndex() + 1
    currArtIndex = _masterList.indexOf(selectedArticle)
  }

  /**
   * To set the red color font for articles with negative rem stock.
   */
  def getReDistActive2AttModifier(): AttributeModifier = {
    var style = "background-color: #ff1000"
    new AttributeModifier("style", new Model[String](style))
  }

  /* To create an ajax enabled input field */
  def textBox[T](markupid: String, getter: => BigDecimal, setter: BigDecimal => Unit, cls: java.lang.Class[T],
                 item: Item[StockAssignArticleEntity], wmc: RowWMC[_]) = {

    val textField = new org.apache.wicket.markup.html.form.TextField(markupid, VarModel(getter, setter)) {
      //  def getConverter(clstype: Class[_]) = new BigDecimalConverter()
    };
    //val textField = MSRichGenTextField(markupid, VarModel(getter, setter), cls)(settings)
    textField.setType(cls)

    textField.add(new AttributeModifier("tabindex", (item.getIndex() + 1) + ""))

    this.add(new AttributeModifier("onclick", "this.select();"))
    // if ArtList is in history mode, there is no Focus event - therefore we use the click event ... 
    if (mainPage.isHistoryData) {
      wmc.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          setSelectionData(item)
          populateChildRecords(target, selectedArticle)
        }
      })
    } else {
      textField.add(
        new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget) {
            if (errorBlurCounter == 0) {
              setSelectionData(item)
              populateChildRecords(target, selectedArticle)
              if (doLaunchStorePanel) {
                doLaunchStorePanel = false
                launchStorePanel(target, selectedArticle)
              }
            } else {
              error(errMsg)
              errorBlurCounter = errorBlurCounter - 1
            }
            //            target.add(mainPage.feedbackPanel)

          }
        })
    }

    //
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      //      override def disableFocusOnBlur() = {
      //        false
      //      }
      def onUpdate(target: AjaxRequestTarget) {
        if (errorBlurCounter == 0) {
          selectedArticle = item.getModelObject()
          if (selectedArticle.hasStateChanged()) {
             /*UFM-565 autoexport leads to wrong exported qty*/
            var zeroMoqCheck = if(selectedArticle.dcEntities.head.moq==0 && RootApp.sqsBoxCap(filterEntity.puar.toInt).equalsIgnoreCase("1")&& selectedArticle.kgPiece == 1)true else false
            performCalcRoutine(target, wmc, isAutoExpAllowed=mainPage.isAutoExpAllowed,isZeroMoq=zeroMoqCheck)
          }

          //          if (getDoCallNextButton()) {
          //            println("tab raised docallnextbutton *******************************************************")
          //            doCallNextButton = false
          //            currArtOnPaginatorIndex = 1
          currArtOnPaginatorIndex += 1
          target.appendJavaScript("$('input[tabindex=" + currArtOnPaginatorIndex + "]').select();")
          //target.appendJavaScript("$('input["+(currArtIndex+1)+"]').click();")
          //          }
          //          target.add(mainPage.feedbackPanel)
        } else {
          errorBlurCounter = errorBlurCounter - 1
        }
        target.add(mainwmc)
      }

      override def onError(target: AjaxRequestTarget, except: java.lang.RuntimeException) {
        super.onError(target, except)
        target.focusComponent(textField)
        errorBlurCounter = 3
        errMsg = if (textField.getFeedbackMessages() == null) "" else textField.getFeedbackMessages().first().toString
        //        target.add(mainPage.feedbackPanel)
      }
    })

    if (item.getIndex() + 1 == pageSize) {
      val javaScript =
        "if(event.keyCode == 9){ " +
          abstrBehave.getCallbackScript() +
          "}"

      textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
    }

    //QC41922: Row selection and highlighting on Tabbing through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }"
    textField.add(new AttributeModifier("onfocus", VarModel(js)))

    /* For history data user can not change the assigned qty */
    textField.setEnabled(!mainPage.isHistoryData)
    textField
  } //end of textBox

  /**
   *  This method creates an ajax enabled input field
   */
  def textBox1[T](markupid: String, getter: => T, setter: T => Unit, cls: java.lang.Class[T],
                  item: Item[StockAssignArticleEntity], wmc: RowWMC[_], settings: MSCompSettings,model: IModel[T],container: WebMarkupContainer): MSRichGenTextField[T] = {
    //val textField = MSRichGenTextField(markupid, VarModel(getter, setter), cls)(settings)
     var textField = MSRichGenTextField(markupid, model,container)(settings)
    //textField.setType(cls)

    textField.add(new AttributeModifier("tabindex", (item.getIndex() + 1) + ""))

    this.add(new AttributeModifier("onclick", "this.select();"))
    // if ArtList is in history mode, there is no Focus event - therefore we use the click event ... 
    if (mainPage.isHistoryData) {
      wmc.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          setSelectionData(item)
          populateChildRecords(target, selectedArticle)
        }
      })
    } else {
      textField.add(
        new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget) {
            if (errorBlurCounter == 0) {
              setSelectionData(item)
              populateChildRecords(target, selectedArticle)
              if (doLaunchStorePanel) {
                doLaunchStorePanel = false
                launchStorePanel(target, selectedArticle)
              }
            } else {
              error(errMsg)
              errorBlurCounter = errorBlurCounter - 1
            }
            //            target.add(mainPage.feedbackPanel)

          }
        })
    }

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      /* def onUpdate(target: AjaxRequestTarget) {
        if (getArticleListPanel.selectedArticle != null) {
          target.add(textField);
          doRunDCCalculation(target)
        }//end of null check.
      }*/
      def onUpdate(target: AjaxRequestTarget) {
        if (errorBlurCounter == 0) {
          selectedArticle = item.getModelObject()
          if (selectedArticle.hasStateChanged()) {
           
            var assQrtTemp =0
           val dcMoq = selectedArticle.dcEntities.head.moq
            var isDecimal=false
          if(dcMoq% 1 != 0){
            isDecimal=true
          }
          else{
            isDecimal=false
          }
            
             if(RootApp.sqsBoxCap(filterEntity.puar.toInt).equalsIgnoreCase("1") && selectedArticle.dcEntities.head.orderFactor ==true && selectedArticle.kgPiece ==1 ){
            if ((selectedArticle.assQtyTemp > 0)||(selectedArticle.assQtyTemp > 0 && selectedArticle.assQtyTemp <= selectedArticle.wishQty)) {
            //box calculation for decimal moq and less than 1 orderquantity
            if(isDecimal&&(selectedArticle.assQtyTemp>0&&selectedArticle.assQtyTemp<=1)){
              selectedArticle.assQtyTemp_=(1)
              
              val result=mainPage.getOneDicimal(1*dcMoq)
              selectedArticle.assQty_=(result) 
            }
            //box calculation for decimal moq and given orderquantity in decimal and greater than 1
            if(isDecimal&&(selectedArticle.assQtyTemp%1!=0)&&((selectedArticle.assQtyTemp>1))){
              val roundedTempAssQty = Math.ceil(selectedArticle.assQtyTemp).toFloat
              val assQty=(roundedTempAssQty*dcMoq)
              selectedArticle.assQtyTemp_=(roundedTempAssQty)
              
              selectedArticle.assQty_=(assQty)
            }
            else{
              val resultMoq = selectedArticle.assQtyTemp.ceil
              selectedArticle.assQtyTemp_=(resultMoq)
              
              val result=mainPage.getOneDicimal(resultMoq*dcMoq)
              selectedArticle.assQty_=(result) 
            }
             
          } else if(selectedArticle.assQtyTemp == 0)
          {
              selectedArticle.assQtyTemp_=(0)
              selectedArticle.assQty_=(0)
          }
          }
            
          if(isDecimal==false && selectedArticle.boxDisplay && selectedArticle.dcEntities.head.orderFactor == false && selectedArticle.kgPiece == 1){
            if(selectedArticle.assQty <=dcMoq && selectedArticle.assQty!=0) selectedArticle.assQty_=(dcMoq)
          }   
         
          var boxArtCalCheck = if(isDecimal ==true && selectedArticle.boxDisplay && selectedArticle.dcEntities.head.orderFactor == false && selectedArticle.kgPiece == 1)true else false
             var zeroMoqCheck = if(selectedArticle.dcEntities.head.moq==0 && RootApp.sqsBoxCap(filterEntity.puar.toInt).equalsIgnoreCase("1")&& selectedArticle.kgPiece == 1)true else false
      
            /*UFM-565 autoexport leads to wrong exported qty*/
            performCalcRoutine(target, wmc, isAutoExpAllowed=mainPage.isAutoExpAllowed, isBoxArtCalCheck = boxArtCalCheck,isZeroMoq=zeroMoqCheck)
            if (RootApp.sqsBoxCap(filterEntity.puar.toInt).equalsIgnoreCase("1") && selectedArticle.dcEntities.head.orderFactor == true &&  selectedArticle.kgPiece == 1) {
       /* val assQty=selectedArticle.assQtyTemp
        val result= mainPage.getOneDicimal(assQty/dcMoq)*/
        textField.setDefaultModelObject(selectedArticle.assQtyTemp)
      }
          }

          //          if (getDoCallNextButton()) {
          //            println("tab raised docallnextbutton *******************************************************")
          //            doCallNextButton = false
          //            currArtOnPaginatorIndex = 1
          currArtOnPaginatorIndex += 1
          target.appendJavaScript("$('input[tabindex=" + currArtOnPaginatorIndex + "]').select();")
          //target.appendJavaScript("$('input["+(currArtIndex+1)+"]').click();")
          //          }
          //          target.add(mainPage.feedbackPanel)
        } else {
          errorBlurCounter = errorBlurCounter - 1
        }
        target.add(mainwmc)
        val isRecalcStatus = _masterList.filter(_.quantityGap < 0).size > 0
        mainPage.btnPanel.setArtDcRecalc(isRecalcStatus, target)
        val iskey =_masterList.filter { x => x.dcEntities.filter { x => x.quantityGap>0 }.size>0 }.size>0
    mainPage.btnPanel.setArtDcKeyDist(iskey, target)
      }
      if (item.getIndex() + 1 == pageSize) {
        val javaScript =
          "if(event.keyCode == 9){ " +
            abstrBehave.getCallbackScript() +
            "}"

        textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
      }
      //QC41922: Row selection and highlighting on Tabbing through fields    
      val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }"
      textField.add(new AttributeModifier("onfocus", VarModel(js)))

    })
    /* For history data user can not change the assigned qty */
    textField.setEnabled(!mainPage.isHistoryData)
    textField
  } //end of textBox

  /**
   * For any initialization operations.
   */
  def doInitialize = {
    try {
      if (_masterList.size > 0) {
        articlePromoList = new PromotionInfoGlue().getArtListPromoInfo(new java.sql.Date(
          getSession().asInstanceOf[RootSession].dateFormat.parse(
            mainPage.pageParameters.get("ddsid").toString()).getTime()), null, true)
            /*UFM-351 In some Specific cases Unable to raise the Stock in the Stock Order screen while doing STAS to STOC*/
       // _masterList.foreach(_.stocOrdReq_=(false)); this.allArtReqForOrd_=(false)
        selectedArticle = _masterList.head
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
  def getPreviousArticle(): StockAssignArticleEntity = {
    var result: StockAssignArticleEntity = null
    try {
      if (selectedArticle != null) {
        if (currArtIndex > 0) {
          currArtIndex = (currArtIndex - 1)
          result = _masterList.get(currArtIndex)
          setArticleTitleInfo(result)
          log.debug("Previous Selected Art No:" + result.artNo)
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
  def getCurrentIndexArticle: StockAssignArticleEntity = {
    var result: StockAssignArticleEntity = null
    try {
      if (selectedArticle != null && currArtIndex >= 0) {
        result = _masterList.get(currArtIndex)
        log.debug("Current index article: Art No:" + result.artNo)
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
  def getNextArticle(): StockAssignArticleEntity = {
    var result: StockAssignArticleEntity = null
    try {
      if (selectedArticle != null) {
        if (currArtIndex < (_masterList.size - 1)) {
          currArtIndex = (currArtIndex + 1)
          result = _masterList.get(currArtIndex)
          setArticleTitleInfo(result)
          log.debug("Next Selected Art No:" + result.artNo)
        }
      } //end of null check.
    } catch {
      case e: Exception => log.error("Unable to get the next article entity:", e)
    }
    result
  } //end of getNextArticle
   /*UFM-565 autoexport leads to wrong exported qty*/
  def performCalcRoutine(target: AjaxRequestTarget, wmc: RowWMC[_], isAutoExpAllowed: Boolean = false,isBoxArtCalCheck: Boolean = false,isZeroMoq:Boolean =false): Unit = {

    doRunCalcRoutine(target, selectedArticle.ARTICLE, reqPerc = selectedArticle.reqPerc, isAutoExpAllowed = isAutoExpAllowed,isBoxArtCalCheck=isBoxArtCalCheck,isZeroMoq = isZeroMoq)
    //    IM21975306 - negative pending GI issue
    var lb = mainPage.artDcStGlue.getCuttOffTimes(mainPage.getSelFilterEntity.puar)
    var result = true //mainPage.artDcStGlue.getRefreshArticleData(selectedArticle.ARTICLE, mainPage.getSelFilterEntity(), selectedArticle) //-ve gi manoj

    if (mainPage.getSelFilterEntity.cutOffTime.toInt == 1 && mainPage.validateCutoffTime(lb(1), mainPage.getSelFilterEntity.orderDay) && !result) {
      mainPage.showErrorMsg("Discrepancies in the remaining stock for the article " + selectedArticle.avg + ", please do refresh", target)
      mainPage.setArtDcSaveBtnStatus(false, target)
      isNegStockExist = true
    } else {
      if (!isNegStockExist) mainPage.setArtDcSaveBtnStatus(true, target)
      // onblur is called when focus is lost - here the class selected IS STILL PRESENT, therefore the wmc has it in it has to be removed
      wmc.add(new AttributeModifier("class", wmc.classModifier.replace("selected", "")))
      target.add(wmc)

      /*If the last record is calculated, it will call the populate chaild records method to update the DC view*/
      if ((_masterList.indexOf(selectedArticle) + 1) == _masterList.size) {
        populateChildRecords(target, selectedArticle)
      }
    }
   selectedArticle.isNegativeRemStockExist =  selectedArticle.dcEntities.filter(eleDC => eleDC.orderList.filter(_.remStock() < (-eleDC.moq)).size > 0).size  > 0
    target.add(wmc.get("fairShareCalc"))
  }

  /**
   * Run the calculation routine, and update the values accordingly.
   */
  def doRunCalcRoutine(target: AjaxRequestTarget, level: String, dcNo: Int = -1, reqPerc: Float = 0f, isAutoExpAllowed: Boolean = false ,isBoxArtCalCheck:Boolean = false,isZeroMoq:Boolean=false): Unit = {
    /* Call the calculation routine here and to the respective operations.*/
     val tourlist= RootApp.getSplitAndexcludeToursList(mainPage.getSelFilterEntity.puar)
    val tourmap = if(tourlist(0))RootApp.getStoreTourList(mainPage.getSelFilterEntity.puar).filter(p=>(p._2.productIterator.toList).count { x => x==1 }>0) else null
    log.debug("Calc routine begin")
    /* Article assigned value is changed, call the calc routine, on article level */
    selectedArticle.doRunCalcRoutine(level, calcRoutine, dcNo, reqPerc = reqPerc, isAutoExpAllowed = isAutoExpAllowed,tourlist=tourlist,tourmap=tourmap,isBoxArtCalCheck=isBoxArtCalCheck,isZeroMoq=isZeroMoq)
    log.debug("Calc routine ends")
    /* To set the calculation fields, based on the newly modified wish and assigned stock */
    selectedArticle.evaluateCalcFields

    //   MBO: Not needed  as the add is done on other place
    //    populateChildRecords(target, selectedArticle)
  } //end of doRunCalcRoutine  

  /**
   * To get the article title info, like
   * Ex: Article: <ArtNo> Var: <VarNo> Bdl.: <BdlNo> Subsys-no.: <SubsysArtNo> Descr.: <article Description> / <SortText> / <SizeText>
   */
  def setArticleTitleInfo(artEnt: StockAssignArticleEntity): String = {
    if (selectedArticle != null) {
      storeArtTile = (mainPage.getKeyVal("artInfoArticle") + emptyStr + artEnt.artNo + emptyStr + mainPage.getKeyVal("artInfoVar") + emptyStr + artEnt.varNo + emptyStr + mainPage.getKeyVal("artInfoBundle") +
        emptyStr + artEnt.bundleNo + emptyStr + mainPage.getKeyVal("artInfoSubSysNo") + emptyStr + artEnt.subSysNo + emptyStr + mainPage.getKeyVal("artInfoDescription") +
        emptyStr + artEnt.articleDesc + " / " + (if (artEnt.sortText == null) " " else artEnt.sortText)
        + " / " + (if (artEnt.sizeText == null) " " else artEnt.sizeText))
    }
    storeArtTile
  } //end of getArticleTitleInfo

  /**
   * To know whether any article is added or updated in the list
   */
  def isArtListChanged(): Boolean = {
    _masterList.filter(artEnty => artEnty.getChangeType == StateChangeType.ADD || artEnty.isArtleUpdated()).size > 0
  }

  def isInPromotion(promList: ListBuffer[ArticlePromotionEntity], artEnt: StockAssignArticleEntity): Boolean = {
    (promList.find(e => (isEqual(e.artNr, artEnt.artNo) && isEqual(e.varNr, artEnt.varNo) && isEqual(e.ekGebiNr, artEnt.bundleNo))) != None)
  }

  def isEqual(i: Int, j: Int): Boolean = { (i == j) }

  def openModal(component: Component, target: AjaxRequestTarget, stockAssignArticleEntity: StockAssignArticleEntity, delDay: Date) {
    target.focusComponent(component)
    /*
     * The Reason for:
     *    target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modalPromoPanel.loadArticleInfo(stockAssignArticleEntity, delDay)
    modalPromoDia.show(target)
  }

  @SpringBean
  var orderService: OrderService = _

  def updateStockOrdersOnFairShareCalculation(target: AjaxRequestTarget) {
    val bbxdLeadTime: Int = RootApp.bbxdLeadTime.toInt
    val deliveryDateToStore = DateUtil.toSqlDate(mainPage.getSelFilterEntity().deliveryDaySID)
    //for each dc we need to modify the order list
    selectedArticle.dcEntities.foreach({ dcEntity =>

      //reload the stock order stock details  from db and into DC entity
      val stockSearchCriteria = List(mainPage.stockAssignDCPanel.getSelectedOrderDate, mainPage.stockAssignDCPanel.getSelectedOrderDate, mainPage.stockAssignDCPanel.getSelectedProjectId, mainPage.stockAssignDCPanel.getStoreDeliveryDate, selectedArticle.artNo, selectedArticle.varNo, selectedArticle.bundleNo, dcEntity.dcno, RootAppConstants.STOC_TYP, RootAppConstants.STATUS_EXP)
      //val stockOrderDetailsList = sasdGlue.getStockDetails(stockSearchCriteria)
      val stockOrderDetailsList = orderService.getStockOrderDetails(dcEntity, stockSearchCriteria, mainPage.getSelFilterEntity.puar)
      //everything must go ... if the delivery date to store <= delivery date to DC + BBXD lead time      
      val filteredOrderList = stockOrderDetailsList.filter(order => {
        val deliveryDay = new DateTime(if (order.deliveryDay == null) null else order.deliveryDay)
        deliveryDay.minusDays(bbxdLeadTime).isBefore(new DateTime(deliveryDateToStore)) || deliveryDay.minusDays(bbxdLeadTime).withTimeAtStartOfDay().equals(new DateTime(deliveryDateToStore).withTimeAtStartOfDay())
      })
     //select unselected orders.
      //val filteredOrderList = stockOrderDetailsList
      mainPage.stockAssignmentOperations.updateStockDetails(filteredOrderList.to[ListBuffer], dcEntity, target)
      filteredOrderList.map(order => order.isSelected = true)
    })
    //now save the stock details
    target.add(mainPage.artDcBlock)
    target.add(mainPage.stockAssignArtList.mainwmc)
    target.add(mainPage.stockAssignDCPanel.dcwmc)
  }
  def setRecalcFlag(selectedArticle: StockAssignArticleEntity) { selectedArticle.isFromRecalc = true }
  def removeRecalcFlag(selectedArticle: StockAssignArticleEntity) { selectedArticle.isFromRecalc = false }

  def doKeyDistribution(selectedArticle: StockAssignArticleEntity) = {
    val calc =new CalcRoutine()
  //clear push qty first and then do key distribution  
    val tourList = RootApp.getSplitAndexcludeToursList(mainPage.getSelFilterEntity.puar)
    val issplit = if(tourList(0)) true else false
    selectedArticle.dcEntities.foreach { x =>
      var dc = x
      var ordlst = dc.orderList
      var ostmap = dc.ordStMap
      var stlst = dc.stEntities
      var gap=0f
      ostmap.foreach { oStM =>
        var ordFilter = ordlst.filter { x => x.ordNo == oStM._1 }
        var oDTSLst = oStM._2
        oDTSLst.foreach(odts => {
         // var st = stlst.filter { x => x.hier_lfd == odts.storeId && !x.fixed}
           var st = (if (!mainPage.isAutoExpAllowed) stlst.filter { x => x.hier_lfd == odts.storeId && !x.fixed } else stlst.filter(ele => ele.hier_lfd == odts.storeId))
          if (ordFilter.size > 0 && st.size > 0) {
            var order = ordFilter.head
            var str = st.head
            var difQty = str.assQty - str.wishQty
            if ((odts.dist1 > 0 || odts.dist2 > 0 || odts.dist3 > 0 || odts.dist4 > 0 ) && difQty > 0) {
              if(issplit){
                var sptMap = Map(1 -> odts.dist1, 2 -> odts.dist2, 3 -> odts.dist3, 4 -> odts.dist4).filter(_._2 > 0)
//                ListMap(sptMap.toSeq.sortBy(_._1):_*)
                var trdifQty =0f
                for(a<-ListMap(sptMap.toSeq.sortBy(_._1).reverse:_*) if(trdifQty!=difQty)) {
                  a._1 match{
                    case 1 =>  {  val rem:Float = if(str.assQty1-str.wishQty1>0)str.assQty1-str.wishQty1 else 0f
                      val temp =if(rem==0)0f else if (odts.dist1 <= (difQty-trdifQty)) odts.dist1  else { if(rem>0 && (difQty-trdifQty)>rem)rem else difQty-trdifQty }
                      str.assQty_=(str.assQty - temp); str.assQty1_=(str.assQty1 - temp)
                      odts.dist1 = odts.dist1 - temp
                      trdifQty= trdifQty + temp}
                    case 2 =>  { val rem:Float = if(str.assQty2-str.wishQty2>0)str.assQty2-str.wishQty2 else 0f
                      val temp =if(rem==0)0f else if (odts.dist2 <= (difQty-trdifQty)) odts.dist2  else { if(rem>0 && (difQty-trdifQty)>rem)rem else difQty-trdifQty }
                      str.assQty_=(str.assQty - temp); str.assQty2_=(str.assQty2 - temp)
                      odts.dist2 = odts.dist2 - temp
                      trdifQty= trdifQty + temp}
                    case 3 =>  { val rem:Float = if(str.assQty3-str.wishQty3>0)str.assQty3-str.wishQty3 else 0f
                      val temp =if(rem==0)0f else if (odts.dist3 <= (difQty-trdifQty)) odts.dist3  else { if(rem>0 && (difQty-trdifQty)>rem)rem else difQty-trdifQty }
                      str.assQty_=(str.assQty - temp); str.assQty3_=(str.assQty3 - temp)
                      odts.dist3 = odts.dist3 - temp
                      trdifQty= trdifQty + temp}
                    case 4 =>  { val rem:Float = if(str.assQty4-str.wishQty4>0)str.assQty4-str.wishQty4 else 0f
                      val temp =if(rem==0)0f else if (odts.dist4 <= (difQty-trdifQty)) odts.dist4  else { if(rem>0 && (difQty-trdifQty)>rem)rem else difQty-trdifQty }
                      str.assQty_=(str.assQty - temp); str.assQty4_=(str.assQty4 - temp)
                      odts.dist4 = odts.dist4 - temp
                      trdifQty= trdifQty + temp
                    }
                  }
                 
                }
                gap=gap+trdifQty
                order.distQty = order.distQty - trdifQty         
              }else {
              difQty = if (odts.dist1 <= difQty) odts.dist1 else difQty
              str.assQty_=(str.assQty - difQty); str.assQty1_=(str.assQty1 - difQty)
              order.distQty = order.distQty - difQty
              odts.dist1 = odts.dist1 - difQty
              gap=gap+difQty
              }
            }
          }
        })
      }
      doKeyDistributionDC(gap, dc, ordlst, ostmap, stlst,tourList)
    }
    def doKeyDistributionDC(quantityGap:Float,dc: StockAssignDCEntity, lstOrders: ListBuffer[StockOrderEntity], ostmap: HashMap[Int, ListBuffer[SplitEntity]], stlst: ListBuffer[StockAssignStoreEntity],tourList:ListBuffer[Boolean]) = {
      val moq = dc.moq
      val moqFlag = dc.orderFactor
      val gap = quantityGap
      var isDiffDist = false
      var newDistToDC = gap
      val map = RootApp.getDistStList(mainPage.getSelFilterEntity.puar)
//      var tourmap = RootApp.getStoreTourList(mainPage.getSelFilterEntity.puar).filter(p=>(p._2.productIterator.toList).count { x => x==1 }>0)
//      val tourlst=tourList
//      val issplit = if(tourList(0)) true else false
      val tourmap = if(!issplit) Map[Int, (Int,Int,Int,Int)]() else RootApp.getStoreTourList(mainPage.getSelFilterEntity.puar).filter(p=>(p._2.productIterator.toList).count { x => x==1 }>0)
      val excludetours4push = (tourList(1),tourList(2),tourList(3),tourList(4))
      var ls: ListBuffer[Int] = null
      var sum = 0f

      ls = stlst.filter { x => map.contains(x.hier_lfd) }.map { x => x.hier_lfd }
      sum = map.filter { p => ls.contains(p._1) }.foldLeft(0f)((a, b) => (a + b._2))

      val lstspt = (if(!mainPage.isAutoExpAllowed)stlst.filter { x => !x.fixed && ls.contains(x.hier_lfd) }.map { x =>
        val storePercent = UFMUtils.getStoreDistPercentage(map.getOrElse(x.hier_lfd, 0), sum)
        x.setStoreDistPercentage_=(storePercent)
        x
      }.sortBy(-_.getStoreDistPercentage) else stlst.filter { x => ls.contains(x.hier_lfd) }.map { x =>
        val storePercent = UFMUtils.getStoreDistPercentage(map.getOrElse(x.hier_lfd, 0), sum)
        x.setStoreDistPercentage_=(storePercent)
        x
      }.sortBy(-_.getStoreDistPercentage))
      
      var excludetourscount=0
      
      tourmap.filter(p=> ls.contains(p._1)).map{f => {
        
        if(excludetours4push._1 && f._2._1==1) excludetourscount=excludetourscount+1
        if(excludetours4push._2 && f._2._2==1) excludetourscount=excludetourscount+1
        if(excludetours4push._3 && f._2._3==1) excludetourscount=excludetourscount+1
        if(excludetours4push._4 && f._2._4==1) excludetourscount=excludetourscount+1
        
      }}
      val tourStores=tourmap.filter(p=> ls.contains(p._1))
      val matchedstorescount=tourmap.filter(p=> ls.contains(p._1)).filter(p=>(p._2.productIterator.toList).count { x => x==1 }>1).size
      val tourcount = tourStores.values.map(_.productIterator.toList).flatten.filter(_==1).size
      
      var count1 = if(!issplit)ls.size else ls.size+tourcount-excludetourscount-matchedstorescount
      var oneMoqReq = count1 > 0
      val preDist = newDistToDC

      breakable {
        for (ord <- lstOrders.sortBy(_.delDate)) {
          if (newDistToDC <= 0 || ls.size <= 0) break
          val order = distOrder(ord)
        }
      }

      def distOrder(ord: StockOrderEntity): StockOrderEntity = {
        var order = ord
        var oneMoq = count1 * moq
        
        val isFactorDist = (preDist > oneMoq)
        if (ord.remStock() > 0) {
          var fstk = order.remStock()
         
          if (isFactorDist) {
            order = doFactorDist(order, fstk)
          } else {
            order = doOneMoqDist(order, fstk)

            fstk = fstk - newDistToDC
            if (fstk > 0) {
              oneMoqReq = false
              order = doFactorDist(order, fstk)
            }
          }
        }
        order
      }

      def getStoreTours(st:StockAssignStoreEntity,moq:Float):(Int,Boolean,Boolean) ={
        
          var tmoqcnt=0
            val lts= tourStores.get(st.hier_lfd).map(f=> {
              if(f._1==1 && !excludetours4push._1)tmoqcnt=tmoqcnt+1
              if(f._2==1 && !excludetours4push._2)tmoqcnt=tmoqcnt+1
              if(f._3==1 && !excludetours4push._3)tmoqcnt=tmoqcnt+1
              if(f._4==1 && !excludetours4push._4)tmoqcnt=tmoqcnt+1
            })
            
            var t1=false
            var t2=false
            var t3=false
            var t4=false
            tourStores.get(st.hier_lfd).map(f=>{
             t1= if(f._1==1 && !excludetours4push._1)st.assQty1>moq || st.wishQty1 > 0 else false
             t2= if(f._2==1 && !excludetours4push._2)st.assQty2>moq || st.wishQty2 > 0 else false
             t3= if(f._3==1 && !excludetours4push._3)st.assQty3>moq || st.wishQty3 > 0 else false
             t4= if(f._4==1 && !excludetours4push._4)st.assQty4>moq || st.wishQty4 > 0 else false
            })
            
            var cond1 = if(t1||t2||t3||t4)true else false
            
            
             tourStores.get(st.hier_lfd).map(f=>{
             t1= if(f._1==1 && !excludetours4push._1)st._assQty1 >= moq || st._wishQty1 > 0 else false
             t2= if(f._2==1 && !excludetours4push._2)st._assQty1 >= moq || st._wishQty1 > 0 else false
             t3= if(f._3==1 && !excludetours4push._3)st._assQty1 >= moq || st._wishQty1 > 0 else false
             t4= if(f._4==1 && !excludetours4push._4)st._assQty1 >= moq || st._wishQty1 > 0 else false
            })
            
            var cond2 = if(t1||t2||t3||t4)true else false
            (tmoqcnt, cond1,cond2)
      }

      def doOneMoqDist(ord: StockOrderEntity, distStk: Float): StockOrderEntity = {

        val filtertours: (StockAssignStoreEntity => Boolean) = (st: StockAssignStoreEntity) => {
          var t1 = false
          var t2 = false
          var t3 = false
          var t4 = false
          tourStores.get(st.hier_lfd).map(f => {
            t1 = if (f._1 == 1 && !excludetours4push._1) st.assQty1 - st.wishQty1 <= 0 else false
            t2 = if (f._2 == 1 && !excludetours4push._2) st.assQty2 - st.wishQty2 <= 0 else false
            t3 = if (f._3 == 1 && !excludetours4push._3) st.assQty3 - st.wishQty3 <= 0 else false
            t4 = if (f._4 == 1 && !excludetours4push._4) st.assQty4 - st.wishQty4 <= 0 else false
          })
          (t1 || t2 || t3 || t4)
        }

        var order = ord
        var stk = distStk

        if (stk - newDistToDC > 0) stk = newDistToDC
        val _moq = getMoqQty(moq, moqFlag)
        var oneMoq4St = count1 * moq
        val oneMoqStList = lstspt
        val stsWithLessDist = (lstspt.filterNot(x => tourStores.contains(x.hier_lfd)).filter(st => st.assQty1 - st.wishQty1 <= 0)
                                      .++(lstspt.filter(x => tourStores.contains(x.hier_lfd)).filter(filtertours(_))) ).sortBy(-_.getStoreDistPercentage)
        val stsWithLessDisttours = lstspt.filter(x => tourStores.contains(x.hier_lfd)).filter(filtertours(_))

        if (stk - oneMoq4St >= 0 && lstspt.size == stsWithLessDist.size) {
          //                  stk = (stk - oneMoq4St)

          oneMoqStList.foreach(st => {
            if (tourStores.contains(st.hier_lfd)) {
              var res = getStoreTours(st, moq)

              if (res._2) { updateOrderStoreMap4tours(ord, st, _moq * res._1); stk = stk - _moq * res._1 }
              else { updateOrderStoreMap4tours(ord, st, moq * res._1); stk = stk - (moq * res._1) }
            } else {
              if (st._assQty1 > moq || st._wishQty1 > 0) { updateOrderStoreMap(ord, st, _moq); stk = stk - _moq }
              else { updateOrderStoreMap(ord, st, moq); stk = stk - moq }
            }
          })

        } else {
          //list.distinct.size != list.size
          stk = calc.checkQty(order.remStock, stk, moq, moqFlag)
          if (stk > 0 && stk >= getMoqQty(moq, moqFlag)) {

            val lstDistSts = {
              if (stsWithLessDist.size != 0) stsWithLessDist else lstspt //.sortBy(-_.getStoreDistPercentage)//lstspt.sortWith((a,b)=>a.assQty1<b.assQty1)
            }
            lstDistSts.foreach(st => {
              if (stk > 0) {
                if (tourStores.contains(st.hier_lfd)) {
                  var res = getStoreTours(st, moq)
                  if (res._3) { updateOrderStoreMap4tours(ord, st, _moq); stk = stk - _moq }
                  else if (stk >= moq) { updateOrderStoreMap4tours(ord, st, moq); stk = stk - moq }
                  else {
                    val ls = stsWithLessDisttours.filter(st => res._3)
                    var rndst = ls intersect (util.Random.shuffle(ls) take (1))
                    updateOrderStoreMap4tours(ord, rndst.head, _moq);
                    stk = (stk - _moq)
                  }

                } else {
                  if (st._assQty1 >= moq || st._wishQty1 > 0) { updateOrderStoreMap(ord, st, _moq); stk = stk - _moq }
                  else if (stk >= moq) { updateOrderStoreMap(ord, st, moq); stk = stk - moq }
                  else {
                    val ls = lstspt.filter(st => st._assQty1 >= moq || st._wishQty1 > 0)
                    var rndst = ls intersect (util.Random.shuffle(ls) take (1))
                    updateOrderStoreMap(ord, rndst.head, _moq);
                    stk = (stk - _moq)
                  }
                }
              }
            })

          }
        }
        if (isDiffDist && stk >= getMoqQty(moq, moqFlag)) doOneMoqDist(ord, stk)
        ord

      }
      def updateOrderStoreMap(ord: StockOrderEntity, st: StockAssignStoreEntity, fStk: Float) = {
        var store = st
        var order = ord
        var orderRef = ostmap.get(ord.ordNo)
        if (orderRef != None) {
          var oDTSLst = orderRef.get
          var stfilter = oDTSLst.filter { x => x.storeId == st.hier_lfd }
          val spt = stfilter.head
          spt.dist1 = spt.dist1 + fStk
          var sast = stlst.filter { x => x.hier_lfd == st.hier_lfd }
          val str = sast.head
          str.assQty_=(str.assQty + fStk); str.assQty1_=(str.assQty1 + fStk)
          ord.distQty = ord.distQty + fStk
          
          ostmap += ord.ordNo -> oDTSLst
        }

        newDistToDC = newDistToDC - fStk

      }

      def updateOrderStoreMap4tours(ord: StockOrderEntity, st: StockAssignStoreEntity, fStk: Float,isfact:Boolean=false) = {
        var store = st
        var order = ord
        var orderRef = ostmap.get(ord.ordNo)
        var remstk = fStk
        if (orderRef != None && fStk>=0) {
          var oDTSLst = orderRef.get
          var stfilter = oDTSLst.filter { x => x.storeId == st.hier_lfd }
          val spt = stfilter.head
          //          spt.dist1 = spt.dist1 + fStk
          var sast = stlst.filter { x => x.hier_lfd == st.hier_lfd }
          var str = sast.head
          remstk = doDistToSplits(str, spt, moq, moqFlag, fStk,isfact) //
          str.assQty_=(str.assQty1 + str.assQty2 + str.assQty3 + str.assQty4); //str.assQty1_=(str.assQty1 + fStk)
          ord.distQty = ord.distQty + fStk-remstk

          ostmap += ord.ordNo -> oDTSLst
          newDistToDC = newDistToDC - fStk+remstk
          remstk
        }else if(fStk<0){
          newDistToDC = newDistToDC - fStk
          remstk=0
        }

//        newDistToDC = newDistToDC - fStk+remstk
        remstk
      }
      def doFactorDist(ord: StockOrderEntity, dQty: Float): StockOrderEntity = {

        var distStk = dQty
        if (distStk - newDistToDC > 0) distStk = newDistToDC
        var actDist = distStk
        val stCount = lstspt.size
        val stList = lstspt
        var factQty = 0f
        lstspt.foreach(st => {
          if (actDist > 0 && newDistToDC > 0) {
            //get the factor form factor map computed earlier and round the quantity
            var fStk: Float = 0f
            fStk = (distStk * st.getStoreDistPercentage / 100)

            fStk = calc.getCeiled2MOQ(fStk, moq, moqFlag)
            if (fStk < moq && st._assQty < moq) fStk = moq
            fStk = calc.checkQty(ord.remStock, fStk, moq, moqFlag)
            if (fStk > actDist) factQty = fStk - actDist
            if (fStk > 0) {
              if (tourStores.contains(st.hier_lfd)) {
                var res = getStoreTours(st, moq) 
                if(res._1!=0){var remqty= updateOrderStoreMap4tours(ord, st, fStk,true)
                 if(remqty>0)updateOrderStoreMap4tours(ord, st, remqty,true)
                  actDist = actDist - fStk}
              }
              else { updateOrderStoreMap(ord, st, fStk)
                     actDist = actDist - fStk 
              }
            }
          }
        })
        //      !!!!!important while rounding there might be rounding difference
        //      so compute rounding difference and for the difference call one MOQ distribution
        if (factQty > 0) {
          var str = lstspt.maxBy(_._assQty1)
//          println("factor qty reduce "+str.sid)
//          if (tourStores.contains(str.hier_lfd)) updateOrderStoreMap4tours(ord,str,-factQty)
//           else 
             updateOrderStoreMap(ord, str, -factQty)
          //                 str.assQty_=(str.assQty  -factQty); str.assQty1_=(str.assQty1 - factQty)
        }

        val roundDiff = actDist
        if (roundDiff > 0) {
          isDiffDist = true
          ((roundDiff - count1 * getMoqQty(moq, moqFlag)) > 0 && (actDist != distStk)) match {
            case true  => doFactorDist(ord, roundDiff)
            case false => doOneMoqDist(ord, roundDiff)
          }
        }
        ord

      }

   def doDistToSplits(st: StockAssignStoreEntity, stBase: SplitEntity, moq: Float, moqFlag: Boolean, qty: Float,isfact:Boolean=false) = {
    var stEntity = st
    var stBaseEntity = stBase
    var rQty = 0f
    var tDist = qty//calc.getRounded2MOQ(qty, moq, moqFlag)
    var sptMap:Map[Int,Float]=Map()
    if (tDist > 0) {
      tourStores.get(st.hier_lfd).map{f => {
        
        if(!excludetours4push._1 && f._1==1) sptMap=sptMap+(1->(stEntity.assQty1-stEntity.wishQty1))
        if(!excludetours4push._2 && f._2==1) sptMap=sptMap+(2->(stEntity.assQty2-stEntity.wishQty2))
        if(!excludetours4push._3 && f._3==1) sptMap=sptMap+(3->(stEntity.assQty3-stEntity.wishQty3))
        if(!excludetours4push._4 && f._4==1) sptMap=sptMap+(4->(stEntity.assQty4-stEntity.wishQty4))
        
      }}
      
     
        var tSptQty = sptMap.size
        println("key dist--- "+st.sid +" - "+ ListMap(sptMap.toSeq.sortBy(_._2).reverse:_*) )
        //make on MOQ distribution
        for (a <- ListMap(sptMap.toSeq.sortBy(_._2).reverse:_*) if (tDist > 0)) {
          a._1 match {
            case 1 => {
              if ((stEntity._assQty1 == 0 || st._assQty1 >= moq || st._wishQty1 > 0) && tDist - moq >= 0 ) {
                stBaseEntity.dist1 = stBaseEntity.dist1 + moq
                stEntity._assQty1 = stEntity._assQty1 + moq
                tDist = tDist - moq
              }
            }
            case 2 => {
              if ((stEntity._assQty2 == 0 || st._assQty2 >= moq || st._wishQty2 > 0)&& tDist - moq >= 0 ) {
                stBaseEntity.dist2 = stBaseEntity.dist2 + moq
                stEntity._assQty2 = stEntity._assQty2 + moq
                tDist = tDist - moq
              }
            }
            case 3 => {
              if ((stEntity._assQty3 == 0 || st._assQty3 >= moq || st._wishQty3 > 0) && tDist - moq >= 0 ) {
                stBaseEntity.dist3 = stBaseEntity.dist3 + moq
                stEntity._assQty3 = stEntity._assQty3 + moq
                tDist = tDist - moq
              }
            }
            case 4 => {
              if ((stEntity._assQty4 == 0||st._assQty4 >= moq || st._wishQty4 > 0) && tDist - moq >= 0 ) {
                stBaseEntity.dist4 = stBaseEntity.dist4 + moq
                stEntity._assQty4 = stEntity._assQty4 + moq
                tDist = tDist - moq
              }
            }
          }
        }
        //make factor distribution 
       if(isfact) { 
         
         var rQty=tDist
         for (a <- sptMap if (tDist > 0)) {
           val stpF = 100 / tSptQty
           var fStk = (tDist * stpF / 100)
            fStk = calc.getCeiled2MOQ(fStk, moq, moqFlag)
            if (fStk < moq && st._assQty < moq) fStk = moq
            fStk = calc.checkQty(tDist, fStk, moq, moqFlag)
            rQty=rQty-fStk
          a._1 match {
            case 1 => {
              
              stBaseEntity.dist1 = stBaseEntity.dist1 + fStk
              stEntity._assQty1 = stEntity._assQty1 + fStk
            }
            case 2 => {
              
              stBaseEntity.dist2 = stBaseEntity.dist2 + fStk
              stEntity._assQty2 = stEntity._assQty2 + fStk
            }
            case 3 => {
              
              stBaseEntity.dist3 = stBaseEntity.dist3 + fStk
              stEntity._assQty3 = stEntity._assQty3 + fStk
            }
            case 4 => {

              stBaseEntity.dist4 = stBaseEntity.dist4 + fStk
              stEntity._assQty4 = stEntity._assQty4 + fStk
              
            }
          }
        }
         tDist=rQty
       }
    }
    tDist
  }
     
    }
    def getMoqQty(moq: Float, moqFlag: Boolean): Float = if (moqFlag) moq else 1f
    
  }//end KeyDistribution
  
  def printCalEntity(selectedArticle: StockAssignArticleEntity){
    	log.info("********************* KeyDistribution for ARTICLE:" + selectedArticle.avg  + " ****************************")		
		log.info(" AVG:" + selectedArticle.avg + "\t" + "\t" + selectedArticle.wishQty + "\t" + selectedArticle.assQty  + "\t" + selectedArticle.remQty)				
		selectedArticle.dcEntities.foreach(dc => {						
			log.info("====================================================================================")
			log.info("  DC:" + dc.dcno + "  INFO: " + dc.moq + "\t" + dc.orderFactor + "\t" + dc.wishQty + "\t" + dc.assQty  + "\t" + dc.remQty)
			dc.orderList.foreach(ord =>  log.info("   ord: " +  ord.ordNo + "\t" + ord.delDate+  "\t" + ord.ordQty + "\t" + ord.phyQty + "\t" + ord.distQty  + "\t" + ord.remStock))
			dc.stEntities.foreach(st =>  log.info("   st: " +  st.sid + "\t" + st.wishQty + "\t" + st.assQty + "\t" + st.assQty1 + "\t" + st.assQty2 + "\t" + st.assQty3 + "\t" + st.assQty4))
			for ((clcOrdId, lbCalcSpEnty) <- dc.ordStMap) {								
				lbCalcSpEnty.foreach(split => log.info(   "   sp:" + clcOrdId  + "\t" + split.storeId + "\t" + split.dist1 + "\t" + split.dist2 + "\t" + split.dist3 + "\t" + split.dist4))				
			}//end of ordSt map iteration.
		  var dcAssQty = dc.ordStMap.foldLeft(0f)((a, b) => a + b._2.foldLeft(0f)((c, d) => c + (d.dist1 + d.dist2 + d.dist3 + d.dist4)))
		  log.info(" DC:" + dc.dcno + " assQty:" +  dcAssQty + " isCalcRequired:" + dc.isCalcRequired) 
		})
  }
  /*   */

}//end of class.