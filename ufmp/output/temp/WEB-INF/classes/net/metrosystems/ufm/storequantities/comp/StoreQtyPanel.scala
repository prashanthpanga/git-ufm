package net.metrosystems.ufm.storequantities.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.LinkedHashMap
import scala.collection.mutable.ListBuffer
import scala.math.round
import org.apache.wicket.markup.html.form.TextField
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.model.IModel
import org.apache.wicket.model.Model
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.storequantities.StoreQtyScreen
import net.metrosystems.ufm.storequantities.entity.StoreQtyArticleEntity
import net.metrosystems.ufm.storequantities.entity.StoreQtySelectedFilterEntity
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.RootAppConstants
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.behavior.PreOrderTableClickSelectionBehavior
import net.metrosystems.base.web.behavior.PreOrderTableHighlightBehavior
import net.metrosystems.base.web.component.MSPreOrderPageNavigatorWithSizeControl
import scala.math._

class StoreQtyPanel(id: String, var masterList: List[StoreQtyArticleEntity],puarEntity:StoreQtySelectedFilterEntity, mainPage: StoreQtyScreen) extends Panel(id) {

  /* Tab index initialization and maintaining 
  * the running number for Qty1/Qty2/comment fields
  */
  var qtytabIndex = 0
  var commnetTabIndex = (masterList.size * 2) + 2
  var maxTextFiledsPerpage=0
  val loadtable = "$(document).ready(function(){highletTable();});"

  var blnCommentEditable = if (mainPage.selFLEnty != null) (!mainPage.blnCutOffTime2 && !mainPage.blnRlease2Status) else false //  For comment Text Field

  /* variable that holds split information */
  var split1 = ""

  /* To capture the page number of Article list data view pager */
  var currArtListPage = 1
  var selArtRow = 1
  val dtFormat = DateUtil.newDateFormat

  /* Size of the page in page navigator for article list data view */
  var pageSize = 10
  val _masterList: ListBuffer[StoreQtyArticleEntity] = new ListBuffer()
  //_masterList.++=:(masterList.sortWith((a, b) => (a.artNr < b.artNr)))

  setNumberofTextBoxesInfo(masterList)
  
  /**
   * Sorting the article in the screen based on the fade out
   * The articles which are eligible for ordering are displayed first and the remaining are in last
   */
  artListSorting(masterList)

  def artListSorting(masterList: List[StoreQtyArticleEntity]) {
     if (puarEntity!=null && DateUtil.isPastDate(puarEntity.ordDay)) {	//UFM-1133
        _masterList.clear()
        _masterList ++= masterList
    }else if (_masterList != null &&_masterList.nonEmpty) {
      var tempList = _masterList.clone
      tempList = if (mainPage.isMovieEnable) {
        tempList.map { mele =>
          {
            if (mainPage.sqsMap.isDefinedAt(mele.projetId)) { mele.sqsBoxes_=(mainPage.sqsMap.get(mele.projetId).get._1); mele.sqsDMS_=((mainPage.sqsMap.get(mele.projetId).get._2 * mele.dms)); mele.sqsSB_=(mainPage.sqsMap.get(mele.projetId).get._3) }
            mele
          }
        }
      } else {
        tempList.map { mele =>
          {
            if (mainPage.sqsMap.isDefinedAt(mele.projetId)) { mele.sqsBoxes_=(mainPage.sqsMap.get(mele.projetId).get._1); mele.sqsDMS_=((mainPage.sqsMap.get(mele.projetId).get._2 * mele.DMS)); mele.sqsSB_=(mainPage.sqsMap.get(mele.projetId).get._3) }
            mele
          }
        }
      }

      if (mainPage.selFLEnty.articleList == RootAppConstants.Blocked_Articles || mainPage.selFLEnty.articleList == RootAppConstants.Unblocked_Articles) {
        if (mainPage.selFLEnty.articleList == RootAppConstants.Blocked_Articles) tempList = tempList.filter(_.blockArt)
        if (mainPage.selFLEnty.articleList == RootAppConstants.Unblocked_Articles) tempList = tempList.filter(!_.blockArt)
        _masterList.clear
        _masterList.++=(tempList)
      }
      
     /*To Filter the IBC articles and sort them on to top of the screen: UFM-449*/ 
      val listOfIBC = _masterList.filter(ele => ele.getIBCArt)
      val listNonIBC = _masterList diff listOfIBC
      val filteredListNonIBC = listNonIBC.sortWith((a1, a2) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp,mainPage.comsOrdNUm) == 0) if (a1.avg.compareTo(a2.avg) < 0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) < 0) true
            else false)
      
      val finalList = listOfIBC ++ filteredListNonIBC
        _masterList.clear
        _masterList.++=(finalList)
      
     _masterList.foreach { dispEle =>
        for (dbEle <- masterList if (dbEle.avg == dispEle.avg)) {
          _masterList.update(_masterList.indexOf(dispEle), dbEle)
        } //end of for loop
      } //end of _masterList foreach

    } else {
      val listOfIBC = masterList.filter(ele => ele.getIBCArt)
      val listIBC: ListBuffer[StoreQtyArticleEntity] = new ListBuffer()
      listIBC.++=(listOfIBC.filter(ele => (ele.isArtEligible4Ord1 || ele.isArtEligible4Ord2)).sortWith((a, b) => (a.artNr < b.artNr)))
      listIBC.++=(listOfIBC.filterNot(ele => (ele.isArtEligible4Ord1 || ele.isArtEligible4Ord2)).sortWith((a, b) => (a.artNr < b.artNr)))
      val listNonIBC: ListBuffer[StoreQtyArticleEntity] = new ListBuffer()
      listNonIBC.++=((masterList diff listOfIBC).filter(ele => (ele.isArtEligible4Ord1 || ele.isArtEligible4Ord2)).sortWith((a1, a2) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp,mainPage.comsOrdNUm) == 0) if (a1.avg.compareTo(a2.avg) < 0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) < 0) true
            else false))
            
      listNonIBC.++=((masterList diff listOfIBC).filterNot(ele => (ele.isArtEligible4Ord1 || ele.isArtEligible4Ord2)).sortWith((a1, a2) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp,mainPage.comsOrdNUm) == 0) if (a1.avg.compareTo(a2.avg) < 0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) < 0) true
            else false))
       val finalList = listIBC ++ listNonIBC
      _masterList.clear
      _masterList.++=(finalList)
      
  //	UFM-1082    
  val filterlist=(_masterList.filter(ele=>((ele.getprocCode!=7)&&(ele.delDay1!=null)&&(ele.delDay1.after(DateUtil.today)))))
  val Finalfilterlist=(filterlist.filter(ele=>(((ele.delDay2!=null)&&(ele.delDay2.after(DateUtil.today))) || (ele.delDay2==null))))
  log.info("filter list size : " +filterlist.size)
  log.info("final filter list size : " +Finalfilterlist.size)
  log.info("not filtered article size : " +(_masterList.filter(ele=>((ele.delDay1!=null)&&(ele.delDay1.after(DateUtil.today))))).size)
  val unplannedFilterList=(_masterList.filter(ele=>(ele.isFromNightRunNot==true)))
  log.info("unplanned article list size :" + unplannedFilterList.size)
  Finalfilterlist.++=(unplannedFilterList)
      _masterList.clear()
      _masterList.++=(Finalfilterlist)
      log.info("finalllllll"+Finalfilterlist.size)
      
      /* _masterList.++=(masterList.filter(ele => (ele.isArtEligible4Ord1 || ele.isArtEligible4Ord2)).sortWith((a, b) => (a.artNr < b.artNr)))
      _masterList.++=(masterList.filterNot(ele => (ele.isArtEligible4Ord1 || ele.isArtEligible4Ord2)).sortWith((a, b) => (a.artNr < b.artNr)))*/
    }
  }

  val session = getSession().asInstanceOf[RootSession]
  val artList4CumValueQty1: ListBuffer[StoreQtyArticleEntity] = new ListBuffer[StoreQtyArticleEntity]()
  val artList4CumValueQty2: ListBuffer[StoreQtyArticleEntity] = new ListBuffer[StoreQtyArticleEntity]()
  artList4CumValueQty1.++=(masterList.filter(art => (art.ordQty1 > 0f )))
  artList4CumValueQty2.++=(masterList.filter(art => (art.ordQty2 > 0f)))
  val storeQtyArtListForm = new Form("storeQtyArtListForm")
  add(storeQtyArtListForm)
  storeQtyArtListForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")

  mainwmc.setOutputMarkupId(true)
  storeQtyArtListForm.add(mainwmc)

  val abstCalbackUrlNexPag = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      // currArtListPage = _masterList.indexOf(selectedArticle)
      currArtListPage = setArtPage()
      target.appendJavaScript("$('input[name=next]').click();")
    }
  }

  add(abstCalbackUrlNexPag)

  /**
   *  Create a promotional modal window component and add it to the Panel
   */
  var modal = new MSModalWindow("modal")
  // modal.setInitialHeight(400)
  // modal.setInitialWidth(1000)
  storeQtyArtListForm.add(modal)

  /**
   *  Create a split modal window component and add it to the Panel
   */
  var splitModal = new MSModalWindow("splitModal")
  // modal.setInitialHeight(400)
  // modal.setInitialWidth(1000)
  storeQtyArtListForm.add(splitModal)

  /* This attribute holds the currently selected article for which the DC information is shown
     By making it an attribute, it is possible to access it also in the DC or Store Panel */
  var selectedArticle: StoreQtyArticleEntity = null

  /* This will be used in store details panel */
  var storeArticleLblInfo = ""

  /* Set the initial values if required, to any variables */
  doInitialize
  setArtPage

  /* Create Header List
   The Header is created by adding AJAX Links to a WebMarkupContainer
   Additionally we add the IDs of the Links to a ListMap
   This ListMap is later used during the population of the data to decide if the column shall be visible or not
   If the Header column is visible then the data column shall also be visible 
   and the other way round.
   */

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();
  mainwmc add createIndicatingAjaxLink("sortgroupLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("subsysNumberLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("merchandizegroupLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("asstCodeLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("articleDescriptionLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("variantDescriptionLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("dcMoqLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("blockartLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("klbmLnk", linkMap)
   val klbmTotal = new TextField("klbmTotal",Model.of("0.00"))
      klbmTotal.setOutputMarkupId(true)
      klbmTotal.setEnabled(false)
      mainwmc.add(klbmTotal)
  mainwmc add createIndicatingAjaxLink("orderQty1Lnk", linkMap)
  val ordeQtyTotal = new TextField("ordeQtyTotal", Model.of("0.00"))
      ordeQtyTotal.setOutputMarkupId(true)
      ordeQtyTotal.setEnabled(false)
      mainwmc.add(ordeQtyTotal)
  mainwmc add createIndicatingAjaxLink("delDay1Lnk", linkMap)
  // mainwmc add createIndicatingAjaxLink("split1Lnk", linkMap)
  mainwmc add createIndicatingAjaxLink("orderQty2Lnk", linkMap)
  val ordeQty2Total = new TextField("ordeQty2Total", Model.of("0.00"))
      ordeQty2Total.setOutputMarkupId(true)
      ordeQty2Total.setEnabled(false)
      mainwmc.add(ordeQty2Total)
  mainwmc add createIndicatingAjaxLink("delDay2Lnk", linkMap)
  // mainwmc add createIndicatingAjaxLink("split2Lnk", linkMap)
  val dd1 = new TextField("DD1",Model.of("0.00"))
     dd1.setOutputMarkupId(true)
     dd1.setEnabled(false)
     mainwmc.add(dd1)

  mainwmc add createIndicatingAjaxLink("storeStockLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("storeSalesLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("DMSLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("todayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("futureLnk", linkMap)

  mainwmc add createIndicatingAjaxLink("salespricetodayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("salespriceDD1Lnk", linkMap)
  val spDD1Total = new TextField("spDD1Total",Model.of("0.00"))
      spDD1Total.setOutputMarkupId(true)
      spDD1Total.setEnabled(false)
      mainwmc.add(spDD1Total)
  mainwmc add createIndicatingAjaxLink("salespriceDD2Lnk", linkMap)
   val spDD2Total = new TextField("spDD2Total",Model.of("0.00"))
      spDD2Total.setOutputMarkupId(true)
      spDD2Total.setEnabled(false)
      mainwmc.add(spDD2Total)

  // mainwmc add createIndicatingAjaxLink("commentsLnk", linkMap)

  mainwmc add createIndicatingAjaxLink("taxClassLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("salesbundleLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("buyingbundleLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("buyingbundleQtyLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("vaLnk", linkMap)

  mainwmc add createIndicatingAjaxLink("dcNrLnk", linkMap)
  // mainwmc add createIndicatingAjaxLink("dcNameLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("flowTypeLnk", linkMap)

  mainwmc add createIndicatingAjaxLink("openDeliveryLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("openDelDateLnk", linkMap)

  mainwmc add createIndicatingAjaxLink("acot1Lnk", linkMap)
  mainwmc add createIndicatingAjaxLink("acot2Lnk", linkMap)

  /* IM20845211: To improve performance
  mainwmc add createIndicatingAjaxLink("marginLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("buyingpriceLnk", linkMap)
  */
  cumValueDisplay(artList4CumValueQty1,artList4CumValueQty2)
  def cumValueDisplay(artList4CumValueQty1: ListBuffer[StoreQtyArticleEntity],artList4CumValueQty2: ListBuffer[StoreQtyArticleEntity]){
  if (artList4CumValueQty1.size > 0) {
        var cumValue = 0f
        var cumOrderty1 =0f
        var CumValueDD1 = 0f
        artList4CumValueQty1.foreach(ele=> {
          if(ele.buyingBdlQty>1)
          {
            cumOrderty1 += ele.ordQty1 * ele.buyingBdlQty
            cumValue += ele.ordQty1
            CumValueDD1 += ele.vkSellPriceDD1 * (ele.ordQty1 * ele.buyingBdlQty)
          }else{
          cumOrderty1 += ele.ordQty1
          if(ele.dcmoq >0) cumValue +=(ele.ordQty1/ele.dcmoq) else cumValue += ele.ordQty1
          CumValueDD1 += ele.vkSellPriceDD1*ele.ordQty1}
        })
        klbmTotal.setDefaultModelObject(cumOrderty1)
        ordeQtyTotal.setDefaultModelObject(cumValue)
        spDD1Total.setDefaultModelObject(CumValueDD1)
      }
      if (artList4CumValueQty2.size > 0) {     
        var cumValue = 0f 
        var cumOrderty2 =0f
        var CumValueDD2 = 0f
        artList4CumValueQty2.foreach(ele=> {
          if(ele.buyingBdlQty>1)
          {
            cumOrderty2 += ele.ordQty2 * ele.buyingBdlQty
            cumValue += ele.ordQty2
            CumValueDD2 += ele.vkSellPriceDD2 * (ele.ordQty2 * ele.buyingBdlQty)
          }else{
          cumOrderty2 += ele.ordQty2
          if(ele.dcmoq >0) cumValue +=(ele.ordQty2/ele.dcmoq) else cumValue += ele.ordQty2
          CumValueDD2 += ele.vkSellPriceDD2*ele.ordQty2}                 
        })
        dd1.setDefaultModelObject(cumOrderty2)
        ordeQty2Total.setDefaultModelObject(cumValue)
        spDD2Total.setDefaultModelObject(CumValueDD2)
      }
  }
  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Clear the master list */
        masterList = Nil; masterList.++=(_masterList.toList);
        _masterList.clear();

        var sortingAlg = this.getId() match {

          case ("sortgroupLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.sortGrpNr < a2.sortGrpNr) true else false
          case ("sortgroupLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.sortGrpNr > a2.sortGrpNr) true else false
          case ("subsysNumberLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.subSysNr < a2.subSysNr) true else false
          case ("subsysNumberLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.subSysNr > a2.subSysNr) true else false
          case ("merchandizegroupLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) == 0) if (a1.avg.compareTo(a2.avg) < 0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) < 0) true
            else false
            case ("merchandizegroupLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) == 0) if (a1.avg.compareTo(a2.avg) > 0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) > 0) true
            else false

            case ("artnoLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.artNr < a2.artNr) true else false
          case ("artnoLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.artNr > a2.artNr) true else false
          case ("varnoLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.varNr < a2.varNr) true else false
          case ("varnoLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.varNr > a2.varNr) true else false
          case ("asstCodeLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) =>  if (a1.asstCode == null) false else if (a2.asstCode == null) true  else if (a1.asstCode < a2.asstCode) true else false
          case ("asstCodeLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.asstCode == null) true else if (a2.asstCode == null) false else if (a1.asstCode > a2.asstCode) true else false
          case ("articleDescriptionLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.artDesc < a2.artDesc) true else false
          case ("articleDescriptionLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.artDesc > a2.artDesc) true else false
          case ("variantDescriptionLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.varDesc < a2.varDesc) true else false
          case ("variantDescriptionLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.varDesc > a2.varDesc) true else false
          case ("dcMoqLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.dcmoq < a2.dcmoq) true else false
          case ("dcMoqLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.dcmoq > a2.dcmoq) true else false
          case ("klbmLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.klbm < a2.klbm) true else false
          case ("klbmLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.klbm > a2.klbm) true else false
          case ("blockartLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.blockArt < a2.blockArt) true else false
          case ("blockartLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.blockArt > a2.blockArt) true else false
          case ("orderQty1Lnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.ordQty1 + a1.multiordQty2 + a1.multiordQty3 +a1.multiordQty4 < a2.ordQty1 + a2.multiordQty2 + a2.multiordQty3 +a2.multiordQty4) true else false
          case ("orderQty1Lnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.ordQty1 + a1.multiordQty2 + a1.multiordQty3 +a1.multiordQty4 > a2.ordQty1 + a2.multiordQty2 + a2.multiordQty3 +a2.multiordQty4) true else false

          case ("delDay1Lnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => {
            if (a1.delDay1 == null) false else if (a2.delDay1 == null) true else if ((a1.delDay1).before(a2.delDay1)) true else false
          }
          case ("delDay1Lnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => {
            if (a1.delDay1 == null) true else if (a2.delDay1 == null) false else if ((a1.delDay1).after(a2.delDay1)) true else false
          }

          case ("split1Lnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.maxSplitAtArtLevel < a2.maxSplitAtArtLevel) true else false
          case ("split1Lnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.maxSplitAtArtLevel > a2.maxSplitAtArtLevel) true else false
          case ("orderQty2Lnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.ordQty2 + a1.multiordQty22 + a1.multiordQty23 +a1.multiordQty24 < a2.ordQty2 + a2.multiordQty22 + a2.multiordQty23 +a2.multiordQty24) true else false
          case ("orderQty2Lnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.ordQty2 + a1.multiordQty22 + a1.multiordQty23 +a1.multiordQty24 > a2.ordQty2 + a2.multiordQty22 + a2.multiordQty23 +a2.multiordQty24) true else false

          case ("delDay2Lnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => {
            if (a1.delDay2 == null) false else if (a2.delDay2 == null) true else if ((a1.delDay2).before(a2.delDay2)) true else false
          }
          case ("delDay2Lnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => {
            if (a1.delDay2 == null) true else if (a2.delDay2 == null) false else if ((a1.delDay2).after(a2.delDay2)) true else false

          }

          case ("split2Lnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.maxSplitAtArtLevel < a2.maxSplitAtArtLevel) true else false
          case ("split2Lnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.maxSplitAtArtLevel > a2.maxSplitAtArtLevel) true else false
          /* case ("commentsLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.comments < a2.comments) true else false
          case ("commentsLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.comments > a2.comments) true else false*/
          case ("taxClassLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.taxClass < a2.taxClass) true else false
          case ("taxClassLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.taxClass > a2.taxClass) true else false
          case ("salesbundleLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.salesBdl < a2.salesBdl) true else false
          case ("salesbundleLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.salesBdl > a2.salesBdl) true else false
          case ("buyingbundleLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.gebiNr < a2.gebiNr) true else false
          case ("buyingbundleLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.gebiNr > a2.gebiNr) true else false
          case ("buyingbundleQtyLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.buyingBdlQty < a2.buyingBdlQty) true else false
          case ("buyingbundleQtyLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.buyingBdlQty > a2.buyingBdlQty) true else false
          case ("vaLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.va < a2.va) true else false
          case ("vaLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.va > a2.va) true else false
          case ("dcNrLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.dcNr < a2.dcNr) true else false
          case ("dcNrLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.dcNr > a2.dcNr) true else false
          /* case ("dcNameLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.dcName < a2.dcName) true else false
          case ("dcNameLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.dcName > a2.dcName) true else false
          */ case ("flowTypeLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.flowType < a2.flowType) true else false
          case ("flowTypeLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.flowType > a2.flowType) true else false
          case ("openDeliveryLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.openDelQtyCurrMonth < a2.openDelQtyCurrMonth) true else false
          case ("openDeliveryLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.openDelQtyCurrMonth > a2.openDelQtyCurrMonth) true else false
          case ("openDelDateLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.openDelQtyNextMonth < a2.openDelQtyNextMonth) true else false
          case ("openDelDateLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.openDelQtyNextMonth > a2.openDelQtyNextMonth) true else false
          case ("salespricetodayLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.vkSellPrice < a2.vkSellPrice) true else false
          case ("salespricetodayLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.vkSellPrice > a2.vkSellPrice) true else false
          case ("salespriceDD1Lnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.vkSellPriceDD1 < a2.vkSellPriceDD1) true else false
          case ("salespriceDD1Lnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.vkSellPriceDD1 > a2.vkSellPriceDD1) true else false

          case ("salespriceDD2Lnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.vkSellPriceDD2 < a2.vkSellPriceDD2) true else false
          case ("salespriceDD2Lnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.vkSellPriceDD2 > a2.vkSellPriceDD2) true else false
          /* IM20845211: To improve performance
          case ("marginLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.margin < a2.margin ) true else false
          case ("marginLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.margin > a2.margin) true else false
          case ("buyingpriceLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.ekBuyPriceToday < a2.ekBuyPriceToday ) true else false
          case ("buyingpriceLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.ekBuyPriceToday > a2.ekBuyPriceToday) true else false
          */
          case ("todayLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.todayQty < a2.todayQty) true else false
          case ("todayLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.todayQty > a2.todayQty) true else false
          case ("futureLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.futureQty < a2.futureQty) true else false
          case ("futureLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.futureQty > a2.futureQty) true else false
          case ("storeStockLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.storeStock < a2.storeStock) true else false
          case ("storeStockLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.storeStock > a2.storeStock) true else false
          case ("storeSalesLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.storeSales < a2.storeSales) true else false
          case ("storeSalesLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.storeSales > a2.storeSales) true else false
          case ("DMSLnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.dms < a2.dms) true else false
          case ("DMSLnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.dms > a2.dms) true else false

          case ("acot1Lnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.cot1 < a2.cot1) true else false
          case ("acot1Lnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.cot1 > a2.cot1) true else false

          case ("acot2Lnk") if ascendingSort => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.cot2 < a2.cot2) true else false
          case ("acot2Lnk") => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => if (a1.cot2 > a2.cot2) true else false

          case _ => (a1: StoreQtyArticleEntity, a2: StoreQtyArticleEntity) => true
        } // end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))

        /* now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
        mainwmc.addOrReplace(artListDataView)

        /* tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        //target.appendJavaScript("$('input[tabindex=1]').select();")
        /* Defect ID : 43430 : Fixed. The above line of code is commented and re-written as below */
        target.appendJavaScript(loadtable+"$('input:text:visible:enabled:first').select();")
      } // end of onClick
    } // end of MSIndicatingAjaxLink
    // to set user preferred column in panel 
    mainPage.rootSession.setUserPreferedColInPanel(msiAjaxLink, id, this)
    if (!RootApp.isUFOAttributesReq && (id == "DMSLnk" || id == "flowTypeLnk")) msiAjaxLink.setVisible(false)
    if (!RootApp.isBlockArtReq && id == "blockartLnk") msiAjaxLink.setVisible(false)
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } // end of createIndicatingAjaxLink
	  
	  
  /* To create the article list data view */
  var ldv = new ListDataProvider[StoreQtyArticleEntity](_masterList)

  var artListDataView = new DataView[StoreQtyArticleEntity]("artList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[StoreQtyArticleEntity]) {
      /* Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } // end of page size change check.

      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedArticle)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      wmc.setOutputMarkupId(true)
      item add wmc
      
      val multiQtywmc = new RowWMC("multiQtywmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedArticle)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      multiQtywmc.setOutputMarkupId(true)
      item add multiQtywmc

      /* To capture the selected row/object in the dc block*/
      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          selectedArticle = item.getModelObject()
          selArtRow = item.getIndex() + 1
          if (RootApp.isUFOAttributesReq) loadStoreAditionalInfoPanel(selectedArticle, target)
        }
      })

      val sqaEntity = item.getModelObject()
      maxTextFiledsPerpage += sqaEntity.tourList.filter(_==true ).size
      
      /*To get IBC articles and shown on top of the screen with red color for UFM-449*/
      sqaEntity.getIBCArt match {
        case true  => { wmc add (getIBCArtAttModifier)
        multiQtywmc add (getIBCArtAttModifier)
        }
        case false =>
      }
      
        /**
         * To set the red color font for IBC articles UFM-449
        */
        def getIBCArtAttModifier(): AttributeModifier = {
          var style = "background-color: #ff1000"
          new AttributeModifier("style", new Model[String](style))
        }

      wmc.add(new MSLabel("sortgroup", VarModel(if (sqaEntity.sortGrpNr != 0) sqaEntity.sortGrpNr else "")).setVisible(linkMap.get("sortgroupLnk").get.isVisible))
      wmc.add(new MSLabel("merchandizegroup", VarModel(sqaEntity.merchGrp)).setVisible(linkMap.get("merchandizegroupLnk").get.isVisible))
      wmc.add(new MSLabel("subsysNr", VarModel(if (sqaEntity.subSysNr == 0) "" else sqaEntity.subSysNr)).setVisible(linkMap.get("subsysNumberLnk").get.isVisible))

      wmc.add(MSAjaxLink("callPromotionPanelLnk",
        (target: AjaxRequestTarget) => {
          showPromotionModal(target, modal, sqaEntity)
        }).add(new MSLabel("artnr", VarModel(sqaEntity.artNr)).add(if (sqaEntity.isPromotionActive && !(sqaEntity.getIBCArt)) getRedAttModifier() else getBlackAttModifier()).setVisible(linkMap.get("artnoLnk").get.isVisible)))
      wmc.add(new MSLabel("varnr", VarModel(sqaEntity.varNr)).setVisible(linkMap.get("varnoLnk").get.isVisible))
      wmc.add(new MSLabel("asstCode", VarModel(sqaEntity.asstCode)).setVisible(linkMap.get("asstCodeLnk").get.isVisible))
      /* From CZ_SK_GAP29_enhance_store_quantity_screen_by_UFO_attributesdemand,Article description has been limited to 20 characters, 
          and when mouse over on article description tooltip shows the complete description */
      val artDesc = new MSLabel("artDesc", VarModel(if (sqaEntity.artDesc != null && sqaEntity.artDesc.size > 30) sqaEntity.artDesc.substring(0, 30) else sqaEntity.artDesc))
      val articleDescriptionLnk = MSAjaxLink("articleDescriptionLnk",
        (target: AjaxRequestTarget) => {

        })(MSCompSettings(() => true, () => false))
      articleDescriptionLnk.add(artDesc.setVisible(linkMap.get("articleDescriptionLnk").get.isVisible))
      val artDescWmc = MSWebMarkupContainer("artDescWmc", sqaEntity.artDesc)
      artDescWmc.setOutputMarkupId(true)
      artDescWmc.setOutputMarkupPlaceholderTag(true)
      artDescWmc.add(articleDescriptionLnk)
      wmc add artDescWmc
      wmc.add(new MSLabel("varDesc", VarModel(sqaEntity.varDesc)).setVisible(linkMap.get("variantDescriptionLnk").get.isVisible))

      /*18.2.000 Article Blocking in Store Quantity screen */
      MSAjaxCheckBox("blockArt", VarModel(sqaEntity.blockArt, sqaEntity.blockArt_=), (target: AjaxRequestTarget) => {
        chk4SelChkBx(sqaEntity, target)
      }, wmc)(MSCompSettings(() => RootApp.isBlockArtReq, () => true)).setVisible(linkMap.get("blockartLnk").get.isVisible)

      wmc.add(new MSLabel("dcMoq", VarModel(sqaEntity.dcmoq)).setVisible(linkMap.get("dcMoqLnk").get.isVisible))
      wmc.add(new MSCheckBox("dcMoqFactor", VarModel(sqaEntity.dcFactor)).setVisible(linkMap.get("dcMoqLnk").get.isVisible))
      wmc.add(new MSLabel("klbm", VarModel(sqaEntity.klbm)).setVisible(linkMap.get("klbmLnk").get.isVisible))
      if(RootApp.sqsBoxCap(puarEntity.puar.toInt).equalsIgnoreCase("1")&&(sqaEntity.buyingBdlQty==1)&&(sqaEntity.getKgPiece==1)&&(sqaEntity.dcFactor==true)){
      var vModelQty1 = VarModel(sqaEntity.ordQty1temp, sqaEntity.ordQty1temp_=)
      var txtQty1 = createTextField("orderQty1", vModelQty1, wmc, sqaEntity, item)}
      else{var vModelQty1 = VarModel(sqaEntity.ordQty1, sqaEntity.ordQty1_=)
      var txtQty1 = createTextField("orderQty1", vModelQty1, wmc, sqaEntity, item)}

      /*
       *UFM-676 as a store user I want to see number of expiry days of every article
       *in order to see in combinatin with last recieved date if the available stock is about to expire 
       * so that I can avoid out of stock situations*/
      val moveHistoryForUFO = sqaEntity.moveHistoryEntity
      val moveHistoryForMOVIE = sqaEntity.moveWSHistoryEntity
      val lastRecipe = if (mainPage.isMovieEnable) {
        if (moveHistoryForMOVIE != null && moveHistoryForMOVIE.size > 0)
          moveHistoryForMOVIE.head.lastRecipe._1
        else null
      } else { if (moveHistoryForUFO != null) moveHistoryForUFO.lastRecipe._1 else null }
      /*
       -UFM-746 SQS - highlighted delivery date
*/
      sqaEntity.setIsSlowMovingArticle_=(if (lastRecipe != null && !sqaEntity.getExpiryDays.isEmpty() && sqaEntity.getExpiryDays != null && sqaEntity.storeStock > 0 && sqaEntity.delDay1!=null )
        (DateUtil.isSameDay(DateUtil.getShiftedDay(lastRecipe, sqaEntity.getExpiryDays.toInt), sqaEntity.delDay1)
        || DateUtil.getShiftedDay(lastRecipe, sqaEntity.getExpiryDays.toInt).before(sqaEntity.delDay1))
      else false)
      
      val disDelDay1: String = if (sqaEntity.delDay1 != null) session.dateFormat.format(sqaEntity.delDay1) else ""
      wmc.add(new MSLabel("delDay1", VarModel(disDelDay1)).add(if(sqaEntity.getIsSlowMovingArticle)getRedAttModifier() else getBlackAttModifier()).setVisible(linkMap.get("delDay1Lnk").get.isVisible && !sqaEntity.isFromNightRunNot))

      if(RootApp.sqsBoxCap(puarEntity.puar.toInt).equalsIgnoreCase("1")&&(sqaEntity.buyingBdlQty==1)&&(sqaEntity.getKgPiece==1)&&(sqaEntity.dcFactor==true)){
      var vModelQty2 = VarModel(sqaEntity.ordQty2temp, sqaEntity.ordQty2temp_=)
      var txtQty2 = createTextField("orderQty2", vModelQty2, wmc, sqaEntity, item)}
      else{
      var vModelQty2 = VarModel(sqaEntity.ordQty2, sqaEntity.ordQty2_=)
      var txtQty2 = createTextField("orderQty2", vModelQty2, wmc, sqaEntity, item)
      }

      val disDelDay2: String = if (sqaEntity.delDay2 != null) session.dateFormat.format(sqaEntity.delDay2) else ""
      wmc.add(new MSLabel("delDay2", VarModel(disDelDay2)).setVisible(linkMap.get("delDay2Lnk").get.isVisible && !sqaEntity.isFromNightRunNot))
      wmc.add(new MSLabel("taxClass", VarModel(sqaEntity.taxClass)).setVisible(linkMap.get("taxClassLnk").get.isVisible))
      wmc.add(new MSLabel("salesbundle", VarModel(sqaEntity.salesBdl)).setVisible(linkMap.get("salesbundleLnk").get.isVisible))
      wmc.add(new MSLabel("buyingbundle", VarModel(sqaEntity.gebiNr)).setVisible(linkMap.get("buyingbundleLnk").get.isVisible))
      wmc.add(new MSLabel("buyingbundleQty", VarModel(sqaEntity.buyingBdlQty)).setVisible(linkMap.get("buyingbundleQtyLnk").get.isVisible))
      wmc.add(new MSLabel("va", VarModel(sqaEntity.va)).setVisible(linkMap.get("vaLnk").get.isVisible))

      /* From CZ_SK_GAP29_enhance_store_quantity_screen_by_UFO_attributes demand,Dc name field has been removed and 
         mouse over on DC number then tooltip shows the complete Dc name*/
      val dcNr = new MSLabel("dcNr", VarModel(sqaEntity.dcNr))
      val dcNrLnk = MSAjaxLink("dcNrLnk",
        (target: AjaxRequestTarget) => {

        })(MSCompSettings(() => true, () => false))
      dcNrLnk.add(dcNr.setVisible(linkMap.get("dcNrLnk").get.isVisible && !sqaEntity.isFromNightRunNot))
      val dcNrWmc = MSWebMarkupContainer("dcNrWmc", sqaEntity.dcName)
      dcNrWmc.setOutputMarkupId(true)
      dcNrWmc.setOutputMarkupPlaceholderTag(true)
      dcNrWmc.add(dcNrLnk)
      wmc add dcNrWmc
      wmc.add(new MSLabel("opendeliveryqty", VarModel(sqaEntity.openDelQtyCurrMonth)).setVisible(linkMap.get("openDeliveryLnk").get.isVisible))
      wmc.add(new MSLabel("opendeldate", VarModel(sqaEntity.openDelQtyNextMonth)).setVisible(linkMap.get("openDelDateLnk").get.isVisible))
      wmc.add(new MSLabel("salespriceToday", VarModel(sqaEntity.vkSellPrice)).setVisible(linkMap.get("salespricetodayLnk").get.isVisible))
      wmc.add(new MSLabel("salespriceDD1", VarModel(sqaEntity.vkSellPriceDD1)).setVisible(linkMap.get("salespriceDD1Lnk").get.isVisible))
      wmc.add(new MSLabel("salespriceDD2", VarModel(sqaEntity.vkSellPriceDD2)).setVisible(linkMap.get("salespriceDD2Lnk").get.isVisible))
      /* IM20845211: To improve performance
        wmc.add(new MSLabel("margin", VarModel(sqaEntity.margin)).setVisible(linkMap.get("marginLnk").get.isVisible))
        wmc.add(new MSLabel("buyingprice", VarModel(sqaEntity.ekBuyPriceToday)).setVisible(linkMap.get("buyingpriceLnk").get.isVisible))
       */
      wmc.add(new MSLabel("today", VarModel(sqaEntity.todayQty)).setVisible(linkMap.get("todayLnk").get.isVisible))
      wmc.add(new MSLabel("future", VarModel(sqaEntity.futureQty)).setVisible(linkMap.get("futureLnk").get.isVisible))
      /* storestock, flowtype and DMS are newly added fields from CZ_SK_GAP29_enhance_store_quantity_screen_by_UFO_attributes demand*/

      wmc.add(new MSLabel("storestock", VarModel(sqaEntity.storeStock)).setVisible(linkMap.get("storeStockLnk").get.isVisible))
      wmc.add(new MSLabel("storeSales", VarModel(sqaEntity.storeSales)).setVisible(linkMap.get("storeSalesLnk").get.isVisible))
      val finDMS = if (mainPage.isMovieEnable) sqaEntity.dms else sqaEntity.DMS
      sqaEntity.dms_=(finDMS)
      wmc.add(new MSLabel("DMS", VarModel(UFMUtils.Round(sqaEntity.dms, 2))).setVisible(linkMap.get("DMSLnk").get.isVisible && RootApp.isUFOAttributesReq))
      wmc.add(new MSLabel("flowType", VarModel(sqaEntity.flowType)).setVisible(linkMap.get("flowTypeLnk").get.isVisible && RootApp.isUFOAttributesReq))

      wmc.add(new MSLabel("cot1", VarModel(sqaEntity.cot1)).setVisible(linkMap.get("acot1Lnk").get.isVisible))

      wmc.add(new MSLabel("cot2", VarModel(sqaEntity.cot2)).setVisible(linkMap.get("acot2Lnk").get.isVisible))
      
      var multiordQty2 = VarModel(sqaEntity.multiordQty2, sqaEntity.multiordQty2_=)
      var multiordQtyText2 = createTextFieldForStasSplit("multiorderQty2", multiordQty2, multiQtywmc, sqaEntity, item)
      
      var multiordQty3 = VarModel(sqaEntity.multiordQty3, sqaEntity.multiordQty3_=)
      var multiordQtyText3 = createTextFieldForStasSplit("multiorderQty3", multiordQty3, multiQtywmc, sqaEntity, item)
      
      var multiordQty4 = VarModel(sqaEntity.multiordQty4, sqaEntity.multiordQty4_=)
      var multiordQtyText4 = createTextFieldForStasSplit("multiorderQty4", multiordQty4, multiQtywmc, sqaEntity, item)
      
     
      var multiordQty22 = VarModel(sqaEntity.multiordQty22, sqaEntity.multiordQty22_=)
      var multiordQtyText22 = createTextFieldForStasSplit("multiorderQty22", multiordQty22, multiQtywmc, sqaEntity, item)
      
      var multiordQty23 = VarModel(sqaEntity.multiordQty23, sqaEntity.multiordQty23_=)
      var multiordQtyText23 = createTextFieldForStasSplit("multiorderQty23", multiordQty23, multiQtywmc, sqaEntity, item)
      
      var multiordQty24 = VarModel(sqaEntity.multiordQty24, sqaEntity.multiordQty24_=)
      var multiordQtyText24 = createTextFieldForStasSplit("multiorderQty24", multiordQty24, multiQtywmc, sqaEntity, item)

      item add wmc
    } // end of populateItem
  } // end of art list DataView object
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  artListDataView.setItemsPerPage(pageSize)
  // end of createDataView  
  mainwmc.add(artListDataView)
  // mainwmc.add(new TableClickSelectionBehavior("#pageList", "", "$(this).find('input.inputdefaultqty1').select();"))
  //  mainwmc.add(new TableClickSelectionBehavior("#pageList", "", "$(this).select();"))
  mainwmc.add(new PreOrderTableClickSelectionBehavior("#pageList"))
  mainwmc.add(new PreOrderTableHighlightBehavior("#pageList"))

  /** This method is used to set save button status in button panel based on selection of check boxes */
  def chk4SelChkBx(sqaEntity: StoreQtyArticleEntity, target: AjaxRequestTarget) {
    sqaEntity.isBlockArtChanged = true
    mainPage.btnPanel.setSaveBtnClickStatus(false)
    mainPage.btnPanel.setSaveBtnStatus(true, target)
  }
  
  /**
   * This method creates an ajax enabled input field
   */
  def createTextField[T](markupid: String, model: IModel[T], container: WebMarkupContainer, sqae: StoreQtyArticleEntity, item: Item[StoreQtyArticleEntity]): MSRichGenTextField[T] = {
    val textField = MSRichGenTextField(markupid, model, container) {
      val (isOrdQtyTxtOneEnable, isOrdQtyTxtTwoEnable) = DateUtil.isSameDay(mainPage.selFLEnty.ordDay, DateUtil.getDate(dtFormat.format(DateUtil.getCurrentDate()))) match {
        case false => (sqae.delDay1 != null && mainPage.storespliteDelDates._1 && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot) && (sqae.delDay1.after(DateUtil.today)), sqae.delDay2 != null && mainPage.storespliteDelDates._1 && mainPage.sqUserRole == UserRole.FULLACCESS && (sqae.delDay2.after(DateUtil.today)))
        case true  => (sqae.isArtEligible4Ord1 && sqae.delDay1 != null && mainPage.storespliteDelDates._1 && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot) && (sqae.delDay1.after(DateUtil.today)), sqae.isArtEligible4Ord2 && sqae.delDay2 != null && mainPage.storespliteDelDates._1 && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot) && (sqae.delDay2.after(DateUtil.today)))
      }
      
      if (markupid.equals("orderQty1") && !mainPage.blnHistoryOrdDate) MSCompSettings(() => linkMap.get("orderQty1Lnk").get.isVisible, () => { isOrdQtyTxtOneEnable && !sqae.getIBCArt })
    // else if (markupid.equals("orderQty2") && !mainPage.blnHistoryOrdDate) MSCompSettings(() => linkMap.get("orderQty2Lnk").get.isVisible, () => { isOrdQtyTxtTwoEnable && !sqae.getIBCArt })
      else if (markupid.equals("orderQty2") && !mainPage.blnHistoryOrdDate) MSCompSettings(() => linkMap.get("orderQty2Lnk").get.isVisible, () => { isOrdQtyTxtTwoEnable && !sqae.getIBCArt })
      else if (markupid.equals("comments")) {
        if (!mainPage.blnCutOffTime1 && !mainPage.blnRlease1Status) {
          MSCompSettings(() => linkMap.get("commentsLnk").get.isVisible, () => { mainPage.sqUserRole == UserRole.FULLACCESS; sqae.isCommentEnable })
        } else if (!mainPage.blnCutOffTime2 && !mainPage.blnRlease2Status && sqae.delDay2 != null) {
          MSCompSettings(() => linkMap.get("commentsLnk").get.isVisible, () => { mainPage.sqUserRole == UserRole.FULLACCESS; sqae.isCommentEnable })
        } else { MSCompSettings(() => linkMap.get("commentsLnk").get.isVisible, () => false) }
      } else MSCompSettings(() => true, () => false)
    
    }
    val qty1Enabled = !mainPage.blnCutOffTime1 && !mainPage.blnHistoryOrdDate && sqae.delDay1 != null && mainPage.storespliteDelDates._1 && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot) && (sqae.delDay1.after(DateUtil.today))
    val qty2Enabled = !mainPage.blnCutOffTime2 && !mainPage.blnHistoryOrdDate && sqae.delDay2 != null && mainPage.storespliteDelDates._1 && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot) && (sqae.delDay2.after(DateUtil.today))
    
    val (isOrdQtyOneEnable, isOrdQtyTwoEnable) = DateUtil.isSameDay(mainPage.selFLEnty.ordDay, DateUtil.getDate(dtFormat.format(DateUtil.getCurrentDate()))) match {
        case false => (sqae.delDay1 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot) && (sqae.delDay1.after(DateUtil.today)), sqae.delDay2 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot) && (sqae.delDay2.after(DateUtil.today)))
        case true  => (sqae.isArtEligible4Ord1 && sqae.delDay1 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot) && (sqae.delDay1.after(DateUtil.today)), sqae.isArtEligible4Ord2 && sqae.delDay2 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot) && (sqae.delDay2.after(DateUtil.today)))
      }
    
    val qty1EnableCheck = isOrdQtyOneEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._1
    val qty2EnableCheck = isOrdQtyTwoEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._1
    /* Horizantal tabing, i.e. qty1 -> qty2 */
    /*QC39982 : Fix, genereate tabindex only for the editable order quantity fields in a page */
    if ((markupid.equals("orderQty1") && qty1Enabled && qty1EnableCheck && linkMap.get("orderQty1Lnk").get.isVisible) || (markupid.equals("orderQty2") && qty2Enabled && qty2EnableCheck && linkMap.get("orderQty2Lnk").get.isVisible)) {
      if (markupid.equals("orderQty1")) {
        var tabIndex = generateQtyTabIndex()
        sqae.tabIndex_=(tabIndex)
        textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      } else {
        var tabIndex2 = generateQtyTabIndex()
        sqae.tabIndex_=(tabIndex2)
        textField.add(new AttributeModifier("tabindex", tabIndex2 + ""))
      }
    } else if (markupid.equals("comments"))
      textField.add(new AttributeModifier("tabindex", generateCommentTabIndex() + ""))

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        mainPage.removeMsg(target)
        mainPage.btnPanel.setSaveBtnClickStatus(false)

        /* If the quantity field is changed purposefully instead of
	    	   * doing in split modal dialogue, then the except the split1 
	    	   * all other will be assigned to zero 
	    	   * */
        if (markupid.equals("orderQty1")) {
          if (sqae.ordStatus1.equals("NEW")) {
            sqae.setChangeType(StateChangeType.UPDATE)
          }
          sqae.isQty1Modified = true
          var isDecimal=false
          if(sqae.dcmoq% 1 != 0){
            isDecimal=true
          }
          else{
            isDecimal=false
          }
          
          if(RootApp.sqsBoxCap(puarEntity.puar.toInt).equalsIgnoreCase("1")&&(sqae.buyingBdlQty==1)&&(sqae.getKgPiece == 1)){
            if (sqae.dcFactor) {
              val resultMoq = ceil(sqae.ordQty1temp).toFloat
              sqae.ordQty1temp_=(resultMoq)
              target.add(textField)
              val result=getOneDicimal(resultMoq*sqae.dcmoq)
              sqae.ordQty1_=(result)
             
          }
          else {
            if (sqae.ordQty1 > 0 && sqae.ordQty1 <= sqae.dcmoq) {
              sqae.ordQty1_=(sqae.dcmoq)
              target.add(textField)
            } else {
              if (sqae.getKgPiece == 1) {
                var qty1 = getOneDicimal(sqae.ordQty1);
                sqae.ordQty1_=(qty1)
              } else {
                var qty1 = getRounded2MOQ(sqae.ordQty1, sqae.dcmoq, sqae.dcFactor)
                sqae.ordQty1_=(qty1)
              }
              target.add(textField)
            }

          }
          }
            
          if(RootApp.sqsBoxCap(puarEntity.puar.toInt).equalsIgnoreCase("1")&&(sqae.buyingBdlQty>1)){
            /*
           * implementing moq factor for the entered grQty 
           */
          if (sqae.dcFactor && sqae.ordQty1 > 0) {
            val resultMoq = getRounded2MOQ(sqae.ordQty1, sqae.dcmoq, sqae.dcFactor)
            sqae.ordQty1_=(resultMoq)
            target.add(textField)
          } else {
            if (sqae.ordQty1 > 0 && sqae.ordQty1 <= sqae.dcmoq) {
              sqae.ordQty1_=(sqae.dcmoq)
              target.add(textField)
            } else {
              if (sqae.getKgPiece == 1) {
                var qty1 = getOneDicimal(sqae.ordQty1);
                sqae.ordQty1_=(qty1)
              } else {
                var qty1 = getRounded2MOQ(sqae.ordQty1, sqae.dcmoq, sqae.dcFactor)
                sqae.ordQty1_=(qty1)
              }
              target.add(textField)
            }

          }
          }
          else{
          /*
	    	   * implementing moq factor for the entered grQty 
	    	   */
          if (sqae.dcFactor && sqae.ordQty1 > 0) {
            val resultMoq = getRounded2MOQ(sqae.ordQty1, sqae.dcmoq, sqae.dcFactor)
            sqae.ordQty1_=(resultMoq)
            target.add(textField)
          } else {
            if (sqae.ordQty1 > 0 && sqae.ordQty1 <= sqae.dcmoq) {
              sqae.ordQty1_=(sqae.dcmoq)
              target.add(textField)
            } else {
              if (sqae.getKgPiece == 1) {
                var qty1 = getOneDicimal(sqae.ordQty1);
                sqae.ordQty1_=(qty1)
              } else {
                var qty1 = getRounded2MOQ(sqae.ordQty1, sqae.dcmoq, sqae.dcFactor)
                sqae.ordQty1_=(qty1)
              }
              target.add(textField)
            }

          }
          }

          /* cut off time 1*/
          sqae.bestZeit_=(1)
          if (sqae.ordQty1 >= 0) {
            sqae.splitEnty1.qty1_=(sqae.ordQty1)
            if(sqae.flowType.equalsIgnoreCase("STAS")&& mainPage.storeMultiSplit){
            sqae.splitEnty1.qty2_=(sqae.multiordQty2)
            sqae.splitEnty1.qty3_=(sqae.multiordQty3)
            sqae.splitEnty1.qty4_=(sqae.multiordQty4)}
            else
            {
              sqae.splitEnty1.qty2_=(0)
            sqae.splitEnty1.qty3_=(0)
            sqae.splitEnty1.qty4_=(0)
            }
            var commentsField = container.get("comments")
            if (commentsField != null) {
              target.add(commentsField)
            }

            // Enable the Save & Release1 buttons
            mainPage.btnPanel.setSaveBtnStatus(true, target)
            val dateFormat = DateUtil.dateFormat
            if (!mainPage.selFLEnty.ordDay.after(DateUtil.getDate(dateFormat.format(DateUtil.getCurrentDate()))))
              mainPage.btnPanel.setRelease1BtnStatus(true && mainPage.ReleaseButtonStatus, target)

          } else {
            sqae.ordQty1_=(0)
            sqae.splitEnty1.qty1_=(sqae.ordQty1)
            sqae.splitEnty1.qty2_=(0)
            sqae.splitEnty1.qty3_=(0)
            sqae.splitEnty1.qty4_=(0)
            target.add(textField)
          }
          def checkBoxes1(sqae: StoreQtyArticleEntity): Boolean = {
            if (sqae.buyingBdlQty == 1)
              sqae.sqsBoxes != 0 && sqae.sqsBoxes < (sqae.ordQty1 / sqae.dcmoq).toInt
            else
              true
          }

          if (sqae.sqsSB != 0 && sqae.sqsSB < sqae.ordQty1 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_maxDMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsSB.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();} ")
          else if (checkBoxes1(sqae) && sqae.sqsDMS != 0 && sqae.sqsDMS < sqae.ordQty1 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();}")
          // else if(sqae.sqsDMS!=0&&sqae.sqsDMS<sqae.ordQty1)  target.appendJavaScript("if(!confirm( '"+mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString ))+"'  )){return $('input[tabindex=" + ((sqae.tabIndex )) + "]').select();}")

        } else if (markupid.equals("orderQty2")) {

          if (sqae.ordStatus2.equals("NEW")) {
            sqae.setChangeType(StateChangeType.UPDATE)
          }
          sqae.isQty2Modified = true
          /* Enable Release2 Button */
          if ((mainPage.blnCutOffTime1 || mainPage.blnRlease1Status) && !mainPage.blnCutOffTime2)
            mainPage.btnPanel.setRelease2BtnStatus(true, target)
          var isDecimal=false
          if(sqae.dcmoq% 1 != 0){
            isDecimal=true
          }
          else{
            isDecimal=false
          }
          if(RootApp.sqsBoxCap(puarEntity.puar.toInt).equalsIgnoreCase("1")&&(sqae.buyingBdlQty==1)&&(sqae.getKgPiece == 1)){
            if (sqae.dcFactor) {
              val resultMoq = ceil(sqae.ordQty2temp).toFloat
              sqae.ordQty2temp_=(resultMoq)
              target.add(textField)
              val result=getOneDicimal(resultMoq*sqae.dcmoq)
              sqae.ordQty2_=(result)     
          }
            else {
            if (sqae.ordQty2 > 0 && sqae.ordQty2 <= sqae.dcmoq) {
              sqae.ordQty2_=(sqae.dcmoq)
              target.add(textField)
            } else {
              if (sqae.getKgPiece == 1) {
                var qty2 = getOneDicimal(sqae.ordQty2);
                sqae.ordQty2_=(qty2)
              } else {
                var qty2 = getRounded2MOQ(sqae.ordQty2, sqae.dcmoq, sqae.dcFactor)
                sqae.ordQty2_=(qty2)
              }
              target.add(textField)
            }
          }
          }
          if(RootApp.sqsBoxCap(puarEntity.puar.toInt).equalsIgnoreCase("1")&&(sqae.buyingBdlQty>1)){
            /*
           * implementing moq factor for the entered grQty 
           */
          if (sqae.dcFactor) {
            val resultMoq = getRounded2MOQ(sqae.ordQty2, sqae.dcmoq, sqae.dcFactor)
            sqae.ordQty2_=(resultMoq)
            target.add(textField)
          } else {
            if (sqae.ordQty2 > 0 && sqae.ordQty2 <= sqae.dcmoq) {
              sqae.ordQty2_=(sqae.dcmoq)
              target.add(textField)
            } else {
              if (sqae.getKgPiece == 1) {
                var qty2 = getOneDicimal(sqae.ordQty2);
                sqae.ordQty2_=(qty2)
              } else {
                var qty2 = getRounded2MOQ(sqae.ordQty2, sqae.dcmoq, sqae.dcFactor)
                sqae.ordQty2_=(qty2)
              }
              target.add(textField)
            }
          }
          }
          else{
          /*
	    	   * implementing moq factor for the entered grQty 
	    	   */
          if (sqae.dcFactor) {
            val resultMoq = getRounded2MOQ(sqae.ordQty2, sqae.dcmoq, sqae.dcFactor)
            sqae.ordQty2_=(resultMoq)
            target.add(textField)
          } else {
            if (sqae.ordQty2 > 0 && sqae.ordQty2 <= sqae.dcmoq) {
              sqae.ordQty2_=(sqae.dcmoq)
              target.add(textField)
            } else {
              if (sqae.getKgPiece == 1) {
                var qty2 = getOneDicimal(sqae.ordQty2);
                sqae.ordQty2_=(qty2)
              } else {
                var qty2 = getRounded2MOQ(sqae.ordQty2, sqae.dcmoq, sqae.dcFactor)
                sqae.ordQty2_=(qty2)
              }
              target.add(textField)
            }
          }
          }

          /* cut off time 2*/
          sqae.bestZeit_=(2)
          if (sqae.ordQty2 >= 0) {
            sqae.splitEnty2.qty1_=(sqae.ordQty2)
            if(sqae.flowType.equalsIgnoreCase("STAS")&& mainPage.storeMultiSplit){
            sqae.splitEnty2.qty2_=(sqae.multiordQty22)
            sqae.splitEnty2.qty3_=(sqae.multiordQty23)
            sqae.splitEnty2.qty4_=(sqae.multiordQty24)}
            else
            {
              sqae.splitEnty2.qty2_=(0)
            sqae.splitEnty2.qty3_=(0)
            sqae.splitEnty2.qty4_=(0)
            }
            var commentsField = container.get("comments")
            if (commentsField != null) {
              target.add(commentsField)
            }
            /* Enable the Save button*/
            mainPage.btnPanel.setSaveBtnStatus(true, target)

          } else {
            sqae.ordQty2_=(0)
            sqae.splitEnty2.qty1_=(sqae.ordQty2)
            sqae.splitEnty2.qty2_=(0)
            sqae.splitEnty2.qty3_=(0)
            sqae.splitEnty2.qty4_=(0)
            target.add(textField)
          }
          def checkBoxes2(sqae: StoreQtyArticleEntity): Boolean = {
            if (sqae.buyingBdlQty == 1)
              sqae.sqsBoxes != 0 && sqae.sqsBoxes < (sqae.ordQty2 / sqae.dcmoq).toInt
            else
              true
          }
          if (sqae.sqsSB != 0 && sqae.sqsSB < sqae.ordQty2 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_maxDMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsSB.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();}")
          else if (checkBoxes2(sqae) && sqae.sqsDMS != 0 && sqae.sqsDMS < sqae.ordQty2 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();}")
          // else if(sqae.sqsDMS!=0&&sqae.sqsDMS<sqae.ordQty2)  target.appendJavaScript("if(!confirm( '"+mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString ))+"'  )){return $('input[tabindex=" + ((sqae.tabIndex2 )) + "]').select();}")

        } else if (markupid.equals("comments")) {

          /* Enable the Save button*/
          mainPage.btnPanel.setSaveBtnStatus(true, target)
          if (sqae.ordStatus1.equals("NEW")) {
            sqae.setChangeType(StateChangeType.UPDATE)
          }
        }
      }
    })
    
    if(RootApp.sqsBoxCap(puarEntity.puar.toInt).equalsIgnoreCase("1")&&sqae.buyingBdlQty==1&&sqae.getKgPiece == 1&&(sqae.dcFactor==true)){ 
    if (markupid.equals("orderQty1")) {
            val qty1=sqae.ordQty1
            val result=if(sqae.dcmoq >0)getOneDicimal(qty1/sqae.dcmoq) else qty1
            textField.setDefaultModelObject(result)
          }
    if (markupid.equals("orderQty2")) {
            val qty2=sqae.ordQty2
            val result=if(sqae.dcmoq >0)getOneDicimal(qty2/sqae.dcmoq) else qty2
            textField.setDefaultModelObject(result)
          }
    }
    
    textField.add(
      new AjaxEventBehavior("onfocus") {
        def onEvent(target: AjaxRequestTarget) {
          selArtRow = item.getIndex() + 1
          if (RootApp.isUFOAttributesReq) loadStoreAditionalInfoPanel(sqae, target)
        }
      })
   /*UFM-715*/
      val javaScript =
         "var lastId=$('input:text:visible:enabled:last').attr('id');"+
         "var currentId=$(document.activeElement).attr('id');"+
         "var compareResult=lastId.localeCompare(currentId);"+
         "if(event.keyCode == 9 && compareResult==0){ " +
          abstCalbackUrlNexPag.getCallbackScript() +
          "}"
      /* As part of QC39982: Fix, extra condition added for properly navigating to nextpage*/
      //if ((sqae.tabIndex == maxTextFiledsPerpage) &&((markupid.equals("orderQty1") && !qty2Enabled) || (markupid.equals("orderQty1") && !linkMap.get("orderQty2Lnk").get.isVisible) || markupid.equals("orderQty2"))) 
        textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))


    //QC41922: Row selection and highlighting on Tabbing through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected'); $(this).select(); }"
    textField.add(new AttributeModifier("onfocus", VarModel(js+loadtable)))

    textField
  } // end of createTextField  
  
  
   def createTextFieldForStasSplit[T](markupid: String, model: IModel[T], container: WebMarkupContainer, sqae: StoreQtyArticleEntity, item: Item[StoreQtyArticleEntity]): MSRichGenTextField[T] = {
    val textField = MSRichGenTextField(markupid, model, container) {
      val (isOrdQtyTxtOneEnable, isOrdQtyTxtTwoEnable) = DateUtil.isSameDay(mainPage.selFLEnty.ordDay, DateUtil.getDate(dtFormat.format(DateUtil.getCurrentDate()))) match {
        case false => (sqae.delDay1 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot), sqae.delDay2 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot))
        case true  => (sqae.isArtEligible4Ord1 && sqae.delDay1 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot), sqae.isArtEligible4Ord2 && sqae.delDay2 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot))
      }
      if (markupid.equals("multiorderQty2") && !mainPage.blnHistoryOrdDate) MSCompSettings(() => (sqae.flowType.equalsIgnoreCase("STAS") && mainPage.storeMultiSplit) && !sqae.isMMSStoreImport, () => { isOrdQtyTxtOneEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._2 && (!sqae.isFromNightRunNot)})
      else if (markupid.equals("multiorderQty3") && !mainPage.blnHistoryOrdDate) MSCompSettings(() => (sqae.flowType.equalsIgnoreCase("STAS") && mainPage.storeMultiSplit)&& !sqae.isMMSStoreImport, () => { isOrdQtyTxtOneEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._3 && (!sqae.isFromNightRunNot)})
      else if (markupid.equals("multiorderQty4") && !mainPage.blnHistoryOrdDate) MSCompSettings(() => (sqae.flowType.equalsIgnoreCase("STAS") && mainPage.storeMultiSplit)&& !sqae.isMMSStoreImport, () => { isOrdQtyTxtOneEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._4} && (!sqae.isFromNightRunNot))
      else if (markupid.equals("multiorderQty22") && !mainPage.blnHistoryOrdDate) MSCompSettings(() => (sqae.flowType.equalsIgnoreCase("STAS") && mainPage.storeMultiSplit)&& !sqae.isMMSStoreImport, () => { isOrdQtyTxtTwoEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._2 && (!sqae.isFromNightRunNot)})
      else if (markupid.equals("multiorderQty23") && !mainPage.blnHistoryOrdDate) MSCompSettings(() => (sqae.flowType.equalsIgnoreCase("STAS") && mainPage.storeMultiSplit)&& !sqae.isMMSStoreImport, () => { isOrdQtyTxtTwoEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._3 && (!sqae.isFromNightRunNot)})
      else if (markupid.equals("multiorderQty24") && !mainPage.blnHistoryOrdDate) MSCompSettings(() => (sqae.flowType.equalsIgnoreCase("STAS") && mainPage.storeMultiSplit)&& !sqae.isMMSStoreImport, () => { isOrdQtyTxtTwoEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._4 && (!sqae.isFromNightRunNot)})
      else if (markupid.equals("comments")) {
        if (!mainPage.blnCutOffTime1 && !mainPage.blnRlease1Status) {
          MSCompSettings(() => linkMap.get("commentsLnk").get.isVisible, () => { mainPage.sqUserRole == UserRole.FULLACCESS; sqae.isCommentEnable })
        } else if (!mainPage.blnCutOffTime2 && !mainPage.blnRlease2Status && sqae.delDay2 != null) {
          MSCompSettings(() => linkMap.get("commentsLnk").get.isVisible, () => { mainPage.sqUserRole == UserRole.FULLACCESS; sqae.isCommentEnable })
        } else { MSCompSettings(() => linkMap.get("commentsLnk").get.isVisible, () => false) }
      } 
    /*UFM-678 MCC DE UFM|SQS order split shown for order day in the past*/
	  else MSCompSettings(() => (sqae.flowType.equalsIgnoreCase("STAS") && mainPage.storeMultiSplit) && !sqae.isMMSStoreImport, () => false)

    }
    val qty1Enabled = !mainPage.blnCutOffTime1 && !mainPage.blnHistoryOrdDate && sqae.delDay1 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot)
    val qty2Enabled = !mainPage.blnCutOffTime2 && !mainPage.blnHistoryOrdDate && sqae.delDay2 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot)
    
    val (isOrdQtyOneEnable, isOrdQtyTwoEnable) = DateUtil.isSameDay(mainPage.selFLEnty.ordDay, DateUtil.getDate(dtFormat.format(DateUtil.getCurrentDate()))) match {
        case false => (sqae.delDay1 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot), sqae.delDay2 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot))
        case true  => (sqae.isArtEligible4Ord1 && sqae.delDay1 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot), sqae.isArtEligible4Ord2 && sqae.delDay2 != null && mainPage.sqUserRole == UserRole.FULLACCESS && (!sqae.isFromNightRunNot))
      }
    
    var isMultiorderQty2Enable = isOrdQtyOneEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._2 && sqae.flowType.equalsIgnoreCase("STAS") && !sqae.isMMSStoreImport
    var isMultiorderQty3Enable = isOrdQtyOneEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._3 && sqae.flowType.equalsIgnoreCase("STAS") && !sqae.isMMSStoreImport
    var isMultiorderQty4Enable = isOrdQtyOneEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._4 && sqae.flowType.equalsIgnoreCase("STAS") && !sqae.isMMSStoreImport
    var isMultiorderQty22Enable = isOrdQtyTwoEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._2 && sqae.flowType.equalsIgnoreCase("STAS") && !sqae.isMMSStoreImport
    var isMultiorderQty23Enable = isOrdQtyTwoEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._3 && sqae.flowType.equalsIgnoreCase("STAS") && !sqae.isMMSStoreImport
    var isMultiorderQty24Enable = isOrdQtyTwoEnable && !sqae.getIBCArt && mainPage.storespliteDelDates._4 && sqae.flowType.equalsIgnoreCase("STAS") && !sqae.isMMSStoreImport
    /* Horizantal tabing, i.e. qty1 -> qty2 */
    /*QC39982 : Fix, genereate tabindex only for the editable order quantity fields in a page */
    if ((markupid.equals("multiorderQty2") && qty1Enabled && isMultiorderQty2Enable) || (markupid.equals("multiorderQty3") && qty1Enabled && isMultiorderQty3Enable) || (markupid.equals("multiorderQty4") && qty1Enabled && isMultiorderQty4Enable) || (markupid.equals("multiorderQty22") && qty2Enabled && isMultiorderQty22Enable) || (markupid.equals("multiorderQty23") && qty2Enabled && isMultiorderQty23Enable) || (markupid.equals("multiorderQty24") && qty2Enabled && isMultiorderQty24Enable)) {
      
      if (markupid.equals("multiorderQty2")) {
        var tabIndex = generateQtyTabIndex()
        sqae.tabIndex_=(tabIndex)
        textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      }
      if (markupid.equals("multiorderQty3")) {
        var tabIndex = generateQtyTabIndex()
        sqae.tabIndex_=(tabIndex)
       textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      }
      if (markupid.equals("multiorderQty4")) {
        var tabIndex = generateQtyTabIndex()
        sqae.tabIndex_=(tabIndex)
        textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      }
      if (markupid.equals("multiorderQty22")) {
        var tabIndex = generateQtyTabIndex()
        sqae.tabIndex_=(tabIndex)
        textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      }
      if (markupid.equals("multiorderQty23")) {
        var tabIndex = generateQtyTabIndex()
        sqae.tabIndex_=(tabIndex)
       textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      }
      if (markupid.equals("multiorderQty24")) {
        var tabIndex = generateQtyTabIndex()
        sqae.tabIndex_=(tabIndex)
        textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      }

    } else if (markupid.equals("comments"))
      textField.add(new AttributeModifier("tabindex", generateCommentTabIndex() + ""))

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        mainPage.removeMsg(target)
        mainPage.btnPanel.setSaveBtnClickStatus(false)

        /* If the quantity field is changed purposefully instead of
	    	   * doing in split modal dialogue, then the except the split1 
	    	   * all other will be assigned to zero 
	    	   */ 
        if (markupid.equals("multiorderQty2")) {
          if (sqae.ordStatus1.equals("NEW")) {
            sqae.setChangeType(StateChangeType.UPDATE)
          }
          sqae.isQty1Modified = true

          
	    	   /* implementing moq factor for the entered grQty */
	    	   
          if (sqae.dcFactor && sqae.multiordQty2 > 0) {
            val resultMoq = getRounded2MOQ(sqae.multiordQty2, sqae.dcmoq, sqae.dcFactor)
            sqae.multiordQty2_=(resultMoq)
            target.add(textField)
          } else {
            if (sqae.multiordQty2 > 0 && sqae.multiordQty2 <= sqae.dcmoq) {
              sqae.multiordQty2_=(sqae.dcmoq)
              target.add(textField)
            } else {
              if (sqae.getKgPiece == 1) {
                var qty1 = getOneDicimal(sqae.multiordQty2);
                sqae.multiordQty2_=(qty1)
              } else {
                var qty1 = getRounded2MOQ(sqae.multiordQty2, sqae.dcmoq, sqae.dcFactor)
                sqae.multiordQty2_=(qty1)
              }
              target.add(textField)
            }

          }

           //cut off time 1
          sqae.bestZeit_=(1)
          if (sqae.multiordQty2 >= 0) {
            sqae.splitEnty1.qty1_=(sqae.ordQty1)
            sqae.splitEnty1.qty2_=(sqae.multiordQty2)
            sqae.splitEnty1.qty3_=(sqae.multiordQty3)
            sqae.splitEnty1.qty4_=(sqae.multiordQty4)
            var commentsField = container.get("comments")
            if (commentsField != null) {
              target.add(commentsField)
            }

            // Enable the Save & Release1 buttons
            mainPage.btnPanel.setSaveBtnStatus(true, target)
            val dateFormat = DateUtil.dateFormat
            if (!mainPage.selFLEnty.ordDay.after(DateUtil.getDate(dateFormat.format(DateUtil.getCurrentDate()))))
              mainPage.btnPanel.setRelease1BtnStatus(true && mainPage.ReleaseButtonStatus, target)

          } else {
            sqae.ordQty1_=(0)
            sqae.splitEnty1.qty1_=(sqae.ordQty1)
            sqae.splitEnty1.qty2_=(sqae.multiordQty2)
            sqae.splitEnty1.qty3_=(sqae.multiordQty3)
            sqae.splitEnty1.qty4_=(sqae.multiordQty4)
            target.add(textField)
          }
          def checkBoxes1(sqae: StoreQtyArticleEntity): Boolean = {
            if (sqae.buyingBdlQty == 1)
              sqae.sqsBoxes != 0 && sqae.sqsBoxes < (sqae.ordQty1 / sqae.dcmoq).toInt
            else
              true
          }

          if (sqae.sqsSB != 0 && sqae.sqsSB < sqae.multiordQty2 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_maxDMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsSB.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();} ")
          else if (checkBoxes1(sqae) && sqae.sqsDMS != 0 && sqae.sqsDMS < sqae.multiordQty2 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();}")
          // else if(sqae.sqsDMS!=0&&sqae.sqsDMS<sqae.ordQty1)  target.appendJavaScript("if(!confirm( '"+mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString ))+"'  )){return $('input[tabindex=" + ((sqae.tabIndex )) + "]').select();}")

        } else if (markupid.equals("multiorderQty3")) {
          if (sqae.ordStatus1.equals("NEW")) {
            sqae.setChangeType(StateChangeType.UPDATE)
          }
          sqae.isQty1Modified = true

          
	    	   /* implementing moq factor for the entered grQty */
	    	   
          if (sqae.dcFactor && sqae.multiordQty3 > 0) {
            val resultMoq = getRounded2MOQ(sqae.multiordQty3, sqae.dcmoq, sqae.dcFactor)
            sqae.multiordQty3_=(resultMoq)
            target.add(textField)
          } else {
            if (sqae.multiordQty3 > 0 && sqae.multiordQty3 <= sqae.dcmoq) {
              sqae.multiordQty3_=(sqae.dcmoq)
              target.add(textField)
            } else {
              if (sqae.getKgPiece == 1) {
                var qty1 = getOneDicimal(sqae.multiordQty3);
                sqae.multiordQty3_=(qty1)
              } else {
                var qty1 = getRounded2MOQ(sqae.multiordQty3, sqae.dcmoq, sqae.dcFactor)
                sqae.multiordQty3_=(qty1)
              }
              target.add(textField)
            }

          }

           //cut off time 1
          sqae.bestZeit_=(1)
          if (sqae.multiordQty3 >= 0) {
            sqae.splitEnty1.qty1_=(sqae.ordQty1)
            sqae.splitEnty1.qty2_=(sqae.multiordQty2)
            sqae.splitEnty1.qty3_=(sqae.multiordQty3)
            sqae.splitEnty1.qty4_=(sqae.multiordQty4)
            var commentsField = container.get("comments")
            if (commentsField != null) {
              target.add(commentsField)
            }

            // Enable the Save & Release1 buttons
            mainPage.btnPanel.setSaveBtnStatus(true, target)
            val dateFormat = DateUtil.dateFormat
            if (!mainPage.selFLEnty.ordDay.after(DateUtil.getDate(dateFormat.format(DateUtil.getCurrentDate()))))
              mainPage.btnPanel.setRelease1BtnStatus(true && mainPage.ReleaseButtonStatus, target)

          } else {
            sqae.ordQty1_=(0)
            sqae.splitEnty1.qty1_=(sqae.ordQty1)
            sqae.splitEnty1.qty2_=(sqae.multiordQty2)
            sqae.splitEnty1.qty3_=(sqae.multiordQty3)
            sqae.splitEnty1.qty4_=(sqae.multiordQty4)
            target.add(textField)
          }
          def checkBoxes1(sqae: StoreQtyArticleEntity): Boolean = {
            if (sqae.buyingBdlQty == 1)
              sqae.sqsBoxes != 0 && sqae.sqsBoxes < (sqae.ordQty1 / sqae.dcmoq).toInt
            else
              true
          }

          if (sqae.sqsSB != 0 && sqae.sqsSB < sqae.multiordQty3 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_maxDMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsSB.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();} ")
          else if (checkBoxes1(sqae) && sqae.sqsDMS != 0 && sqae.sqsDMS < sqae.multiordQty3 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();}")
          // else if(sqae.sqsDMS!=0&&sqae.sqsDMS<sqae.ordQty1)  target.appendJavaScript("if(!confirm( '"+mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString ))+"'  )){return $('input[tabindex=" + ((sqae.tabIndex )) + "]').select();}")

        }else if (markupid.equals("multiorderQty4")) {
          if (sqae.ordStatus1.equals("NEW")) {
            sqae.setChangeType(StateChangeType.UPDATE)
          }
          sqae.isQty1Modified = true

          
	    	   /* implementing moq factor for the entered grQty */
	    	   
          if (sqae.dcFactor && sqae.multiordQty4 > 0) {
            val resultMoq = getRounded2MOQ(sqae.multiordQty4, sqae.dcmoq, sqae.dcFactor)
            sqae.multiordQty4_=(resultMoq)
            target.add(textField)
          } else {
            if (sqae.multiordQty4 > 0 && sqae.multiordQty4 <= sqae.dcmoq) {
              sqae.multiordQty4_=(sqae.dcmoq)
              target.add(textField)
            } else {
              if (sqae.getKgPiece == 1) {
                var qty1 = getOneDicimal(sqae.multiordQty4);
                sqae.multiordQty4_=(qty1)
              } else {
                var qty1 = getRounded2MOQ(sqae.multiordQty4, sqae.dcmoq, sqae.dcFactor)
                sqae.multiordQty4_=(qty1)
              }
              target.add(textField)
            }

          }

           //cut off time 1
          sqae.bestZeit_=(1)
          if (sqae.multiordQty4 >= 0) {
            sqae.splitEnty1.qty1_=(sqae.ordQty1)
            sqae.splitEnty1.qty2_=(sqae.multiordQty2)
            sqae.splitEnty1.qty3_=(sqae.multiordQty3)
            sqae.splitEnty1.qty4_=(sqae.multiordQty4)
            var commentsField = container.get("comments")
            if (commentsField != null) {
              target.add(commentsField)
            }

            // Enable the Save & Release1 buttons
            mainPage.btnPanel.setSaveBtnStatus(true, target)
            val dateFormat = DateUtil.dateFormat
            if (!mainPage.selFLEnty.ordDay.after(DateUtil.getDate(dateFormat.format(DateUtil.getCurrentDate()))))
              mainPage.btnPanel.setRelease1BtnStatus(true && mainPage.ReleaseButtonStatus, target)

          } else {
            sqae.ordQty1_=(0)
            sqae.splitEnty1.qty1_=(sqae.ordQty1)
            sqae.splitEnty1.qty2_=(sqae.multiordQty2)
            sqae.splitEnty1.qty3_=(sqae.multiordQty3)
            sqae.splitEnty1.qty4_=(sqae.multiordQty4)
            target.add(textField)
          }
          def checkBoxes1(sqae: StoreQtyArticleEntity): Boolean = {
            if (sqae.buyingBdlQty == 1)
              sqae.sqsBoxes != 0 && sqae.sqsBoxes < (sqae.multiordQty4 / sqae.dcmoq).toInt
            else
              true
          }

          if (sqae.sqsSB != 0 && sqae.sqsSB < sqae.multiordQty4 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_maxDMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsSB.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();} ")
          else if (checkBoxes1(sqae) && sqae.sqsDMS != 0 && sqae.sqsDMS < sqae.multiordQty4 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();}")
         // else if(sqae.sqsDMS!=0&&sqae.sqsDMS<sqae.ordQty1)  target.appendJavaScript("if(!confirm( '"+mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString ))+"'  )){return $('input[tabindex=" + ((sqae.tabIndex )) + "]').select();}")

        }else if (markupid.equals("multiorderQty22")) {
          if (sqae.ordStatus2.equals("NEW")) {
            sqae.setChangeType(StateChangeType.UPDATE)
          }
          sqae.isQty2Modified = true
          
	    	   /* implementing moq factor for the entered grQty */
	    	   
          if (sqae.dcFactor && sqae.multiordQty22 > 0) {
            val resultMoq = getRounded2MOQ(sqae.multiordQty22, sqae.dcmoq, sqae.dcFactor)
            sqae.multiordQty22_=(resultMoq)
            target.add(textField)
          } else {
            if (sqae.multiordQty22 > 0 && sqae.multiordQty22 <= sqae.dcmoq) {
              sqae.multiordQty22_=(sqae.dcmoq)
              target.add(textField)
            } else {
              if (sqae.getKgPiece == 1) {
                var qty1 = getOneDicimal(sqae.multiordQty22);
                sqae.multiordQty22_=(qty1)
              } else {
                var qty1 = getRounded2MOQ(sqae.multiordQty22, sqae.dcmoq, sqae.dcFactor)
                sqae.multiordQty22_=(qty1)
              }
              target.add(textField)
            }

          }

           //cut off time 2
          sqae.bestZeit_=(2)
          if (sqae.multiordQty22 >= 0) {
            sqae.splitEnty2.qty1_=(sqae.ordQty2)
            sqae.splitEnty2.qty2_=(sqae.multiordQty22)
            sqae.splitEnty2.qty3_=(sqae.multiordQty23)
            sqae.splitEnty2.qty4_=(sqae.multiordQty24)
            var commentsField = container.get("comments")
            if (commentsField != null) {
              target.add(commentsField)
            }

            // Enable the Save & Release1 buttons
            mainPage.btnPanel.setSaveBtnStatus(true, target)
            /* Enable Release2 Button */
          if ((mainPage.blnCutOffTime1 || mainPage.blnRlease1Status) && !mainPage.blnCutOffTime2)
            mainPage.btnPanel.setRelease2BtnStatus(true, target)


          } else {
            sqae.ordQty1_=(0)
            sqae.splitEnty2.qty1_=(sqae.ordQty2)
            sqae.splitEnty2.qty2_=(sqae.multiordQty22)
            sqae.splitEnty2.qty3_=(sqae.multiordQty23)
            sqae.splitEnty2.qty4_=(sqae.multiordQty24)
            target.add(textField)
          }
          def checkBoxes1(sqae: StoreQtyArticleEntity): Boolean = {
            if (sqae.buyingBdlQty == 1)
              sqae.sqsBoxes != 0 && sqae.sqsBoxes < (sqae.ordQty1 / sqae.dcmoq).toInt
            else
              true
          }

          if (sqae.sqsSB != 0 && sqae.sqsSB < sqae.multiordQty22 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_maxDMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsSB.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();} ")
          else if (checkBoxes1(sqae) && sqae.sqsDMS != 0 && sqae.sqsDMS < sqae.multiordQty22 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();}")
          // else if(sqae.sqsDMS!=0&&sqae.sqsDMS<sqae.ordQty1)  target.appendJavaScript("if(!confirm( '"+mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString ))+"'  )){return $('input[tabindex=" + ((sqae.tabIndex )) + "]').select();}")

        }else if (markupid.equals("multiorderQty23")) {
          if (sqae.ordStatus2.equals("NEW")) {
            sqae.setChangeType(StateChangeType.UPDATE)
          }
          sqae.isQty2Modified = true
                   
	    	   /* implementing moq factor for the entered grQty */
	    	   
          if (sqae.dcFactor && sqae.multiordQty23 > 0) {
            val resultMoq = getRounded2MOQ(sqae.multiordQty23, sqae.dcmoq, sqae.dcFactor)
            sqae.multiordQty23_=(resultMoq)
            target.add(textField)
          } else {
            if (sqae.multiordQty23 > 0 && sqae.multiordQty23 <= sqae.dcmoq) {
              sqae.multiordQty23_=(sqae.dcmoq)
              target.add(textField)
            } else {
              if (sqae.getKgPiece == 1) {
                var qty1 = getOneDicimal(sqae.multiordQty23);
                sqae.multiordQty23_=(qty1)
              } else {
                var qty1 = getRounded2MOQ(sqae.multiordQty23, sqae.dcmoq, sqae.dcFactor)
                sqae.multiordQty23_=(qty1)
              }
              target.add(textField)
            }

          }

           //cut off time 1
          sqae.bestZeit_=(2)
          if (sqae.multiordQty23 >= 0) {
            sqae.splitEnty2.qty1_=(sqae.ordQty2)
            sqae.splitEnty2.qty2_=(sqae.multiordQty22)
            sqae.splitEnty2.qty3_=(sqae.multiordQty23)
            sqae.splitEnty2.qty4_=(sqae.multiordQty24)
            var commentsField = container.get("comments")
            if (commentsField != null) {
              target.add(commentsField)
            }

            // Enable the Save & Release1 buttons
            mainPage.btnPanel.setSaveBtnStatus(true, target)
            /* Enable Release2 Button */
          if ((mainPage.blnCutOffTime1 || mainPage.blnRlease1Status) && !mainPage.blnCutOffTime2)
            mainPage.btnPanel.setRelease2BtnStatus(true, target)

            /*val dateFormat = DateUtil.dateFormat
            if (!mainPage.selFLEnty.ordDay.after(DateUtil.getDate(dateFormat.format(DateUtil.getCurrentDate()))))
              mainPage.btnPanel.setRelease1BtnStatus(true, target)*/

          } else {
            sqae.ordQty1_=(0)
            sqae.splitEnty2.qty1_=(sqae.ordQty2)
            sqae.splitEnty2.qty2_=(sqae.multiordQty22)
            sqae.splitEnty2.qty3_=(sqae.multiordQty23)
            sqae.splitEnty2.qty4_=(sqae.multiordQty24)
            target.add(textField)
          }
          def checkBoxes1(sqae: StoreQtyArticleEntity): Boolean = {
            if (sqae.buyingBdlQty == 1)
              sqae.sqsBoxes != 0 && sqae.sqsBoxes < (sqae.multiordQty23 / sqae.dcmoq).toInt
            else
              true
          }

          if (sqae.sqsSB != 0 && sqae.sqsSB < sqae.multiordQty23 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_maxDMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsSB.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();} ")
          else if (checkBoxes1(sqae) && sqae.sqsDMS != 0 && sqae.sqsDMS < sqae.multiordQty23 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();}")
          // else if(sqae.sqsDMS!=0&&sqae.sqsDMS<sqae.ordQty1)  target.appendJavaScript("if(!confirm( '"+mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString ))+"'  )){return $('input[tabindex=" + ((sqae.tabIndex )) + "]').select();}")

        }else if (markupid.equals("multiorderQty24")) {
          if (sqae.ordStatus2.equals("NEW")) {
            sqae.setChangeType(StateChangeType.UPDATE)
          }
          sqae.isQty2Modified = true

          
	    	   /* implementing moq factor for the entered grQty */
	    	   
          if (sqae.dcFactor && sqae.multiordQty24 > 0) {
            val resultMoq = getRounded2MOQ(sqae.multiordQty24, sqae.dcmoq, sqae.dcFactor)
            sqae.multiordQty24_=(resultMoq)
            target.add(textField)
          } else {
            if (sqae.multiordQty24 > 0 && sqae.multiordQty24 <= sqae.dcmoq) {
              sqae.multiordQty24_=(sqae.dcmoq)
              target.add(textField)
            } else {
              if (sqae.getKgPiece == 1) {
                var qty1 = getOneDicimal(sqae.multiordQty24);
                sqae.multiordQty24_=(qty1)
              } else {
                var qty1 = getRounded2MOQ(sqae.multiordQty24, sqae.dcmoq, sqae.dcFactor)
                sqae.multiordQty24_=(qty1)
              }
              target.add(textField)
            }

          }

           //cut off time 2
          sqae.bestZeit_=(2)
          if (sqae.multiordQty24 >= 0) {
            sqae.splitEnty2.qty1_=(sqae.ordQty2)
            sqae.splitEnty2.qty2_=(sqae.multiordQty22)
            sqae.splitEnty2.qty3_=(sqae.multiordQty23)
            sqae.splitEnty2.qty4_=(sqae.multiordQty24)
            var commentsField = container.get("comments")
            if (commentsField != null) {
              target.add(commentsField)
            }

            // Enable the Save & Release1 buttons
            mainPage.btnPanel.setSaveBtnStatus(true, target)
            /* Enable Release2 Button */
          if ((mainPage.blnCutOffTime1 || mainPage.blnRlease1Status) && !mainPage.blnCutOffTime2)
            mainPage.btnPanel.setRelease2BtnStatus(true, target)


          } else {
            sqae.ordQty1_=(0)
            sqae.splitEnty2.qty1_=(sqae.ordQty2)
            sqae.splitEnty2.qty2_=(sqae.multiordQty22)
            sqae.splitEnty2.qty3_=(sqae.multiordQty23)
            sqae.splitEnty2.qty4_=(sqae.multiordQty24)
            target.add(textField)
          }
         def checkBoxes1(sqae: StoreQtyArticleEntity): Boolean = {
            if (sqae.buyingBdlQty == 1)
              sqae.sqsBoxes != 0 && sqae.sqsBoxes < (sqae.multiordQty24 / sqae.dcmoq).toInt
            else
              true
          }

          if (sqae.sqsSB != 0 && sqae.sqsSB < sqae.multiordQty24 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_maxDMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsSB.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();} ")
          else if (checkBoxes1(sqae) && sqae.sqsDMS != 0 && sqae.sqsDMS < sqae.multiordQty24 * sqae.buyingBdlQty) target.appendJavaScript("if(!confirm( '" + mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString)) + "'  )){return $('input[tabindex=" + ((sqae.tabIndex)) + "]').select();}")
          // else if(sqae.sqsDMS!=0&&sqae.sqsDMS<sqae.ordQty1)  target.appendJavaScript("if(!confirm( '"+mainPage.getKeyValue("orderQuantity_deviation_DMS", scala.collection.mutable.HashMap("quantity" -> sqae.sqsDMS.toString ))+"'  )){return $('input[tabindex=" + ((sqae.tabIndex )) + "]').select();}")

        }else if (markupid.equals("comments")) {

           /* Enable the Save button*/
          mainPage.btnPanel.setSaveBtnStatus(true, target)
          if (sqae.ordStatus1.equals("NEW")) {
            sqae.setChangeType(StateChangeType.UPDATE)
          }
        }
      }
    })
    textField.add(
      new AjaxEventBehavior("onfocus") {
        def onEvent(target: AjaxRequestTarget) {
          selArtRow = item.getIndex() + 1
          if (RootApp.isUFOAttributesReq) loadStoreAditionalInfoPanel(sqae, target)
        }
      })
     /*UFM-715*/
      val javaScript =
         "var lastId=$('input:text:visible:enabled:last').attr('id');"+
         "var currentId=$(document.activeElement).attr('id');"+
         "var compareResult=lastId.localeCompare(currentId);"+
         "if(event.keyCode == 9 && compareResult==0){ " +
          abstCalbackUrlNexPag.getCallbackScript() +
          "}"
      /* As part of QC39982: Fix, extra condition added for properly navigating to nextpage*/
      //if (sqae.tabIndex == maxTextFiledsPerpage) 
        textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))

    

    //QC41922: Row selection and highlighting on Tabbing through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected'); $(this).select(); }"
    textField.add(new AttributeModifier("onfocus", VarModel(js+loadtable)))

    textField
  } // end of createTextField    

  /**
   * Respond on button panel ArtDC view refresh button
   * To refresh/sync the data with DB, unsaved changes are lost
   */
  def doRefresh(target: AjaxRequestTarget, artList: List[StoreQtyArticleEntity], isFromRefreshBtn: Boolean = false, isFromArtSearch: Boolean = false) {
    log.debug("Start art dc refresh")
    try{
    setNumberofTextBoxesInfo(artList)
    if (!isFromArtSearch) artListSorting(artList)
    doInitialize
    _masterList.clear
    _masterList.++=(artList)
if(!isFromArtSearch){
    /*To Filter the IBC articles and sort them on to top of the screen: UFM-449*/
    val listOfIBC = _masterList.filter(ele => ele.getIBCArt)
    
    val listNonIBC = _masterList diff listOfIBC
    val filteredListNonIBC = listNonIBC.sortWith((a1, a2) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp,mainPage.comsOrdNUm) == 0) if (a1.avg.compareTo(a2.avg) < 0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp, a2.merchGrp, mainPage.comsOrdNUm) < 0) true
            else false)
      
     val finalList = listOfIBC ++ filteredListNonIBC
   
    _masterList.clear
    _masterList.++=(finalList)
}

    (_masterList.size > 0) match {

      case true => {
        (isFromRefreshBtn) match {
          case true => {
            // target.appendJavaScript("$('input[tabindex=1]').select();")
            /* Defect ID : 43430 : Fixed. The above line of code is commented and re-written as below to have consistency*/
            target.appendJavaScript("$('input:text:visible:enabled:first').select();")
          }
          case false => {
            if (isFromArtSearch) {
              artListPager.getPageable().setCurrentPage(0)
              target.appendJavaScript("$('input:text:visible:enabled:first').select();")
            } else
              target.appendJavaScript("$('#pageList > tbody:nth-of-type(" + selArtRow + ") > tr').click();")
          }
        }
        if (RootApp.isUFOAttributesReq) loadStoreAditionalInfoPanel(selectedArticle, target)
      }
      case _ => {
        log.info("No Data to display from _masterList ...")
      }
    }
    //target.appendJavaScript("document.getElementsByName('first')[0].click();$('input.[tabIndex=1]').select();")
    target.add(mainwmc)
  }
    catch {
      case e: Exception => {
        log.error(" Refresh() operation failed ", e)
        mainPage.showErrorMsg("Refresh Operation Aborted " + e, target)

      }
    }
  } // end of doRefresh

  /** Adding the article list pager */
  var artListPager = new MSPreOrderPageNavigatorWithSizeControl("pager", artListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
      /*  When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time. */
      mainPage.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
      c.setVisible(s)
    },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      maxTextFiledsPerpage=0
      doInitialize
      target add mainwmc
      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      //target.appendJavaScript("$('input[tabindex=1]').select();")
      /* Defect ID : 43430 : Fixed. The above line of code is commented and re-written as below */
      target.appendJavaScript("$('input:text:visible:enabled:first').select();"+loadtable)

    } // end of onAjaxEvent 
  }
  mainwmc.add(artListPager)
  artListPager.getPageable().setCurrentPage(setArtPage)

  /** To set page number based on selected article row */
  def setArtPage(): Int = {
    if (selectedArticle == null && _masterList.size > 0) selectedArticle = _masterList.head
    val index = _masterList.indexOf(selectedArticle) + 1
    currArtListPage = index > pageSize match {
      case true  => if (index % pageSize == 0) (index / pageSize) - 1 else (index / pageSize)
      case false => 0
    }
    currArtListPage
  }

  /**
   * For any initialization operations.
   */
  def doInitialize = {
    qtytabIndex = 0
    maxTextFiledsPerpage =0
    commnetTabIndex = (_masterList.size * 2) + 2
    (_masterList.size > 0) match {
      case true => selectedArticle = _masterList.head
      case _    => /* Nothing to do */
    }
  } // end of doInitialize

  /**
   * To know whether any article is added or updated in the list
   */
  def isArtListChanged(): Boolean = {
    true
    //  _masterList.filter(artEnty => artEnty.getChangeType == StateChangeType.ADD || artEnty.isArtleUpdated()).size > 0
  }

  /**
   * Promtion modal window
   */
  def showPromotionModal(target: AjaxRequestTarget, modal: ModalWindow, sqae: StoreQtyArticleEntity) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val modalpanel = new StoreQtyPromotionPanel(modal, modal.getContentId, sqae, mainPage.selFLEnty.storeHierLfd.toInt)
    modal.setContent(modalpanel)
    modal.setTitle("Promotion Details")
    modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {}
    })
    modal.setAutoSize(true)
    modal.show(target)
  } // end of showPromotionModal

  /**
   * Show Split modal window
   */
  def showSplitModal(target: AjaxRequestTarget, modal: MSModalWindow, sqae: StoreQtyArticleEntity, split: Int) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val splitModalpanel = new StoreQtySplitPanel(splitModal, splitModal.getContentId, mainPage, sqae, split)
    splitModal.setContent(splitModalpanel)
    splitModal.setTitle("Split Details")
    splitModal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {}
    })
    splitModal.setAutoSize(true)
    splitModal.show(target)
  } // end of showSplitModal

  /**
   *  Refresh main webmarkup container
   */
  def refreshMainWMC(target: AjaxRequestTarget) {
    target.add(mainwmc)
  }
  /**
   *  Rounding MOQ
   */
  def getRounded2MOQ(dist: Float, moq: Float, moqFlag: Boolean) = {
    var tDist = dist
    if (moqFlag) {
      val rem = getOneDicimal(dist % moq)
      if (rem != 0) tDist = tDist - rem + moq
    } else {
      val rem = getOneDicimal(dist % 1f)
      if (rem != 0) tDist = tDist - rem + 1f
    }
    tDist
  } // end of getRounded2MOQ

  /**
   * Get Decimal function
   */
  def getOneDicimal(value: Float) = {
    import scala.math._
    round(value * 10000).toFloat / 10000
  } // end of getOneDicimal   

  /**
   * Generate Tab Index sequences
   */
  def generateCommentTabIndex(): Int = {
    commnetTabIndex = commnetTabIndex + 1
    commnetTabIndex
  } // end generateCommentTabIndex

  /**
   * Generate Tab Index sequences
   */
  def generateQtyTabIndex(): Int = {
    qtytabIndex = qtytabIndex + 1
    qtytabIndex
  } // end of generateTabIndex

  /**
   * To set the black color font.
   */
  def getBlackAttModifier(): AttributeModifier = {
    var style = "color:black;"
    return new AttributeModifier("style", new Model[String](style))
  } // end of getBlackAttModifier

  /**
   * To set the red color font.
   */
  def getRedAttModifier(): AttributeModifier = {
    var style = "color:red;"
    return new AttributeModifier("style", new Model[String](style))
  } // end of getRedAttModifier

  def loadStoreAditionalInfoPanel(artEntity: StoreQtyArticleEntity, target: AjaxRequestTarget) {
    mainPage.ArtDetailsPanel.setData(artEntity)
    target.add(mainPage.ArtDetailsPanel.artInfowmc)
    target.add(mainPage.ArtDetailsPanel.artwmc)
    target.add(mainPage.ArtDetailsPanel.orderwmc)
    target.add(mainPage.ArtDetailsPanel.movehistorywmc)
    target.add(mainPage.ArtDetailsPanel.promowmc)
    target.add(mainPage.ArtDetailsPanel.orderInfowmc)
  }
  
  def setNumberofTextBoxesInfo(masterList:List[StoreQtyArticleEntity]){  
  
    masterList.foreach(ele =>{
    val (isOrdQtyTxtOneEnable, isOrdQtyTxtTwoEnable) = DateUtil.isSameDay(mainPage.selFLEnty.ordDay, DateUtil.getDate(dtFormat.format(DateUtil.getCurrentDate()))) match {
        case false => (ele.delDay1 != null && mainPage.storespliteDelDates._1 && mainPage.sqUserRole == UserRole.FULLACCESS, ele.delDay2 != null && mainPage.storespliteDelDates._1 && mainPage.sqUserRole == UserRole.FULLACCESS)
        case true  => (ele.isArtEligible4Ord1 && ele.delDay1 != null && mainPage.storespliteDelDates._1 && mainPage.sqUserRole == UserRole.FULLACCESS, ele.isArtEligible4Ord2 && ele.delDay2 != null && mainPage.storespliteDelDates._1 && mainPage.sqUserRole == UserRole.FULLACCESS)
      }
    val qty1=  isOrdQtyTxtOneEnable && !ele.getIBCArt && !mainPage.blnHistoryOrdDate && !ele.isFromNightRunNot
     val qty2=  isOrdQtyTxtTwoEnable && !ele.getIBCArt && !mainPage.blnHistoryOrdDate && !ele.isFromNightRunNot
    if(ele.isMMSStoreImport) ele.tourList += (qty1,false,false,false,qty2,false,false,false) 
      
    else
    {
    var isMultiorderQty2Enable = isOrdQtyTxtOneEnable && !ele.getIBCArt && mainPage.storespliteDelDates._2 && ele.flowType.equalsIgnoreCase("STAS") && !ele.isFromNightRunNot
    var isMultiorderQty3Enable = isOrdQtyTxtOneEnable && !ele.getIBCArt && mainPage.storespliteDelDates._3 && ele.flowType.equalsIgnoreCase("STAS") && !ele.isFromNightRunNot
    var isMultiorderQty4Enable = isOrdQtyTxtOneEnable && !ele.getIBCArt && mainPage.storespliteDelDates._4 && ele.flowType.equalsIgnoreCase("STAS") && !ele.isFromNightRunNot
    var isMultiorderQty22Enable = isOrdQtyTxtTwoEnable && !ele.getIBCArt && mainPage.storespliteDelDates._2 && ele.flowType.equalsIgnoreCase("STAS") && !ele.isFromNightRunNot
    var isMultiorderQty23Enable = isOrdQtyTxtTwoEnable && !ele.getIBCArt && mainPage.storespliteDelDates._3 && ele.flowType.equalsIgnoreCase("STAS") && !ele.isFromNightRunNot
    var isMultiorderQty24Enable = isOrdQtyTxtTwoEnable && !ele.getIBCArt && mainPage.storespliteDelDates._4 && ele.flowType.equalsIgnoreCase("STAS") && !ele.isFromNightRunNot
      ele.tourList += (qty1,qty2,isMultiorderQty2Enable,isMultiorderQty3Enable,isMultiorderQty4Enable,isMultiorderQty22Enable,isMultiorderQty23Enable,isMultiorderQty24Enable)
    }
  })
  }

}// end of class.