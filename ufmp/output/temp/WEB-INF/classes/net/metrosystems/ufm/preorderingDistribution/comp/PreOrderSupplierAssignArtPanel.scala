package net.metrosystems.ufm.preorderingDistribution.comp

import org.apache.wicket.model.IModel
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.repeater.Item
import scala.collection.JavaConversions._
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.label.MSLabel
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.markup.html.list.ListView
import net.metrosystems.ufm.multisupplierassign.entity.MultiSupplierEntity
import org.apache.wicket.markup.html.list.ListItem
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.{ AbstractDefaultAjaxBehavior, AjaxRequestTarget }
import net.metrosystems.base.web.component.image.TrafficLight
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import org.apache.wicket.model.Model
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.textfield.MSNumberTextField
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderArticleInfo
import net.metrosystems.ufm.preorderingDistribution.PreOrderingDistScreen
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderDelDatePeriodInfo
import org.apache.wicket.markup.repeater.RepeatingView
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderStoreInfo
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderStoreInfo
import java.util.Date
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderSupplierInfo
import net.metrosystems.base.web.behavior.PreOrderTableClickSelectionBehavior
import net.metrosystems.base.web.behavior.PreOrderTableHighlightBehavior
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderArtSuppDCEntity
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderDelDatePeriodInfo
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import java.sql.SQLException
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderStoreCapturingEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.MSPreOrderPageNavigatorWithSizeControl
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderDefinitionEntity

class PreOrderSupplierAssignArtPanel(id: String, var masterList: ListBuffer[PreOrderArticleInfo], definitionEnty: PreOrderDefinitionEntity, var mainPage: PreOrderingDistScreen) extends Panel(id) {
  val _masterList: ListBuffer[PreOrderArticleInfo] = new ListBuffer()

  var maxTextFiledsPerpage = 0
  _masterList.++=:(masterList)
//  _masterList.toList
  var pageSize = 20
  var tabIndex = 1
  var index = 1
 var lengthoforderabledays=0
 var lengthofcheckedorderabledays=0
 var lengthofcheckedorderabledayswithzero=0
 val loadtable = "$(document).ready(function(){highletTable();normalizeTable();});"
  var listOfDateNames = List[String]()
  listOfDateNames = listOfDateNames.+:(RootAppConstants.PREORDER_Del_DAY_DC)
  listOfDateNames = listOfDateNames.+:(RootAppConstants.PREORDER_DEL_DAY_STORE)
  listOfDateNames = listOfDateNames.+:(RootAppConstants.PREORDER_SALES_DAY)

  
  /** To get the max supplier list Count for text field generation*/
  // var maxSupplistSuppAssignEnty=ListBuffer[PreOrderInfoEntity]()

  val saArtListForm = new Form("preOrderSuppAsssignArtListForm")
  this add (saArtListForm)
  saArtListForm.setOutputMarkupId(true)

  var selectedArticle: PreOrderArticleInfo = null
  var doCallNextButton = false
  /* To capture the page number of Article list data view pager */
  var currArtListPage = 1
  var selArtRow = 1
  var selectedRow: PreOrderArticleInfo = null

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
  
   val defWmc = new WebMarkupContainer("defwmc")
  defWmc.setOutputMarkupId(true)
  saArtListForm.add(defWmc)
  
  /**Definition Panel*/
  val defList = ListBuffer[PreOrderDefinitionEntity]()
  defList.++=(ListBuffer(definitionEnty))

  val defLdv = new ListDataProvider[PreOrderDefinitionEntity](defList)
  
   val defDataView = new DataView[PreOrderDefinitionEntity]("defList", defLdv) {
    val serialVersionUID = 1L
    @Override
    def populateItem(item: Item[PreOrderDefinitionEntity]) {
      val rowWmc = new RowWMC("defwmc2", item)
      rowWmc.setOutputMarkupId(true)

      val definitionEnty = item.getModelObject()

      rowWmc add (MSLabel("salesPeriodFrom", VarModel(getDateFormat(definitionEnty.salesPeriodFrom))))

      rowWmc add (MSLabel("salesPeriodTo", VarModel(getDateFormat(definitionEnty.salesPeriodTo))))

      rowWmc add (MSLabel("number", VarModel(definitionEnty.currentWeek)))

      rowWmc add (MSLabel("capturePeriodFrom", VarModel(getDateFormat(definitionEnty.capturePeriodFrom))))

      rowWmc add (MSLabel("capturePeriodTo", VarModel(getDateFormat(definitionEnty.capturePeriodTo))))

      rowWmc add (MSLabel("cot", VarModel(definitionEnty.cot)))

      rowWmc add (MSLabel("description", VarModel(definitionEnty.description)))

      rowWmc add (MSLabel("id", VarModel(definitionEnty.periodId)))

      rowWmc add (MSLabel("store", VarModel(definitionEnty.getStatus)))
      
      rowWmc add (MSLabel("comment", VarModel(mainPage.getStatusComment(definitionEnty))))
      item add rowWmc
    }
  }
  
  def getDateFormat(date: Date): String = date match {
    case null => ""
    case _    =>  val sdf = new java.text.SimpleDateFormat("dd.MM.yyyy")
                  sdf.format(date)
  }

  defWmc.add(defDataView)
  defWmc.add(new TableHighlightBehavior("#pageList"))
  

  val mainwmc = new WebMarkupContainer("mainwmc")

  saArtListForm.add(mainwmc)
  mainwmc.setOutputMarkupId(true)

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]()
 var isAllSelected = false

 /*code for enabling desabling checkboxes*/
 def allcheckedOrderabledates=  _masterList.map(ele1 => (lengthofcheckedorderabledays=lengthofcheckedorderabledays+ele1.deldateList.filter{ ele => (!ele.isExported && ele.isorderable == true && ele.exportCheckdelDateLevel==true) }.length))
 def allcheckedOrderabledateswithzeroqty=  _masterList.map(ele1 => (lengthofcheckedorderabledayswithzero=lengthofcheckedorderabledayswithzero+ele1.deldateList.filter{ ele => (!ele.isExported && ele.isorderable == true && (ele.exportCheckdelDateLevel==true && ele.gettotalQty>0)) }.length))
def allOrderabledates=  _masterList.map(ele1 => (lengthoforderabledays+=ele1.deldateList.filter{ ele => (ele.isorderable == true && !ele.isExported) }.length))
var enableforAll=mainPage.isAtrtOrderable
/*UFM-623*/
def alldeldaysExported=_masterList.filter { art => (art.deldateList.filter { deldays => (deldays.isExported) }.length==0) }.length
  if (alldeldaysExported == 0) {
    isAllSelected = true
    enableforAll = false
  } else {
    isAllSelected = false
  }
  val headCheckBox = MSAjaxCheckBox("headCheckBox", VarModel(isAllSelected, (isAll: Boolean) =>
    {
      isAllSelected_=(isAll);
      _masterList.foreach(art => {
        art.stateChange = isAllSelected
        art.exportCheck = isAllSelected
        art.deldateList.map { delday =>
          {
            delday.stateChange = isAllSelected
            delday.setExportCheckdelDateLevel_=(isAllSelected)
          }
        }
        art.deldateList.foreach { deldayList => deldayList.storesInfoList.map { store => store.stateChange = isAllSelected } }
      })
    }), (target: AjaxRequestTarget) => { log.debug("headcheck" + isAllSelected); checkBoxEnableButtonPln(target); target add mainwmc }, mainwmc)(MSCompSettings(() => true, () => (enableforAll)))
  def checkBoxEnableButtonPln(target: AjaxRequestTarget) = {
    lengthoforderabledays = 0
    lengthofcheckedorderabledays = 0
    lengthofcheckedorderabledayswithzero = 0
    allOrderabledates
    allcheckedOrderabledateswithzeroqty
    allcheckedOrderabledates
    if (allcheckedOrderabledates.equals(0))
      mainPage.buttonPanel.setSendOrderBtnStatus(false, target)
    else
      mainPage.buttonPanel.setSendOrderBtnStatus(true, target)
    target.appendJavaScript(loadtable)
  }
  
  mainwmc add createIndicatingAjaxLink("artNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bundleNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("subsystemNumberLink", linkMap)
  mainwmc add createIndicatingAjaxLink("moqLink", linkMap)
  mainwmc add createIndicatingAjaxLink("articleDescriptionLink", linkMap)
  mainwmc add createIndicatingAjaxLink("bucLink", linkMap)
  mainwmc add createIndicatingAjaxLink("splPriceLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("buyingPriceLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("commentsLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("targetQtyLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("preferSuppLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("returnsLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("flowTypeLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /*The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /*A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /*  Clear the master list */
        masterList.clear(); masterList.++=(_masterList.toList);
        _masterList.clear();

        var sortingAlg = this.getId() match {

          case ("artNoLnk") if ascendingSort => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.artNo < a2.artNo) true else false
          case ("artNoLnk") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.artNo > a2.artNo) true else false

          case ("varnoLnk") if ascendingSort => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.varNo < a2.varNo) true else false
          case ("varnoLnk") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.varNo > a2.varNo) true else false

          case ("bundleNoLnk") if ascendingSort => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.gebi < a2.gebi) true else false
          case ("bundleNoLnk") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.gebi > a2.gebi) true else false
          
          case ("subsystemNumberLink") if ascendingSort => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.subSysNr < a2.subSysNr) true else false
          case ("subsystemNumberLink") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.subSysNr > a2.subSysNr) true else false
          
          case ("moqLink") if ascendingSort => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.moq < a2.moq) true else false
          case ("moqLink") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.moq > a2.moq) true else false

          case ("articleDescriptionLink") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => {
            if (a1.artDesc == null) false else if (a2.artDesc == null) true else if (a1.artDesc > a2.artDesc) true else false
          }
          
          case ("bucLink") if ascendingSort => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.buc < a2.buc) true else false
          case ("bucLink") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.buc > a2.buc) true else false
                    
          case ("splPriceLnk") if ascendingSort => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.splPrice < a2.splPrice) true else false
          case ("splPriceLnk") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.splPrice > a2.splPrice) true else false

          case ("buyingPriceLnk") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => true

          case ("supNoLnk") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => true

          case ("commentsLnk") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => true

          case ("returnsLnk") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => true
          
          case ("targetQtyLnk") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => true
          
          case ("preferSuppLnk") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => true
          
          case ("flowTypeLnk") if ascendingSort => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.flowType < a2.flowType) true else false
          case ("flowTypeLnk") => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => if (a1.flowType > a2.flowType) true else false


          case _ => (a1: PreOrderArticleInfo, a2: PreOrderArticleInfo) => true
        } //end of match

        /*  switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort

        /* now add/replace the data view anew and by doing this the newly created sorted list will be taken. */

        _masterList.appendAll(masterList.sortWith(sortingAlg))
        mainwmc.addOrReplace(artListDataView)

        /*tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        //target.appendJavaScript("$('input[tabindex=1]').select();")
        target.appendJavaScript(loadtable+"$('input:text:visible:enabled:first').select();")

      } //end of onClick
    } //end of MSIndicatingAjaxLink

    //to set user preferred column in panel 
    mainPage.rootSession.setUserPreferedColInPanel(msiAjaxLink, id, this)

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink
 /* To create the article list data view */
  var ldv = new ListDataProvider[PreOrderArticleInfo](_masterList)

  var artListDataView = new DataView[PreOrderArticleInfo]("artList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[PreOrderArticleInfo]) {
      // Reassign the page size, if user changes the page size 
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } // end of page size change check.

      /* To capture the selected row/object */
      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          selectedArticle = item.getModelObject()
          selArtRow = item.getIndex() + 1

        }
      })
      val artwmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedArticle)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })

      artwmc.setOutputMarkupId(true)
      item add artwmc

      //** Redistributed percentage record will be displayed in red color*/  
      val suppArtEnty = item.getModelObject()

      artwmc.setOutputMarkupId(true)
      val sqaEntity = item.getModelObject()
     
      /** To get the max supplier list Count for text field generation*/
      var listOfAllStores = List[String]() 
      val storeIds =sqaEntity.deldateList.head.getstores     
      listOfAllStores.++=(storeIds)
      listOfAllStores = listOfAllStores.distinct
      if(sqaEntity.flowType.equals("DSD"))
      {
        sqaEntity.moq = sqaEntity.deldateList.head.storesInfoList.head.suppMoq
      }
     
      artwmc.add(new MSLabel("artnr", VarModel(if (sqaEntity.artNo != 0) sqaEntity.artNo else "")).setVisible(linkMap.get("artNoLnk").get.isVisible))
      artwmc.add(new MSLabel("varNr", VarModel(if (sqaEntity.varNo != 0) sqaEntity.varNo else "")).setVisible(linkMap.get("varnoLnk").get.isVisible))
      artwmc.add(new MSLabel("gebiNr", VarModel(if (sqaEntity.gebi != 0) sqaEntity.gebi else "")).setVisible(linkMap.get("bundleNoLnk").get.isVisible))
      artwmc.add(new MSLabel("subsysNr", VarModel(if (sqaEntity.subSysNr != 0) sqaEntity.subSysNr else "")).setVisible(linkMap.get("subsystemNumberLink").get.isVisible))
      artwmc.add(new MSLabel("moq", VarModel(if (sqaEntity.moq != 0) sqaEntity.moq else "")).setVisible(linkMap.get("moqLink").get.isVisible))
      artwmc.add(new MSLabel("artDescWmc", VarModel(if (sqaEntity.artDesc != null) sqaEntity.artDesc else "")).setVisible(linkMap.get("articleDescriptionLink").get.isVisible))
      artwmc.add(new MSLabel("buc", VarModel(if (sqaEntity.buc != 0) sqaEntity.buc else "")).setVisible(linkMap.get("bucLink").get.isVisible))
      artwmc.add(new MSLabel("splPrice", VarModel(if (sqaEntity.splPrice != 0) sqaEntity.splPrice else "")).setVisible(linkMap.get("splPriceLnk").get.isVisible))
      artwmc.add(new MSLabel("buyPrice", VarModel(if (sqaEntity.buyingPrice != 0) sqaEntity.buyingPrice else "")).setVisible(linkMap.get("buyingPriceLnk").get.isVisible))
      artwmc.add(new MSLabel("comments", VarModel( sqaEntity.comment )).setVisible(linkMap.get("commentsLnk").get.isVisible))
      artwmc.add(new MSLabel("targetQty", VarModel(if (sqaEntity.targetQty != 0) sqaEntity.targetQty else "")).setVisible(linkMap.get("targetQtyLnk").get.isVisible))
      artwmc.add(new MSLabel("returns", VarModel(if (sqaEntity.getWishedQty != 0) sqaEntity.getWishedQty else "")).setVisible(linkMap.get("returnsLnk").get.isVisible))
      artwmc.add(new MSLabel("preferedSupp", VarModel(if (sqaEntity.preferrredSupplier != 0) sqaEntity.preferrredSupplier else "")).setVisible(linkMap.get("preferSuppLnk").get.isVisible))
      artwmc.add(new MSLabel("flowType", VarModel(if (sqaEntity.flowType != null) sqaEntity.flowType else "")).setVisible(linkMap.get("flowTypeLnk").get.isVisible))
     
      var artvarnumber=sqaEntity.artNo.toString()+sqaEntity.varNo.toString()+sqaEntity.gebi.toString()


      val deldatenamecontainer = new WebMarkupContainer("deldatenamecontainer")
      artwmc.add(deldatenamecontainer)
      deldatenamecontainer.setOutputMarkupId(true)
      deldatenamecontainer.setVisible(true)
      deldatenamecontainer.setOutputMarkupPlaceholderTag(true)

      /* To create the article list data view */
      var delnameldv = new ListDataProvider[String](listOfDateNames)

      /* now the data rows */
      var delNameList = createDelDateNameDataView(delnameldv, deldatenamecontainer,sqaEntity)
      // add the dataView to the HTML container
      deldatenamecontainer.add(delNameList)

      val storelinkcontainer = new WebMarkupContainer("storelinkcontainer")
      artwmc.add(storelinkcontainer)
      storelinkcontainer.setOutputMarkupId(true)
      storelinkcontainer.setVisible(true)
      storelinkcontainer.setOutputMarkupPlaceholderTag(true)

      storelinkcontainer.add(MSAjaxLink("callforStores",
            (target: AjaxRequestTarget) => {
          //target.appendJavaScript("if ($('.Store"+artvarnumber+"').closest('tr').next('tr').hasClass('dontShowAllOrders')){$('.Store"+artvarnumber+"').closest('tr').next('tr').removeClass('dontShowAllOrders').addClass('showAllOrders');$('.Store"+artvarnumber+"').closest('tbody').prev('tbody').find('tr:last').removeClass('showAllOrders').addClass('dontShowAllOrders');$('.Store"+artvarnumber+"').closest('tbody').prev('tbody').find('.arrow1:last').removeClass('arrow-down').addClass('arrow');$('.Store"+artvarnumber+" .arrow1').removeClass('arrow').addClass('arrow-down');}else{$('.Store"+artvarnumber+"').closest('tr').next('tr').removeClass('showAllOrders').addClass('dontShowAllOrders');$('.Store"+artvarnumber+" .arrow1').removeClass('arrow-down').addClass('arrow');}")
          target.appendJavaScript("if ($('.Store"+artvarnumber+"').closest('tr').next('tr').hasClass('dontShowAllOrders')){$('.Store"+artvarnumber+"').closest('tr').next('tr').removeClass('dontShowAllOrders').addClass('showAllOrders');$('.Store"+artvarnumber+" .arrow1').removeClass('arrow').addClass('arrow-down');}else{$('.Store"+artvarnumber+"').closest('tr').next('tr').removeClass('showAllOrders').addClass('dontShowAllOrders');$('.Store"+artvarnumber+" .arrow1').removeClass('arrow-down').addClass('arrow');}")
            }).add(new MSLabel("stores", VarModel(("Stores")))).add(new AttributeModifier("class","Store"+artvarnumber )))
   
            
            
        val totalQtydeldayRV = new ListView("totalQtydeldayRV", sqaEntity.deldateList.sortBy(_.salesDay)) {
          def populateItem(item1: ListItem[PreOrderDelDatePeriodInfo]) {
           val delDayEnty = item1.getModelObject()
           val delDayTotalQtywmc = MSWebMarkupContainer("delDayTotalQty")
           delDayTotalQtywmc.setOutputMarkupId(true)
           delDayTotalQtywmc.setOutputMarkupPlaceholderTag(true) 
           
            //textbox creation
            val totalQty = textBox("totalQty", VarModel(delDayEnty.gettotalQty),delDayTotalQtywmc, null, null)
            totalQty.setOutputMarkupId(true)
            delDayEnty.storesInfoList.foreach(ele=> ele.totalQtywithStoresMarkUpContainer=totalQty)
           
            item1.add(totalQty)
            item1 add delDayTotalQtywmc
            
          }
       }
       artwmc.add(totalQtydeldayRV)
            
         artwmc.add(new MSLabel("DcorSupplier", VarModel(if (sqaEntity.flowType.equals("DSD") ) "Supplier" else "DC")))         
            
            
            
     
       /* start generating the DC tables */
      val deldateTableList = new RepeatingView("deldateTableList")
      //saArtListForm add dcTableList
      artwmc add deldateTableList

      sqaEntity.deldateList.sortBy(_.salesDay).foreach { ele => generateDelDateTable(ele.listOfDates.toList, deldateTableList, ele,sqaEntity ) }

      def generateDelDateTable(dateList: List[Date], deldateTableList: RepeatingView, entity:PreOrderDelDatePeriodInfo,artEnty:PreOrderArticleInfo) = {

        val dateContainer = new WebMarkupContainer(deldateTableList.newChildId())
        dateContainer.setOutputMarkupId(true)
        //to generate alternate even odd rows whether it is article row or supplier row
        //  supList.add(new AttributeModifier("class", getCssClass()))
        deldateTableList.add(dateContainer)

        val deldatecontainer = new WebMarkupContainer("deldatecontainer")
        dateContainer.add(deldatecontainer)
        deldatecontainer.setOutputMarkupId(true)
        deldatecontainer.setVisible(true)
        deldatecontainer.setOutputMarkupPlaceholderTag(true)

        val _masterList1: ListBuffer[Date] = new ListBuffer()
        _masterList1.++=:(dateList)

        /* now the data rows */
        var datesList = createDelDateDataView(new ListDataProvider[Date](_masterList1), deldatecontainer,entity,artEnty)
        // add the dataView to the HTML container
        deldatecontainer.add(datesList)

        datesList.setOutputMarkupId(true)
        datesList.setOutputMarkupPlaceholderTag(true)

      }

      val storeidcontainer = new WebMarkupContainer("storeidcontainer")
      artwmc.add(storeidcontainer)
      storeidcontainer.setOutputMarkupId(true)
      storeidcontainer.setVisible(true)
      storeidcontainer.setOutputMarkupPlaceholderTag(true)
      listOfAllStores = listOfAllStores.sortWith(_.toInt < _.toInt)

      /* To create the article list data view */
      var storeIdldv = new ListDataProvider[String](listOfAllStores)

      /* now the data rows */
      var storeIdList = createStoreIDDataView(storeIdldv, storeidcontainer)
      // add the dataView to the HTML container
      storeidcontainer.add(storeIdList)

      /* start generating the DC tables */
      val dcTableList = new RepeatingView("dcTableList")
      //saArtListForm add dcTableList
      artwmc add dcTableList

      sqaEntity.deldateList.sortBy(_.salesDay).foreach { ele => generateDCTable(ele.storesInfoList.toList, dcTableList, ele) }

      def generateDCTable(dataList: List[PreOrderStoreInfo], dcTableList: RepeatingView, delDayEnty: PreOrderDelDatePeriodInfo) = {

        val deldayList = new WebMarkupContainer(dcTableList.newChildId())
        deldayList.setOutputMarkupId(true)
        //to generate alternate even odd rows whether it is article row or supplier row
        //  supList.add(new AttributeModifier("class", getCssClass()))
        dcTableList.add(deldayList)

        val wmc2 = new WebMarkupContainer("wmc2")
        deldayList.add(wmc2)
        wmc2.setOutputMarkupId(true)
        wmc2.setVisible(true)
        wmc2.setOutputMarkupPlaceholderTag(true)

        val _masterList: ListBuffer[PreOrderStoreInfo] = new ListBuffer()
        _masterList.++=:(dataList.sortBy(_.storeID))

        /* now the data rows */
        var storeList = createDataView(new ListDataProvider[PreOrderStoreInfo](_masterList), delDayEnty,sqaEntity,wmc2,artwmc)
        // add the dataView to the HTML container
        wmc2.add(storeList)

        storeList.setOutputMarkupId(true)
        storeList.setOutputMarkupPlaceholderTag(true)

      }

      val dcidcontainer = new WebMarkupContainer("dcidcontainer")
      artwmc.add(dcidcontainer)
      dcidcontainer.setOutputMarkupId(true)
      dcidcontainer.setVisible(true)
      dcidcontainer.setOutputMarkupPlaceholderTag(true)

      

        val _dcList: ListBuffer[String] = new ListBuffer()
      val _suppList: ListBuffer[String] = new ListBuffer()
      
      if(!sqaEntity.flowType.equals("DSD")) {
        _dcList.++=:(sqaEntity.deldateList.head.storesInfoList.sortBy(_.storeID).toList.map(_.dc.toString()))

        /* now the data rows */
        var dcsIdList = createDcIDDataView(new ListDataProvider[String](_dcList), dcidcontainer)
        // add the dataView to the HTML container
        dcidcontainer.add(dcsIdList)
      }
      else {
         _dcList.++=:(sqaEntity.deldateList.head.storesInfoList.sortBy(_.storeID).toList.map(_.dc.toString()))
         _suppList.++=:(sqaEntity.deldateList.head.storesInfoList.sortBy(_.storeID).toList.map(_.dc.toString()))

        /* now the data rows */
        var dcsIdList = createDSDSupplierIDDataView(new ListDataProvider[String](_suppList), dcidcontainer)
        // add the dataView to the HTML container
        dcidcontainer.add(dcsIdList)
        
      }

     

      val supplinkcontainer = new WebMarkupContainer("supplinkcontainer")
      artwmc.add(supplinkcontainer)
      supplinkcontainer.setOutputMarkupId(true)
      supplinkcontainer.setVisible(true)
      supplinkcontainer.setOutputMarkupPlaceholderTag(true)
      supplinkcontainer.setVisible(if(sqaEntity.flowType.equalsIgnoreCase("DSD")) false else true)

   /*   val suppliers = new MSLabel("suppliers", VarModel("Suppliers"))
      supplinkcontainer.add(suppliers)
      supplinkcontainer.add(MSAjaxLink("callSupplLnk",
        (target: AjaxRequestTarget) => {
          //showSGArtInfoModal(target, sgModal, sgArtList)
        })(MSCompSettings(() => true, () => true)))*/
      
       supplinkcontainer.add(MSAjaxLink("callforSuppliers",
            (target: AjaxRequestTarget) => {
            //target.appendJavaScript("if ($('.suppliers"+artvarnumber+"').closest('tr').next('tr').hasClass('dontShowAllOrders')){$('.suppliers"+artvarnumber+"').closest('tr').next('tr').removeClass('dontShowAllOrders').addClass('showAllOrders');$('.suppliers"+artvarnumber+"').closest('tr').prev('tr').removeClass('showAllOrders').addClass('dontShowAllOrders');$('.suppliers"+artvarnumber+"').closest('tbody').prev('tbody').find('tr:last').removeClass('showAllOrders').addClass('dontShowAllOrders');$('.suppliers"+artvarnumber+" .arrow1').removeClass('arrow').addClass('arrow-down');}else{$('.suppliers"+artvarnumber+"').closest('tr').next('tr').removeClass('showAllOrders').addClass('dontShowAllOrders');$('.suppliers"+artvarnumber+" .arrow1').removeClass('arrow-down').addClass('arrow');}")
            target.appendJavaScript("if ($('.suppliers"+artvarnumber+"').closest('tr').next('tr').hasClass('dontShowAllOrders')){$('.suppliers"+artvarnumber+"').closest('tr').nextAll('tr').removeClass('dontShowAllOrders').addClass('showAllOrders');$('.suppliers"+artvarnumber+" .arrow1').removeClass('arrow').addClass('arrow-down');}else{$('.suppliers"+artvarnumber+"').closest('tr').nextAll('tr').removeClass('showAllOrders').addClass('dontShowAllOrders');$('.suppliers"+artvarnumber+" .arrow1').removeClass('arrow-down').addClass('arrow');}")
            }).add(new MSLabel("suppliers", VarModel(("Suppliers")))).add(new AttributeModifier("class", "suppliers"+artvarnumber )))
            
          //Repeating View for StockOrderDC Panel
    var supprv = new RepeatingView("supprv")
    
    supprv.setOutputMarkupId(true)
    artwmc.add(supprv)
    if(!sqaEntity.flowType.equals("DSD")){
        _dcList.distinct.sorted.foreach(ele => {      
            //val dcList = sqaEntity.getdcList
            val curPan = new PreOrderArtSuppDCEntity(supprv.newChildId(),sqaEntity.deldateList.sortBy(_.salesDay), sqaEntity,ele, mainPage).setOutputMarkupId(true)
      supprv.add(curPan)
        }   ) 
    }       
            

      item add artwmc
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
  //mainwmc.add(new TableClickSelectionBehavior("#pageList"))
  //mainwmc.add(new TableHighlightBehavior("#pageList"))
   mainwmc.add(new PreOrderTableClickSelectionBehavior("#pageList"))
   mainwmc.add(new PreOrderTableHighlightBehavior("#pageList"))

  /**/
  /** Adding the article list pager */ /*
*/ var artListPager = new MSPreOrderPageNavigatorWithSizeControl("pager", artListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
      /*    When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time.  */
      mainPage.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
      c.setVisible(s)
    },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      //* Reintialize the maxTextFiledsPerpage and index value to zero for the next page max text field count*/
      maxTextFiledsPerpage = 0
      index = 1
      doInitialize
      target add mainwmc
      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      // target.appendJavaScript("$('input[tabindex=1]').select();")
      target.appendJavaScript(loadtable+"$('input:text:visible:enabled:first').select();")
    } // end of onAjaxEvent 

  }
  mainwmc.add(artListPager)
  artListPager.getPageable().setCurrentPage(setArtPage)

  /**/
  /** To set page number based on selected article row */ /*
*/ def setArtPage(): Int = {
    if (selectedArticle == null && _masterList.size > 0) selectedArticle = _masterList.head
    val index = _masterList.indexOf(selectedArticle) + 1
    currArtListPage = index > pageSize match {
      case true  => if (index % pageSize == 0) (index / pageSize) - 1 else (index / pageSize)
      case false => 0
    }
    currArtListPage
  }

  /* def textBox[Integer](markupid: String, model: IModel[Integer], sqaEntity:MultiSupplierAssignEntity, suppEnty: MultiSupplierEntity, noOfTxtBoxes:Int, wmc: RowWMC[_], greenLight:MSAjaxLink[_],redLight:MSAjaxLink[_],greenLightZero:MSAjaxLink[_],yellowLight:MSAjaxLink[_],item: Item[MultiSupplierAssignEntity]): (MSNumberTextField[Integer],Int) = {
    val textField = MSNumberTextField(markupid,model)(MSCompSettings(() => true, () => (suppEnty.supNo!=0)))
    if(suppEnty.supNo!=0)
      {
      var sum=0      
      textField.add(new AttributeModifier("tabindex", (index) + ""))
      suppEnty.tabIndexValue=index
      index=index+1
        }
        textField.setOutputMarkupId(true)
        textField.setEnabled(if(suppEnty.supNo!=0) true else false)
         textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
          
              def onUpdate(target: AjaxRequestTarget) {
                var sum=0
                if(suppEnty.percentage==null)suppEnty.percentage=0
                sqaEntity.getSignalCodeForPerCentCheck()
                sqaEntity.suppList.foreach { ele => sum += ele.percentage.toInt }
                if(sum==100) sqaEntity.roundStatus= true else sqaEntity.roundStatus= false
                sqaEntity.stateChange=true
                suppEnty.updateStatus=true
               target.add(textField)
              
               To set the save button enable status 
                  mainPage.buttonPanel.setSaveBtnStatus(true, target)
             
              target.add(greenLight)
              target.add(redLight)
              target.add(yellowLight)
              target.add(greenLightZero)
               } 
              //target.appendJavaScript("$('input[tabindex="+ ((suppEnty.tabIndexValue)+1) +"]').select();")
              //end of onUpdate
            })
    
            
            if (item.getIndex() + 1 == pageSize ) {
              
            }
     if (item.getIndex() + 1 == pageSize ) {
      val javaScript =
        " if(event.keyCode == 9){ " +
          abstrBehave.getCallbackScript() +
          " } "
    if(suppEnty.tabIndexValue==maxTextFiledsPerpage) textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
    }

    //QC41922: Row selection and highlighting on Tabbing through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }" 
    textField.add(new AttributeModifier("onfocus", VarModel(js))) 
    
       
       (textField, index)
  } //end of textBox
*/

  /** To create a store data view for each each DC */
  def createDataView(ldp: ListDataProvider[PreOrderStoreInfo],  delDayEnty: PreOrderDelDatePeriodInfo,artEnty:PreOrderArticleInfo, tblWmc: WebMarkupContainer, artwmc:WebMarkupContainer): DataView[PreOrderStoreInfo] = {
    var dcStoreDataView = new DataView[PreOrderStoreInfo]("storeList", ldp) {

      @Override
      def populateItem(item1: Item[PreOrderStoreInfo]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record  
         and all its detail records e.g. even/odd color scheme */
        val rowWmc = new WebMarkupContainer("wmc3")
        item1 add rowWmc

        val storeEnty = item1.getModelObject()
        val isEditable = storeEnty.editable
        var oqMSCSettings = MSCompSettings(() => true, () => true)
        mainPage.getStoreDeldayCheck(delDayEnty,artEnty.flowType,mainPage.isAtrtOrderable)
        var ordQtyTxtBx = textBoxForStoreQty("ordQtyTxt", VarModel(storeEnty.storeQty,storeEnty.storeQty_=),rowWmc, storeEnty, item1,delDayEnty,artEnty,artwmc)
        
        //ordQtyTxtBx.add(new PatternValidator("^(?=.+)(?:[1-9]\\d*|0)?(?:\\.\\d+)?$"))
        ordQtyTxtBx.isOldValReq_=(true)
        rowWmc.add(ordQtyTxtBx)

      }

    }

    dcStoreDataView
  }


  /** To create a store data view for each each DC */
  def createDcIDDataView(ldp: ListDataProvider[String], tblWmc: WebMarkupContainer): DataView[String] = {
    var dcIdView = new DataView[String]("dcnoIdsList", ldp) {
     var dcsame="0"
      @Override
      def populateItem(item1: Item[String]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record  
         and all its detail records e.g. even/odd color scheme */
        val rowWmc = new WebMarkupContainer("dcidwmc")
        item1 add rowWmc
        

        val dc = item1.getModelObject()
        
       // val isEditable = storeEnty.editable
        var oqMSCSettings = MSCompSettings(() => true, () => false)
        val xy =if(dc.equals(dcsame))"" else dc
        

        var ordQtyTxtBx = textBox("dcnum", VarModel(xy),rowWmc, null, null)
        //ordQtyTxtBx.add(new PatternValidator("^(?=.+)(?:[1-9]\\d*|0)?(?:\\.\\d+)?$"))
       // ordQtyTxtBx.isOldValReq_=(true)
        rowWmc.add(ordQtyTxtBx)
        dcsame=dc

      }

    }

    dcIdView
  }
  
  
  
    /** To create a store data view for each each DC */
  def createDSDSupplierIDDataView(ldp: ListDataProvider[String], tblWmc: WebMarkupContainer): DataView[String] = {
    var dcIdView = new DataView[String]("dcnoIdsList", ldp) {
    
      @Override
      def populateItem(item1: Item[String]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record  
         and all its detail records e.g. even/odd color scheme */
        val rowWmc = new WebMarkupContainer("dcidwmc")
        item1 add rowWmc
        

        val supplier = item1.getModelObject()
        
       // val isEditable = storeEnty.editable
        var oqMSCSettings = MSCompSettings(() => true, () => false)
        
        

        var ordQtyTxtBx = textBox("dcnum", VarModel(supplier),rowWmc, null, null)
        //ordQtyTxtBx.add(new PatternValidator("^(?=.+)(?:[1-9]\\d*|0)?(?:\\.\\d+)?$"))
       // ordQtyTxtBx.isOldValReq_=(true)
        rowWmc.add(ordQtyTxtBx)
      

      }

    }

    dcIdView
  }

  /** To create a store data view for each each DC */
  def createDelDateDataView(ldp: ListDataProvider[Date], tblWmc: WebMarkupContainer,entity:PreOrderDelDatePeriodInfo,artEnty:PreOrderArticleInfo): DataView[Date] = {
    var dcStoreDataView = new DataView[Date]("deldateList", ldp) {

      @Override
      def populateItem(item1: Item[Date]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record 
         and all its detail records e.g. even/odd color scheme */
        val rowWmc = new WebMarkupContainer("deldatewmc")
        item1 add rowWmc

        val date = item1.getModelObject()

        val salesDay = new MSLabel("salesdeldate", VarModel(getDateFormat(date)))
        /* val   delDayStore =new MSLabel("storedeldate", VarModel(delDateEnty.delDayStore))
         val   delDayDc =new MSLabel("dcdeldate", VarModel(delDateEnty.delDayDc))*/

        rowWmc.add(salesDay)
        /* rowWmc.add(delDayStore)
    rowWmc.add(delDayDc)*/

      }
      mainPage.getStoreDeldayCheck(entity, artEnty.flowType,mainPage.isAtrtOrderable)
      var visble=false
      var visble1=false
      if(entity.isExported)visble1=false else visble1=true
      if(mainPage.isAtrtOrderable && mainPage.isdeldayOrderable){
        visble=true 
        entity.isorderable=true
      }else{
         visble=false
         entity.isorderable=false
      }
       val orderabledates =artEnty.deldateList.filter { ele => (ele.isorderable == true) }
     if(entity.isExported)entity.exportCheckdelDateLevel_=(true)
   
      var exportcheckdeldate =  MSAjaxCheckBox("exportcheckdeldate", VarModel(entity.exportCheckdelDateLevel, entity.exportCheckdelDateLevel_=), (target: AjaxRequestTarget) => { entity.exportCheckdelDateLevel=entity.exportCheckdelDateLevel}, tblWmc)(MSCompSettings(() => true, () => (visble && visble1)))
      entity.artleveldeldays=exportcheckdeldate
      exportcheckdeldate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      //sqfEnt.dcList.clear()
      artEnty.stateChange=true
      //isAllSelected=entity.exportCheckdelDateLevel
      entity.exportCheckdelDateLevel=entity.exportCheckdelDateLevel
     val expdatesonclick=orderabledates.filter { ele => (ele.exportCheckdelDateLevel==true) }
     if(orderabledates.length.equals(expdatesonclick.length)){artEnty.exportCheck=true;entity.gettotalQty>0}else{artEnty.exportCheck=false}
      target.add(artEnty.artlevelExpAll)
      entity.stateChange=true
      lengthofcheckedorderabledays=0
      lengthoforderabledays=0
      lengthofcheckedorderabledayswithzero=0
      allOrderabledates
      allcheckedOrderabledates
      allcheckedOrderabledateswithzeroqty     
      if(lengthoforderabledays.equals(lengthofcheckedorderabledays) || lengthofcheckedorderabledayswithzero.equals(0) ){
        mainPage.buttonPanel.setSendOrderBtnStatus(false, target)
      }else{
        if(entity.gettotalQty>0){
           mainPage.buttonPanel.setSendOrderBtnStatus(true, target)
        } 
      }
      if(!lengthoforderabledays.equals(lengthofcheckedorderabledays))isAllSelected=false else isAllSelected=true
       target.add(headCheckBox)
      
      
    }
  })
      exportcheckdeldate.setOutputMarkupId(true)
      exportcheckdeldate.setVisible(true)
      exportcheckdeldate.setOutputMarkupPlaceholderTag(true)
      tblWmc.add(exportcheckdeldate)
    }

    dcStoreDataView
  }

  /** To create a store data view for each each DC */
  def createStoreIDDataView(ldp: ListDataProvider[String], tblWmc: WebMarkupContainer): DataView[String] = {
    var dcStoreDataView = new DataView[String]("storeIdList", ldp) {

      @Override
      def populateItem(item1: Item[String]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record 
         and all its detail records e.g. even/odd color scheme */
        val rowWmc = new WebMarkupContainer("storeidwmc")
        item1 add rowWmc

        val storeID = item1.getModelObject()
        val isEditable = false
        var oqMSCSettings = MSCompSettings(() => true, () => isEditable)

        var storeNum = textBox("storenum", VarModel(storeID.toInt),rowWmc, null, null)
        //ordQtyTxtBx.add(new PatternValidator("^(?=.+)(?:[1-9]\\d*|0)?(?:\\.\\d+)?$"))
        storeNum.isOldValReq_=(true)

        rowWmc.add(storeNum)

      }

      /* val suppliers= new MSLabel("suppliers", VarModel("Suppliers"))
       tblWmc.add(suppliers)
        tblWmc.add(MSAjaxLink("callSupplLnk",
    (target: AjaxRequestTarget) => {
      //showSGArtInfoModal(target, sgModal, sgArtList)
    })(MSCompSettings(() => true, () => true)))*/

    }

    dcStoreDataView
  }

  /** To create a store data view for each each DC */
  def createDelDateNameDataView(ldp: ListDataProvider[String], tblWmc: WebMarkupContainer, entity: PreOrderArticleInfo): DataView[String] = {
    var dcStoreDataView = new DataView[String]("deldatenameList", ldp) {

      @Override
      def populateItem(item1: Item[String]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record 
         and all its detail records e.g. even/odd color scheme */
        val rowWmc = new WebMarkupContainer("deldatenamewmc")
        item1 add rowWmc

        val dateName = item1.getModelObject()
        val datename = new MSLabel("datename", VarModel(dateName))

        rowWmc.add(datename)

      }

      var visble = true
       entity.deldateList.foreach { ele => {mainPage.getStoreDeldayCheck(ele, entity.flowType,mainPage.isAtrtOrderable);ele.isorderable= mainPage.isdeldayOrderable}  }
      val expdates = entity.deldateList.filter { ele => (ele.isExported == true) }
       val orderabledates =entity.deldateList.filter { ele => (ele.isorderable == true) }
        if (orderabledates.isEmpty) {
       visble = false
      }
        if (entity.deldateList.length.equals(expdates.length) && entity.deldateList.length.equals(orderabledates.length)) {
        entity.exportCheck = true
        visble = false
      }
     
      
      /* if (entity.deldateList.length.equals(orderabledates.length)) {
       visble = false
      }*/
      val exportonartlevel = MSAjaxLink("exportonartlevel", doAddSupFunc, doErrorFunc, tblWmc)(MSCompSettings(() => true, () => true))
      var exportcheckall = MSAjaxCheckBox("exportcheckall", VarModel(entity.exportCheck, entity.exportCheck_=), (target: AjaxRequestTarget) => { entity.exportCheck = entity.exportCheck }, tblWmc)(MSCompSettings(() => true, () => (visble)))
      entity.artlevelExpAll = exportcheckall
      tblWmc.add(exportcheckall)
      exportcheckall.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          var enableSendOrdButton =false
          entity.exportCheck = entity.exportCheck
         //isAllSelected=entity.exportCheck
           if (entity.exportCheck) entity.stateChange=true
         // entity.deldateList
          orderabledates.foreach { ele =>
            {
              ele.stateChange=true
              
              if (!entity.exportCheck) {
                if (!ele.isExported) {
                  ele.exportCheckdelDateLevel = false
                  target.add(ele.artleveldeldays)
                }                
              } else {
                if(!ele.isExported){
                  ele.exportCheckdelDateLevel = true
                target.add(ele.artleveldeldays)
                }
                
              }

            }
          }
          lengthofcheckedorderabledays=0
      lengthoforderabledays=0
      lengthofcheckedorderabledayswithzero=0
      allOrderabledates
      allcheckedOrderabledates
      allcheckedOrderabledateswithzeroqty
      if(lengthoforderabledays.equals(lengthofcheckedorderabledays) ){
        mainPage.buttonPanel.setSendOrderBtnStatus(false, target)
      }else{
        mainPage.buttonPanel.setSendOrderBtnStatus(true, target)
      }
          if(lengthofcheckedorderabledayswithzero.equals(0) ){
            mainPage.buttonPanel.setSendOrderBtnStatus(false, target)
      }else{
        mainPage.buttonPanel.setSendOrderBtnStatus(true, target)
      }
           if(!lengthoforderabledays.equals(lengthofcheckedorderabledays)){
             isAllSelected=false
           } else {
             isAllSelected=true
             }
          target.add(headCheckBox)
         // mainPage.buttonPanel.setSendOrderBtnStatus(enableSendOrdButton, target)
         /* orderabledates.foreach(ele=>{
            if(ele.gettotalQty>0) enableSendOrdButton=true else enableSendOrdButton=false
          })
             if(enableSendOrdButton){
              mainPage.buttonPanel.setSendOrderBtnStatus(true, target) 
             }else{
               mainPage.buttonPanel.setSendOrderBtnStatus(false, target)
             }*/
        }
      })
    }

    dcStoreDataView
  }

  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }
  val doAddSupFunc = (target: AjaxRequestTarget) => {

  }

  /**
   *  This method creates an ajax enabled input field
   */
  
  def textBox[T](markupid: String, model: IModel[T], container: WebMarkupContainer,sqae: PreOrderStoreInfo,item: Item[PreOrderStoreInfo]): MSRichGenTextField[T] ={
    var textField = MSRichGenTextField(markupid, model,container){

    if (markupid.equals("ordQtyTxt")) {
      
      
      MSCompSettings(() => true, () => true)

    } else if (markupid.equals("storenum")) {
     
      MSCompSettings(() => true, () => false)

    }  else if (markupid.equals("dcnum")) {
      
      MSCompSettings(() => true, () => false)

    }
    else  MSCompSettings(()=>true,()=>false)
    }
    
    if (markupid.equals("ordQtyTxt")) {
      
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1
      

    } else if (markupid.equals("storenum")) {
     
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1

    } else if (markupid.equals("dcnum")) {
      
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1

    }
  textField
  }
  
  
  
  def textBoxForStoreQty[T](markupid: String, model: IModel[Float], container: WebMarkupContainer,storeEntity: PreOrderStoreInfo,item: Item[PreOrderStoreInfo],
      delDayEnty: PreOrderDelDatePeriodInfo,artEnty:PreOrderArticleInfo,artwmc: WebMarkupContainer): MSRichFloatTextField ={
       var textField = MSRichFloatTextField(markupid, model, 2) {
         
      if (markupid.equals("ordQtyTxt")) {
      
        MSCompSettings(() => true, () => (!delDayEnty.isExported && delDayEnty.isorderable && storeEntity.storeEditable ))

      } else MSCompSettings(() => true, () => false)
    }

    if (markupid.equals("suppQtyTxt") || markupid.equals("suppPriceTxt")) {

      textField.add(new AttributeModifier("tabindex", tabIndex + ""))

      tabIndex += 1

    }

    textField.setOutputMarkupId(true)
     textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
          def onUpdate(target: AjaxRequestTarget) {

        if (artEnty.flowType.equals("DSD")) {
          artEnty.stateChange = true
          storeEntity.stateChange = true
          delDayEnty.stateChange = true
          
           /* To set the save button enable status */
          mainPage.buttonPanel.setSaveBtnStatus(true, target)
           val moq = storeEntity.suppMoq
          val suppOrdFActor = storeEntity.suppOrderFactor
          
           /*
           * implementing moq factor for the entered grQty 
           */
          if (suppOrdFActor && storeEntity.storeQty > 0) {
            val resultMoq = getRounded2MOQ(storeEntity.storeQty, moq, suppOrdFActor)
            storeEntity.storeQty_=(resultMoq)
            target.add(textField)

          } else {
            if (storeEntity.storeQty > 0 && storeEntity.storeQty <= moq) {
              storeEntity.storeQty_=(moq)
              target.add(textField)
            } else {
              val qty1 = getOneDicimal(storeEntity.storeQty);
              storeEntity.storeQty = (qty1)
              target.add(textField)
            }

          }
          
        //  target.add(storeEntity.suppDcMarkUpContainer)
          target.add(storeEntity.totalQtywithStoresMarkUpContainer)
          //target.add(storeEntity.suppDcTotalQtyMarkUpContainer)

        } else {
          var sum = 0
          artEnty.stateChange = true
          storeEntity.stateChange = true
          delDayEnty.stateChange = true
          //mainPage.getStoreDeldayCheck(delDayEnty,artEnty.flowType,mainPage.isAtrtOrderable)
          target.add(textField)
          val dcSupps = delDayEnty.suppsList.get(storeEntity.dc).get

          /* To set the save button enable status */
          mainPage.buttonPanel.setSaveBtnStatus(true, target)

          val moqFactor = artEnty.dcMoqMap.get(storeEntity.dc).get
          val moq = moqFactor._1
          val dcFActor = moqFactor._2
          /*
           * implementing moq factor for the entered grQty 
           */
          if (dcFActor && storeEntity.storeQty > 0) {
            val resultMoq = getRounded2MOQ(storeEntity.storeQty, moq, dcFActor)
            storeEntity.storeQty_=(resultMoq)
            target.add(textField)

          } else {
            if (storeEntity.storeQty > 0 && storeEntity.storeQty <= moq) {
              storeEntity.storeQty_=(moq)
              target.add(textField)
            } else {
              val qty1 = getOneDicimal(storeEntity.storeQty);
              storeEntity.storeQty = (qty1)
              target.add(textField)
            }

          }
          val oldValue = textField.oldVal.getOrElse(0).toString.toFloat
          if (oldValue > storeEntity.storeQty) {
            val diff = oldValue - storeEntity.storeQty
            val suppWithQty =
              if ((dcSupps.filter(_.qty > 0)).size > 0) {
                dcSupps.filter { ele => (ele.qty > 0.0 && ele.qty >= diff) }.head
              } else dcSupps.sortBy(_.suppNO).head
            suppWithQty.qty = suppWithQty.qty - diff

          } else {
            val diff = storeEntity.storeQty - oldValue
            val suppWithQty =
              if ((dcSupps.filter(_.qty > 0)).size > 0) {
                dcSupps.filter { ele => ele.qty > 0 }.head
              } else dcSupps.sortBy(_.suppNO).head

            suppWithQty.qty = suppWithQty.qty + diff
          }

          target.add(storeEntity.suppDcMarkUpContainer)
          target.add(storeEntity.totalQtywithStoresMarkUpContainer)
          target.add(storeEntity.suppDcTotalQtyMarkUpContainer)

        }

      }

    })
  
    textField
  }
  
  
  
  
   /**
   * Get Decimal function
   */
  def getOneDicimal(value: Float) = {
    import scala.math._
    round(value * 10000).toFloat / 10000
  } // end of getOneDicimal   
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
     
  /*  */
  /**
   *  This method creates an ajax enabled input field
   */ /*
  def textBox1(markupid: String, model: IModel[Int], scale: Int, settings: MSCompSettings,
    supEnt: PreOrderStoreInfo=null, item: Item[PreOrderStoreInfo]=null): MSRichFloatTextField = {
    var textField: MSRichFloatTextField = null

    if (markupid.equals("ordQtyTxt")) {
      textField = MSRichFloatTextField(markupid, model, scale)(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1
      
    } else
      if (markupid.equals("storenum")) {
      textField = MSRichFloatTextField(markupid, model, scale)(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1
      
    } else    
    if (markupid.equals("suppliernum")) {
      textField = MSRichFloatTextField(markupid, model, scale)(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1
      
    } else    
    if (markupid.equals("suppQtyTxt")) {
      textField = MSRichFloatTextField(markupid, model, scale)(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1
      
    } 
    
    textField
  }*/

  /**
   * To set the red color font to Redistributed percentage row.
   */
  /*def getReDistActive2AttModifier(): AttributeModifier = {
    var style = "background-color: #ff1000"
    new AttributeModifier("style", new Model[String](style))
  }*/

  /* */
  /**
   * For any initialization operations.
   */ /*
*/ def doInitialize = {
    (_masterList.size > 0) match {
      case true => selectedArticle = _masterList.head
      case _    => /* Nothing to do */
    }
    
    
   
  } // end of doInitialize
}