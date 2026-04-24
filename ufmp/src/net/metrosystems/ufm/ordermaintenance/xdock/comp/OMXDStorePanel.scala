package net.metrosystems.ufm.ordermaintenance.xdock.comp

import java.lang.Override
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConversions.mapAsJavaMap
import scala.collection.JavaConversions.mutableMapAsJavaMap
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.{ ListMap, LinkedHashMap }
import scala.math.BigDecimal.javaBigDecimal2bigDecimal
import scala.math.abs
import org.apache.wicket.AttributeModifier
import org.apache.wicket.Component
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.behavior.{Behavior}
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.RepeatingView
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.model.IModel
import org.apache.wicket.model.Model
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.{TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad}
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.image.TrafficLight
import net.metrosystems.base.web.component.label.MSFloatLabel
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.util.UFMUtils._
import net.metrosystems.ufm.common.util.storeadlinfo.comp.StoreAdlInfoPanel
import net.metrosystems.ufm.common.util.storeadlinfo.entity.StoreAdlParamEntity
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.xdock.OMXDCalcRoutine
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDStoreEntity
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue

/** Order Maintenance store panel  */
class OMXDStorePanel(id: String, var dcMap: Map[Int, List[OMXDStoreEntity]], artPnl:OMXDArticlePanel, ms: OMScreen) extends Panel(id) {

  //dcMap = artPnl.getTestStoreData() 
  var storePromoList = ListBuffer[Int]()  
  //var doCallNextButton = false
  var calcRoutine = new OMXDCalcRoutine()
  //def getDoCallNextButton() = doCallNextButton
  

   /* callback Wicket from Javascript after the tab Event on last Textfield ...  */
  val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      log.info("called AbstactDefaultBehavior ... ")
      target.appendJavaScript("$('input[name=next]').click();")
    }
  }
  add(abstrBehave) 

  /* A form of this page */
  val storeForm = new Form("storeForm")
  var isFromArticle: Boolean = true
  /* Set the article title info, by fetching from asartlist panel, dynamically */
  val articleInfo = MSLabel("articleInfo", VarModel(artPnl.storeArtTile))

  /*global Index*/
  var globalindex: Int = 0

  /* Images used for showing the QT GAP */
  val redCircleResource = new ContextRelativeResource("img/icons/red-circle.png")
  val greenCircleResource = new ContextRelativeResource("img/icons/green-circle.png")

  var redCircle = new Image("circle_icon", redCircleResource)
  var greenCircle = new Image("circle_icon", greenCircleResource)
  var dcTitleMap = new HashMap[Long, String]()
  var pageSize = 300

  /* Constructor starts here */
  this add storeForm
  
  /**
   *  Create a split modal window component and add it to the Panel
   */
  var splitModal = new MSModalWindow("splitModal")
  storeForm.add(splitModal) 
  
  
  articleInfo.setOutputMarkupId(true)
  storeForm add articleInfo

  /* Previous button, to get the related store info and show it to the user */
  val preRecOnClick = (target: AjaxRequestTarget) => {
      log.debug("Show previous article store information")
      (ms.xdBtnPnl.isStoreCalcDone) match {
        case true => {
          (ms.xdBtnPnl.isStoreModified) match {
	        case true => ms.showInfo("storeAssignQtyChanged", target)
	        case false => {
	          var prevArtEnty = ms.xdArtPnl.getPreviousArticle()
	          if (prevArtEnty != null) {
	            ms.xdBtnPnl.stEnSaveStatus_=(prevArtEnty.isArtleUpdated())
	            ms.xdArtPnl.launchStorePanel(prevArtEnty)
	            ms.xdPnl.showStoreView(target)
	          }
	        }
	      }
        }
        
        case false => ms.showInfo("storesAssignQtyIsChanged", target)
      }
    } //end of onClick
  val preRecOnError = (target: AjaxRequestTarget) => {}
  var preRec = MSAjaxLink("prevArtStoreInfo", preRecOnClick, preRecOnError)
  preRec.setOutputMarkupId(true)
  storeForm.add(preRec)

  /* Next button, to get the related store info and show it to the user */
  val nextRecOnClick = (target: AjaxRequestTarget) => {
      log.debug("Show next article store information")
      (ms.xdBtnPnl.isStoreCalcDone) match {
        case true => {
          (ms.xdBtnPnl.isStoreModified) match {
            case true => ms.showInfo("storeAssignQtyChanged", target)
            case false => {
              var nextArtEnty = ms.xdArtPnl.getNextArticle()
              if (nextArtEnty != null) {
                ms.xdBtnPnl.stEnSaveStatus_=(nextArtEnty.isArtleUpdated())
                ms.xdArtPnl.launchStorePanel(nextArtEnty)
                ms.xdPnl.showStoreView(target)
              }
            }
          }
        }
        
        case false => ms.showInfo("storesAssignQtyIsChanged", target)
      }
    } //end of onClick
  val nextRecOnError = (target: AjaxRequestTarget) => {}
  var nextRec = MSAjaxLink("nextArtStoreInfo", nextRecOnClick, nextRecOnError)
  nextRec.setOutputMarkupId(true)
  storeForm.add(nextRec)

  /* Map which holds the components which have to switch their visibility 
   if one of the visibility toggle button is pressed. */
  var dcVisibilityMap = Map.empty[Long, List[Component]]

  /* start generating the DC tables */
  val dcTableList = new RepeatingView("dcTableList")
  storeForm add dcTableList
  dcMap.toSeq.sortBy(_._1).foreach(a => generateDCTable(a._1, 0, a._2))
  /* This behavior is added to show the pop-up message when there is a change in data
   *  and leaving the page without saving the data */
 /* this add (new Behavior() {
    override def renderHead(comp: Component, response: IHeaderResponse) {
      var btnStoreSaveMarkup = ms.xdBtnPnl.stSave.getMarkupId()
      var btnStoreCalcMarkup = ms.xdBtnPnl.stCalc.getMarkupId()
      val confirmMsg = ms.getKeyVal("doYouWantToSaveAndLeaveThePage")
      log.debug("Markup ID of btnStoreSaveMarkup : " + btnStoreSaveMarkup + " Markup ID of btnStoreCalcMarkup: " + btnStoreCalcMarkup)
      response.renderJavaScript("window.onbeforeunload = function(e) {" +
        " if(( document.getElementById('" + btnStoreSaveMarkup + "')!= null " +
        " && !document.getElementById('" + btnStoreSaveMarkup + "').disabled " +
        " ) " +
        " ||( document.getElementById('" + btnStoreCalcMarkup + "')!= null " +
        " && !document.getElementById('" + btnStoreCalcMarkup + "').disabled " +
        " ) " +
        " ) " +
        " { return '" + confirmMsg + "'; }; " +
        "}", "confirmunload")
    } //end of renderHead()
  }) */ //end of add
 
  /* Constructor ends here */

  /** To generate the each data view, per DC */
  def generateDCTable(dcNumber: Int = 0, orderNumber: Long = 0, dataList: List[OMXDStoreEntity], selDCNo: Option[Long] = None, isMultipleOrders: Boolean = false) = {
    val dcNo = dcNumber
    val ordNumber = orderNumber
    val parent = new WebMarkupContainer(dcTableList.newChildId())
    parent.setOutputMarkupId(true)
    dcTableList.add(parent)

    /* Link for the Icon which shows the collapse icon */
    val collapseLnk = new AjaxLink("collapseLnk", VarModel(if(isMultipleOrders)ordNumber else dcNo)) {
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
    collapseLnk.setVisible(isSelectedDC( if(isMultipleOrders) orderNumber else dcNumber, selDCNo))
    parent.add(collapseLnk)

    /* Link for the Icon which shows the collapse icon */
    val expandLnk = new AjaxLink("expandLnk", VarModel(if(isMultipleOrders)ordNumber else dcNo)) {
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
    expandLnk.setVisible(!isSelectedDC(if(isMultipleOrders) orderNumber else dcNumber, selDCNo))
    parent.add(expandLnk)

    /* This WebMarkupContainer is necessary to be able to hide and show the whole table inclusive the 
     caption of the table */
    val wmc = new WebMarkupContainer("wmc")
    parent.add(wmc)
    wmc.setOutputMarkupId(true)
    wmc.setVisible(isSelectedDC(if(isMultipleOrders) orderNumber else dcNumber, selDCNo))
    wmc.setOutputMarkupPlaceholderTag(true)

    /* To set caption of the table, Note:- caption is prepared in two palaces, in article panel and dc panel */
    var dcTitle = ms.getKeyVal("artInfoDC") + " " + dcNo
    if(isMultipleOrders){if (dcTitleMap != null && dcTitleMap.get(ordNumber) != None) dcTitle = dcTitleMap.get(ordNumber).get.toString()}
    else{if (dcTitleMap != null && dcTitleMap.get(dcNo) != None) dcTitle = dcTitleMap.get(dcNo).get.toString()}
    wmc.add(MSLabel("dcTableCaption", new Model(dcTitle)))

    /* Now creating the store rows for a DC table
       first the Header rows */

    /* get the list of storeEntities */
    var masterList = dataList
    val _masterList: ListBuffer[OMXDStoreEntity] = new ListBuffer()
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

    var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable ]();
    wmc add createIndicatingAjaxLink("stIdLnk", linkMap)
    wmc add createIndicatingAjaxLink("stNameLnk", linkMap)
    wmc add createIndicatingAjaxLink("blockingCodeLnk", linkMap)
    wmc add createIndicatingAjaxLink("qtyLnk", linkMap)
    /**
     * QC30401: Split functionality is no longer required 
     * wmc add createIndicatingAjaxLink("splitLnk", linkMap)
     */
    wmc add createIndicatingAjaxLink("soLnk", linkMap)
    wmc add createIndicatingAjaxLink("storeStockLnk", linkMap)
    ufoHeaderWmc add createIndicatingAjaxLink("salesStandardLnk", linkMap)
    ufoHeaderWmc add createIndicatingAjaxLink("storePromoLnk", linkMap)
    ufoHeaderWmc add createIndicatingAjaxLink("openOrdLnk", linkMap)
    ufoHeaderWmc1 add createIndicatingAjaxLink("openorderTodayLnk", linkMap)
    ufoHeaderWmc1 add createIndicatingAjaxLink("openordersFutureLnk", linkMap)
    wmc add createIndicatingAjaxLink("promoLnk", linkMap)
    wmc add ufoHeaderWmc;wmc add ufoHeaderWmc1
    
    /* To create the header link */
    def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
      /* the ascendingSort variable stores the sorting order and switches to the other value after a 
        sorting has been done. */
      var ascendingSort = true

      /* A new Link is being created with the sorting mechanism inside the onClick method */
      val result = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
        def onClick(target: AjaxRequestTarget) {
          /* Clear the existing list first */
          _masterList.clear();
          /* Define the algoritham for sorting*/
          var sortingAlg = this.getId() match {
            case ("stIdLnk") if ascendingSort => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.sid < a2.sid) true else false
            case ("stIdLnk") => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.sid > a2.sid) true else false
            case ("stNameLnk") if ascendingSort => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.storeName < a2.storeName) true else false
            case ("stNameLnk") => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.storeName > a2.storeName) true else false
            case ("blockingCodeLnk") if ascendingSort => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.BC < a2.BC) true else false
            case ("blockingCodeLnk") => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.BC > a2.BC) true else false
            case ("qtyLnk") if ascendingSort => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.distQty < a2.distQty) true else false
            case ("qtyLnk") => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.distQty > a2.distQty) true else false
            /**
             * QC30401: Split functionality is no longer required
             * case ("splitLnk") if ascendingSort => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.maxSplitAtArtLevel < a2.maxSplitAtArtLevel) true else false
             * case ("splitLnk") => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.maxSplitAtArtLevel > a2.maxSplitAtArtLevel) true else false
             * 
             */
            case ("soLnk") if ascendingSort => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.salesOrdNo < a2.salesOrdNo) true else false
            case ("soLnk") => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.salesOrdNo > a2.salesOrdNo) true else false
            case ("storeStockLnk") if ascendingSort => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.storeStock < a2.storeStock) true else false
            case ("storeStockLnk") => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.storeStock > a2.storeStock) true else false
            case ("salesStandardLnk") if ascendingSort => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.standardSales < a2.standardSales) true else false
            case ("salesStandardLnk") => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.standardSales > a2.standardSales) true else false
            case ("storePromoLnk") if ascendingSort => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.promoSales < a2.promoSales) true else false
            case ("storePromoLnk") => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.promoSales > a2.promoSales) true else false
            case ("openorderTodayLnk")  if ascendingSort => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.openOrdersToday < a2.openOrdersToday) true else false
            case ("openorderTodayLnk")  => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.openOrdersToday > a2.openOrdersToday) true else false
            case ("openordersFutureLnk") if ascendingSort => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.openOrdersFuture < a2.openOrdersFuture) true else false
            case ("openordersFutureLnk") => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => if (a1.openOrdersFuture > a2.openOrdersFuture) true else false
            case ("promoLnk") if ascendingSort => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => {
              if (isInPromotion(storePromoList, a1)) true else !isInPromotion(storePromoList, a2) }
            case ("promoLnk") => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => {
              if (isInPromotion(storePromoList, a1)) false else isInPromotion(storePromoList, a2) }
            case _ => (a1: OMXDStoreEntity, a2: OMXDStoreEntity) => true
          } //end of match

          /* switch sorting order so that next time sorting will be done the other way round */
          ascendingSort = !ascendingSort
          def quantitySortAndFilter(predicate:OMXDStoreEntity=>Boolean){
             _masterList.appendAll(masterList.filter(predicate).sortWith(sortingAlg))
             _masterList.appendAll(masterList.filterNot(predicate))              
            }        
        this.getId() match {
           case ("qtyLnk")=>quantitySortAndFilter(_.distQty!=0)
           case ("ordQtyLnk")=>quantitySortAndFilter(_.distQty!=0)
           case ("storeStockLnk")=>quantitySortAndFilter(_.storeStock!=0)
           case _=>_masterList.appendAll(masterList.sortWith(sortingAlg))  
        }


          /* Tell the AJAX request target to render the container anew */
          target.add(wmc)
        } //end of onClick
      } //end of MSIndicatingAjaxLink

    //to set user preferred column in panel 
      ms.rootSession.setUserPreferedColInPanel(result,id, this)
      result.setOutputMarkupId(true)
      linkMap += (id -> result)
      result
    } //end of createIndicatingAjaxLink

    /* now the data rows */
    var storeList = createDataView(dcNo, new ListDataProvider[OMXDStoreEntity](_masterList), linkMap, wmc)
    // add the dataView to the HTML container
    wmc.add(storeList)

    storeList.setOutputMarkupId(true)
    storeList.setOutputMarkupPlaceholderTag(true)
    /*User wanted to have 300 stores to be shown in a single page*/
    /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
    storeList.setItemsPerPage(pageSize)

    /* Adding the paging navigator */
    wmc.add(new MSPagingNavigatorWithSizeControl("pager", storeList, linkMap.values.toList, false,
      (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
      (c: AjaxLink[String] ) => c.isVisible(),
      (c: AjaxLink[String] , s: Boolean) => {
        /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time.  */
      ms.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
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
    if(isMultipleOrders)dcVisibilityMap += (ordNumber -> itemList)
    else dcVisibilityMap += (dcNo.toLong -> itemList)
  } //end of generateDCTable 

  /** To set the DC data, to create the repeatable view */
  def setDCData(dcMap: HashMap[Int, List[OMXDStoreEntity]], dcTitleMap: Map[Long, String], dcOrders:HashMap[Long, List[OMXDStoreEntity]], dcNumber: Option[Long] = None, isFromArticle: Boolean = true, isMultipleOrders: Boolean = false) = {
    this.isFromArticle = isFromArticle
    // first remove all DC tables 
    dcTableList.removeAll()
    this.dcTitleMap.putAll(dcTitleMap)
    // now generate the DC tables anew with the data of the map
    if(isMultipleOrders)dcOrders.toSeq.foreach(a => generateDCTable(0, a._1, a._2.sortBy(_.sid), dcNumber, isMultipleOrders=isMultipleOrders))
    else dcMap.toSeq.sortBy(_._1).foreach(a => generateDCTable(a._1, 0, a._2.sortBy(_.sid), dcNumber, isMultipleOrders=isMultipleOrders))
  }

  /** To create a store data view for each each DC */
  def createDataView(dcID: Int, ldp: ListDataProvider[OMXDStoreEntity], linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable], tblWmc: WebMarkupContainer): DataView[OMXDStoreEntity] = {
    var dcStoreDataView = new DataView[OMXDStoreEntity]("storeList", ldp) {
      val serialVersionUID = 1L
      val isArtADDChangeType = (ms.xdArtPnl.getCurrentIndexArticle.changeType == StateChangeType.ADD)
      
      @Override
      def populateItem(item: Item[OMXDStoreEntity]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record 
         and all its detail records e.g. even/odd color scheme */
        
        val currIndexArt = ms.xdArtPnl.getCurrentIndexArticle
        
        val rowWmc = new RowWMC("wmc2", item)
        item add rowWmc
        add(new setTabFocusOnLoad())
        pageSize = getItemsPerPage().toInt

        val storeEnty = item.getModelObject()
        
        var pmVal = isInPromotion(storePromoList, storeEnty)
	    val pmCheck = MSCheckBox("promo", VarModel(pmVal), rowWmc)(MSCompSettings(() => linkMap.get("promoLnk").get.isVisible, () => false))
	    
	    val stId   = getMSLabel("stId", VarModel(storeEnty.sid), storeEnty, currIndexArt.isSplitAllowed)
	    val stIdLnk = MSAjaxLink("stIDLink",
          (target: AjaxRequestTarget) => {
            showStoreAdditionalInfoModal(pmVal, target, ms.xdArtPnl.getCurrentIndexArticle, storeEnty)
          })
        stIdLnk.add(stId.setVisible(linkMap.get("stIdLnk").get.isVisible))
        
      /* val sidWmc = MSWebMarkupContainer("sidWmc", storeEnty.storeName)
        sidWmc.setOutputMarkupId(true)
        sidWmc.setOutputMarkupPlaceholderTag(true)
        sidWmc.add(stIdLnk)*/
        rowWmc add stIdLnk
        
      /*UFM-192: Usability - harmonize displaying of stores in the store subscreens of OM screen*/
        rowWmc.add(new MSLabel("stName", VarModel(storeEnty.storeName)).setVisible(linkMap.get("stNameLnk").get.isVisible))
	      rowWmc.add(new MSLabel("BC", VarModel(if(storeEnty.BC==0) "" else storeEnty.BC )).setVisible(linkMap.get("blockingCodeLnk").get.isVisible))
	      
        val distQtyMsCompSettings = MSCompSettings(linkMap.get("qtyLnk").get.isVisible, 
            () => ( ms.isValiduser && (currIndexArt.distDelDay.compareTo(new Date()) >= 0 || DateUtil.isSameDay(new Date(), currIndexArt.distDelDay) )  && 
                (ms.isNewDist || ms.xdArtPnl.canEditPrOrdQty || currIndexArt.changeType == StateChangeType.ADD || currIndexArt.distUpdStatus.equals(STATUS_ADD)) && 
                (currIndexArt.isEditable(artPnl.selFLEnty.get.isBbxdType)) ))
            
          
        rowWmc.add(textBox("qty", storeEnty.distQty, storeEnty.distQty_=, 2, item.getIndex(), distQtyMsCompSettings, storeEnty, tblWmc))
        /**
         * QC30401: Split functionality is no longer required
         * rowWmc.add(MSAjaxLink("callSplitPanelLnk",
         * (target: AjaxRequestTarget) => {
         * showSplitModal(target, splitModal, storeEnty, distQtyMsCompSettings)
         * },
         * (target: AjaxRequestTarget) => {}
         * ).add(new MSLabel("split", VarModel(storeEnty.maxSplitAtArtLevel)).setVisible(linkMap.get("splitLnk").get.isVisible)))
         *
         */

        rowWmc.add(new MSLabel("so", VarModel(if (storeEnty.salesOrdNo == 0f) null else storeEnty.salesOrdNo)).setVisible(linkMap.get("soLnk").get.isVisible))
        rowWmc.add(new MSFloatLabel("storestock", VarModel(storeEnty.storeStock), 2).setVisible(linkMap.get("storeStockLnk").get.isVisible))
        val omUFOWmc = new WebMarkupContainer("omUFOWmc")
        omUFOWmc.setOutputMarkupId(true)
        omUFOWmc.setVisible(RootApp.isUFOAttributesReq)
        omUFOWmc.add(new MSFloatLabel("slStandard", VarModel(storeEnty.standardSales), 2).setVisible(linkMap.get("salesStandardLnk").get.isVisible))
        omUFOWmc.add(new MSFloatLabel("promoSales", VarModel(storeEnty.promoSales), 2).setVisible(linkMap.get("storePromoLnk").get.isVisible))
        omUFOWmc.add(new MSFloatLabel("today", VarModel(storeEnty.openOrdersToday), 2).setVisible(linkMap.get("openorderTodayLnk").get.isVisible))
        omUFOWmc.add(new MSFloatLabel("future", VarModel(storeEnty.openOrdersFuture), 2).setVisible(linkMap.get("openordersFutureLnk").get.isVisible))
        //        rowWmc.add(new TableClickSelectionBehavior("#StoreList", "$(this).find('input.inputdefault').select();"))
        rowWmc add omUFOWmc
        rowWmc.add(new TableClickSelectionBehavior("#StoreList"))
        rowWmc.add(new TableHighlightBehavior("#StoreList")) /**/
        
        item add rowWmc
      } //end of populateItem
    } //end of DataView

    dcStoreDataView
  } //end of createDataView

  /* Create a modal window component and add it to the Panel */
  var sadModal = new ModalWindow("saStoreDetailsModalWindow")
  sadModal.setTitle(ms.getKeyVal("storeDetailsTitle"))
  this add (sadModal)

  sadModal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
    def onClose(target: AjaxRequestTarget) = {}
  })

  
  /**
   * Show Split modal window 
   */
  def showSplitModal(target: AjaxRequestTarget, modal: MSModalWindow, stEnty: OMXDStoreEntity, msCompSettings: MSCompSettings) {
	  target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
	  val splitModalpanel = new OMXDStoreQtySplitPanel(splitModal, splitModal.getContentId, ms, stEnty, msCompSettings)
	  splitModal.setContent(splitModalpanel)
	  splitModal.setTitle("Split Details")
	  splitModal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
		  def onClose(target: AjaxRequestTarget) = {}
	  })
	  splitModal.setAutoSize(true)
      splitModal.show(target)
  } //end of showSplitModal

  /** This method creates an ajax enabled input field */
  def textBox(markupid: String, getter: => Float, setter: Float => Unit, scale:Int, index: Int, settings: MSCompSettings, stEnty: OMXDStoreEntity, tblWmc: WebMarkupContainer): MSRichFloatTextField = {
    val textField = MSRichFloatTextField(markupid, VarModel(getter, setter), scale)(settings) 
    /*textField.add(new AjaxFormComponentUpdatingBehavior("onblur") {
      def onUpdate(target: AjaxRequestTarget) {
        target.add(textField);
        if (getDoCallNextButton()) {
          doCallNextButton = false
          target.appendJavaScript("$('input[name=next]').click();")
        }
      } //end of onUpdate
    })*/

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        /* Remove negative values */
        stEnty.distQty_=(abs(stEnty.distQty))

        /* implementing dc moq and factor for the entered qty, 
         * Note: For total store value to respect both supp and dc moq, factor it will be done on calculation button click. */  
        val currIndexArt = ms.xdArtPnl.getCurrentIndexArticle
        /*
         *UFM-571 Order Quantity not getting rounded with respect to the MOQ in Store Panel for BBXD and BBXD-Rush order update...
         * */
        val selFilter = ms.getFilterEntity()
        if(selFilter.get.isNewDist || selFilter.get.isRushUpd || selFilter.get.isBbxdType)
        {
          val dcEnty = currIndexArt.dcEntities.filter(_._dcno==stEnty.dc).head
         /*
          -UFM-745 Failed to update the MOQ respect rounded values in the store panel of BBXD_rush new prcess
           */  
        if (dcEnty.orderFactor && stEnty.distQty > 0) stEnty.distQty_=(getRounded2MOQNew(stEnty.distQty, dcEnty.moq, dcEnty.orderFactor))
        else if (stEnty.distQty > 0 && stEnty.distQty < dcEnty.moq) stEnty.distQty_=(dcEnty.moq)
        else if(stEnty.distQty <= 0) stEnty.distQty_=(0f)  
        }
        else{
        if (currIndexArt.dcOrdFactor && stEnty.distQty > 0) stEnty.distQty_=(getRounded2MOQNew(stEnty.distQty, currIndexArt.dcMoq, currIndexArt.dcOrdFactor))
        else if (stEnty.distQty > 0 && stEnty.distQty < currIndexArt.dcMoq) stEnty.distQty_=(currIndexArt.dcMoq)
        else if(stEnty.distQty <= 0) stEnty.distQty_=(0f) 
        }
        
        /* val currIndexArt = ms.xdArtPnl.getCurrentIndexArticle
        var roundVal = getRounded2DCSuppMOQ(currIndexArt.getRoundParams(currIndexArt.getStoreOrdQty))
        stEnty.distQty_=(stEnty.distQty + (roundVal - currIndexArt.getStoreOrdQty)); stEnty.distQty_=(abs(stEnty.distQty)) */
        
        /* Enable save and clac and set the UPD change type */
        ms.xdBtnPnl.stEnSaveStatus_=(true); ms.xdBtnPnl.stEnCalcStatus_=(true)
        target.add(ms.xdBtnPnl.stwmc)
        stEnty.setChangeType(StateChangeType.UPDATE)
        if (selFilter.get.isRushUpd || selFilter.get.isBbxdType) {
          val storesList = currIndexArt.stores.filterNot(ele => ele.sid == stEnty.sid)
          currIndexArt.stores.clear()
          currIndexArt.stores_=(storesList.+=(stEnty))
        }
        //var curIndex = index + 1 + (globalindex * 1000) +1000
        target.add(textField)
       //target.appendJavaScript("$('input[tabindex=" + (curIndex+ 1) + "]').select();")
      }//end of onUpdate
    })

    /*counter for TabIndex*/
    if (index == 0) {
      globalindex = globalindex + 1;
    }
    textField.add(new AttributeModifier("tabindex", (index + 1 + (globalindex * 1000)) + ""))
    
    if (index + 1 == pageSize) {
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
  } //end of textBox
  
  /**
   * To know whether the selected dc and the current dc is same
   * if selDCNo == None we treated as a selected DC because we need to show it expanded mode
   */
  def isSelectedDC(dcNo: Long, selDCNo: Option[Long]): Boolean = {
    var result: Boolean = false
    if (selDCNo == None) result = true
    else if (selDCNo != None && dcNo == selDCNo.getOrElse(0)) result = true
    result
  } //end of selected DC check.
  
  
  /**
   * To set the promo attibute list.
   */
  def setPromoData(artNo: Int, varNo: Int, bdlNo: Int, ddSid: Date) = {
    storePromoList = new PromotionInfoGlue().getArtStorePromoInfo(new java.sql.Date(ddSid.getTime()), ArtVarGeb(artNo, varNo, bdlNo))
    log.debug("artNo:" + artNo + " varNo:" + varNo + " bdlNo:" + bdlNo + " DelDayFrom:" +  ddSid +  "  RESULT:" + storePromoList)
  }//end of setPromoData
  
  def isInPromotion(promoList:ListBuffer[Int], storeEnt: OMXDStoreEntity):Boolean = (promoList.find(_ == storeEnt.sid) != None )
  
   /**
   * This method will show the store Promo modal window
   */
  def showStoreAdditionalInfoModal(pmInfo: Boolean, target: AjaxRequestTarget, omsdArtEnty: OMXDArticleEntity, omsdStoreEnty: OMXDStoreEntity) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val stAdlInfo = new StoreAdlInfoPanel(splitModal.getContentId, splitModal)
    splitModal.setContent(stAdlInfo)
    val delDay = RootApp.dateFormat.parse(ms.pageParameters.get("paramDelDayFrom").toString)
    val dc = ms.pageParameters.get("paramDc").toString()
    var stAdlInfoParams = StoreAdlParamEntity(omsdArtEnty.avg, omsdArtEnty.artDesc, dc, omsdStoreEnty.sid);
    stAdlInfo.loadAdditionalInfo(pmInfo, stAdlInfoParams, delDay)
    splitModal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {}
    })
    splitModal.setAutoSize(false)
    splitModal.show(target)
  }
  
  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: OMXDStoreEntity, isSplitAllowed:Boolean): MSLabel[T] = {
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
  def getAttributeModifier(entity: OMXDStoreEntity, isSplitAllowed:Boolean): AttributeModifier = {
    var result: AttributeModifier = null
    result = (entity.isIslandSt && isSplitAllowed) match {
      case true => getBlueBoldAttModifier()
      case _    => getDefaultAttModifier()
    } //end of change type check.

    result
  }//end of getAttributeModifier
}//end of StockAssignStorePanel