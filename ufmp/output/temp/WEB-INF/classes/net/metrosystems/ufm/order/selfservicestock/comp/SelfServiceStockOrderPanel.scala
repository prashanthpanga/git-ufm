package net.metrosystems.ufm.order.selfservicestock.comp

import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import scala.collection.JavaConversions.bufferAsJavaList
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.ajax._
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.markup.html._
import scala.collection.mutable._
import org.apache.wicket.model._
import org.apache.wicket.ajax.form._
import org.apache.wicket.markup.repeater.data._
import net.metrosystems.base.web.session._
import net.metrosystems.base.web.component._
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.link._
import net.metrosystems.base.util.UFMLogger._
import org.apache.wicket.markup.repeater._
import net.metrosystems.base.web.component._
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.wmc._
import net.metrosystems.base.web.component.textfield._
import net.metrosystems.base.web.component.label._
import net.metrosystems.ufm.order.selfservicestock.comp._
import net.metrosystems.base.web.model._
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.behavior.AttributeAppender
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.util.UFMUtils
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior

class SelfServiceStockOrderPanel(id: String, var masterList: List[SelfServiceStockOrderArticleEntity], mainPage: SelfServiceStockOrderScreen) extends Panel(id) {
  /** list of records **/
  val _masterList: ListBuffer[SelfServiceStockOrderArticleEntity] = new ListBuffer()
  _masterList.++=:(masterList.sortWith((a, b) => (a.art < b.art)))
  var readOnly = false;


  val session = getSession().asInstanceOf[RootSession]

  val selfServiceStockOrderArtListForm = new Form("selfServiceStockOrderArtListForm")
  add(selfServiceStockOrderArtListForm)
  selfServiceStockOrderArtListForm.setOutputMarkupId(true)
  selfServiceStockOrderArtListForm.setOutputMarkupPlaceholderTag(true)
  var currentArticleListPage: Int = 0

   /* callback Wicket from Javascript after the tab Event on last Textfield ...  */
  val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      log.info("called AbstactDefaultBehavior ... ")
      target.appendJavaScript("$('input[name=next]').click();")
    }
  }
  add(abstrBehave) 
  
  val showData = (!_masterList.isEmpty)
  val mainWMC = new WebMarkupContainer("mainWMC") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showData)
    }
  }

  mainWMC.setOutputMarkupId(true)
  selfServiceStockOrderArtListForm.add(mainWMC)

  //val showData=

  /**
   *  Create a promotional modal window component and add it to the Panel
   */
  var modal = new MSModalWindow("modal")
  selfServiceStockOrderArtListForm.add(modal)

  /* This attribute holds the currently selected article for which the DC information is shown
     By making it an attribute, it is possible to access it also in the DC or Store Panel */
  var selectedSelfServiceStockOrderArticleEntity: SelfServiceStockOrderArticleEntity = _

  /* Set the initial values if required, to any variables */
  doInitialize

  /* Create Header List
   The Header is created by adding AJAX Links to a WebMarkupContainer
   Additionally we add the IDs of the Links to a ListMap
   This ListMap is later used during the population of the data to decide if the column shall be visible or not
   If the Header column is visible then the data column shall also be visible 
   and the other way round.
   */
  var linkMap =LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();

  val SORT_GROUP_LINK = "sortGroupLink"
  mainWMC add createIndicatingAjaxLink(SORT_GROUP_LINK, linkMap)
  
  
   val MERCH_GRP_LINK = "merchandizegroupLnk"
  mainWMC add createIndicatingAjaxLink(MERCH_GRP_LINK, linkMap)
  
  val ARTICLE_NUMBER_LINK = "articleNumberLink"
  mainWMC add createIndicatingAjaxLink(ARTICLE_NUMBER_LINK, linkMap)

  val VARIANT_LINK = "variantLink"
  mainWMC add createIndicatingAjaxLink(VARIANT_LINK, linkMap)
  
  val BUNDLE_LINK = "bundleLink"
  mainWMC add createIndicatingAjaxLink(BUNDLE_LINK, linkMap)

  val SUBSYSTEM_NUMBER_LINK = "subsystemNumberLink"
  mainWMC add createIndicatingAjaxLink(SUBSYSTEM_NUMBER_LINK, linkMap)

  val ARTICLE_DESCRIPTION_LINK = "articleDescriptionLink"
  mainWMC add createIndicatingAjaxLink(ARTICLE_DESCRIPTION_LINK, linkMap)

  val SORT_TEXT_LINK = "sortTextLink"
  mainWMC add createIndicatingAjaxLink(SORT_TEXT_LINK, linkMap)

  val SIZE_TEXT_LINK = "sizeTextLink"
  mainWMC add createIndicatingAjaxLink(SIZE_TEXT_LINK, linkMap)
  
  val CONTENT_BUYING_BUNDLE_LINK = "contentBuyingBundleLink"
  mainWMC add createIndicatingAjaxLink(CONTENT_BUYING_BUNDLE_LINK, linkMap)

  val MOQ_LINK = "moqLink"
  mainWMC add createIndicatingAjaxLink(MOQ_LINK, linkMap)

  val PACKAGING_TYPE_LINK = "packagingTypeLink"
  mainWMC add createIndicatingAjaxLink(PACKAGING_TYPE_LINK, linkMap)

  val AVAILABLE_STOCK_QUANTITY_LINK = "availableStockQuantityLink"
  mainWMC add createIndicatingAjaxLink(AVAILABLE_STOCK_QUANTITY_LINK, linkMap)

  val ORDER_QUANTITY_LINK = "orderQuantityLink"
  mainWMC add createIndicatingAjaxLink(ORDER_QUANTITY_LINK, linkMap)
  
  val DC_NUMBER_LINK = "dcNumberLink"
  mainWMC add createIndicatingAjaxLink(DC_NUMBER_LINK, linkMap)
  
  val DC_NAME_LINK = "dcNameLink"
  mainWMC add createIndicatingAjaxLink(DC_NAME_LINK, linkMap)
  
  val SALES_ORDER_NUMBER_LINK = "salesOrderNumberLink"
  mainWMC add createIndicatingAjaxLink(SALES_ORDER_NUMBER_LINK, linkMap)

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
          case (ARTICLE_NUMBER_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => a1.art < a2.art
          case (ARTICLE_NUMBER_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => a1.art > a2.art
          case ("merchandizegroupLnk") if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,mainPage.comsOrdNUm) == 0 ) if (a1.avg.compareTo(a2.avg)<0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,mainPage.comsOrdNUm) < 0) true
            else  false
            

           case ("merchandizegroupLnk") => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,mainPage.comsOrdNUm) == 0 ) if (a1.avg.compareTo(a2.avg)>0) true else false
            else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,mainPage.comsOrdNUm) > 0) true
            else false
          
          
          case (ARTICLE_DESCRIPTION_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.articleDescription < a2.articleDescription)
          case (ARTICLE_DESCRIPTION_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.articleDescription > a2.articleDescription)

          case (VARIANT_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.variant < a2.variant)
          case (VARIANT_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.variant > a2.variant)

          case (SORT_GROUP_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.sortGroupNumber < a2.sortGroupNumber)
          case (SORT_GROUP_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.sortGroupNumber > a2.sortGroupNumber)

          case (SORT_TEXT_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.sortText == null || (a2.sortText != null && (a1.sortText < a2.sortText)))
          case (SORT_TEXT_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => !(a1.sortText == null || (a2.sortText != null && (a1.sortText < a2.sortText)))

          case (SIZE_TEXT_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.sizeText == null || (a2.sizeText != null && (a1.sizeText < a2.sizeText)))
          case (SIZE_TEXT_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => !(a1.sizeText == null || (a2.sizeText != null && (a1.sizeText < a2.sizeText)))

          case (SUBSYSTEM_NUMBER_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.subSysNo < a2.subSysNo)
          case (SUBSYSTEM_NUMBER_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.subSysNo > a2.subSysNo)

          case (CONTENT_BUYING_BUNDLE_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.cbb < a2.cbb)
          case (CONTENT_BUYING_BUNDLE_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.cbb > a2.cbb)

          case (AVAILABLE_STOCK_QUANTITY_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.availableQuantity < a2.availableQuantity)
          case (AVAILABLE_STOCK_QUANTITY_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.availableQuantity > a2.availableQuantity)

          case (MOQ_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.moq < a2.moq)
          case (MOQ_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.moq > a2.moq)

          case (ORDER_QUANTITY_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.orderQuantity < a2.orderQuantity)
          case (ORDER_QUANTITY_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.orderQuantity > a2.orderQuantity)
          
          case (DC_NUMBER_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => a1.dcNumber < a2.dcNumber
          case (DC_NUMBER_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => a1.dcNumber > a2.dcNumber
          
          case (DC_NAME_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.dcName < a2.dcName)
          case (DC_NAME_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.dcName > a2.dcName)
          
          case (PACKAGING_TYPE_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => (a1.packagingType == null || (a2.packagingType != null && (a1.packagingType < a2.packagingType)))
          case (PACKAGING_TYPE_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => !(a1.packagingType == null || (a2.packagingType != null && (a1.packagingType < a2.packagingType)))
          
          case (BUNDLE_LINK) if ascendingSort => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => a1.gebi < a2.gebi
          case (BUNDLE_LINK) => (a1: SelfServiceStockOrderArticleEntity, a2: SelfServiceStockOrderArticleEntity) => a1.gebi > a2.gebi

        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))

        /* now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
        mainWMC.addOrReplace(selfServiceStockOrderArticleEntityListDataView)

        /* tell the AJAX request target to render the container anew */
        target.add(mainWMC)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

      //to set user preferred column in panel 
    mainPage.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)
   
    msiAjaxLink.setOutputMarkupId(true)
    if((id.equals(AVAILABLE_STOCK_QUANTITY_LINK) && mainPage.selfServiceStockOrderCriteria.isHistoryMode) ||
        id.equals(SALES_ORDER_NUMBER_LINK) && !mainPage.selfServiceStockOrderCriteria.isHistoryMode) {
      msiAjaxLink.setVisible(false)
    } else {
      linkMap += (id -> msiAjaxLink)
    }
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  /* To create the article list data view */
  var listDataView = new ListDataProvider[SelfServiceStockOrderArticleEntity](_masterList)
  var pageSize = 20
  var selfServiceStockOrderArticleEntityListDataView = new DataView[SelfServiceStockOrderArticleEntity]("selfServiceStockOrdersList", listDataView) {
    val serialVersionUID = 1L
    //add(new setTabFocusOnLoad())

    def intConverter(s: String) = {

      if (Option(s) != None) Option(s.toInt) else None
    }

    @Override
    def populateItem(item: Item[SelfServiceStockOrderArticleEntity]) {
      /* Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedSelfServiceStockOrderArticleEntity)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      wmc.setOutputMarkupId(true)
      item add wmc

      val SelfServiceStockOrderArticleEntity = item.getModelObject()

      wmc.add(new MSLabel("sortGroup", VarModel(if(SelfServiceStockOrderArticleEntity.sortGroupNumber==0)"" else SelfServiceStockOrderArticleEntity.sortGroupNumber)).setVisible(linkMap.get(SORT_GROUP_LINK).get.isVisible))

      wmc.add(new MSLabel("merchGrp", VarModel(SelfServiceStockOrderArticleEntity.merchGrp)).setVisible(linkMap.get(MERCH_GRP_LINK).get.isVisible))

      wmc.add(new MSLabel("sortText", VarModel(SelfServiceStockOrderArticleEntity.sortText)).setVisible(linkMap.get(SORT_TEXT_LINK).get.isVisible))

      wmc.add(new MSLabel("sizeText", VarModel(SelfServiceStockOrderArticleEntity.sizeText)).setVisible(linkMap.get(SIZE_TEXT_LINK).get.isVisible))

      wmc.add(new MSLabel("articleNumber", VarModel(SelfServiceStockOrderArticleEntity.art)).setVisible(linkMap.get(ARTICLE_NUMBER_LINK).get.isVisible))

      wmc.add(new MSLabel("variant", VarModel(SelfServiceStockOrderArticleEntity.variant)).setVisible(linkMap.get(VARIANT_LINK).get.isVisible))

      wmc.add(new MSLabel("bundle", VarModel(SelfServiceStockOrderArticleEntity.gebi)).setVisible(linkMap.get(BUNDLE_LINK).get.isVisible))

      wmc.add(new MSLabel("subsystemNumber", VarModel(if(SelfServiceStockOrderArticleEntity.subSysNo==0)"" else SelfServiceStockOrderArticleEntity.subSysNo)).setVisible(linkMap.get(SUBSYSTEM_NUMBER_LINK).get.isVisible))

      wmc.add(new MSLabel("description", VarModel(SelfServiceStockOrderArticleEntity.articleDescription)).setVisible(linkMap.get(ARTICLE_DESCRIPTION_LINK).get.isVisible))

      wmc.add(new MSLabel("contentBuyingBundle", VarModel(SelfServiceStockOrderArticleEntity.cbb)).setVisible(linkMap.get(CONTENT_BUYING_BUNDLE_LINK).get.isVisible))

      wmc.add(new MSLabel("moq", VarModel(SelfServiceStockOrderArticleEntity.moq)).setVisible(linkMap.get(MOQ_LINK).get.isVisible))
      wmc.add(new MSCheckBox("moqFactor", VarModel(SelfServiceStockOrderArticleEntity.ordFactor)).setVisible(linkMap.get(MOQ_LINK).get.isVisible))

      wmc.add(new MSLabel("packagingType", VarModel(SelfServiceStockOrderArticleEntity.packagingType)).setVisible(linkMap.get(PACKAGING_TYPE_LINK).get.isVisible))
      
      wmc.add(new MSLabel("availableStockQuantity",VarModel(SelfServiceStockOrderArticleEntity.availableQuantity)).
          setVisible(!mainPage.selfServiceStockOrderCriteria.isHistoryMode && linkMap.get(AVAILABLE_STOCK_QUANTITY_LINK).get.isVisible))

      /*
      
      wmc.add(new MSLabel("deliveryDay", VarModel(SelfServiceStockOrderArticleEntity.deliveryDay)).setVisible(linkMap.get(DELIVERY_DAY_LINK).get.isVisible))
      */
          
      var varModelOrderQuantity = VarModel(SelfServiceStockOrderArticleEntity.orderQuantity, SelfServiceStockOrderArticleEntity.setOrderQuantity)
      var textQuantityField =createTextField("orderQuantity", varModelOrderQuantity,wmc, SelfServiceStockOrderArticleEntity, item, item.getIndex())
      
      wmc.add(textQuantityField.setVisible(linkMap.get(ORDER_QUANTITY_LINK).get.isVisible))
      
      wmc.add(new MSLabel("dcNumber", VarModel(SelfServiceStockOrderArticleEntity.dcNumber)).setVisible(linkMap.get(DC_NUMBER_LINK).get.isVisible))
      
      wmc.add(new MSLabel("dcName", VarModel(SelfServiceStockOrderArticleEntity.dcName)).setVisible(linkMap.get(DC_NAME_LINK).get.isVisible))
      
      wmc.add(new MSLabel("salesOrderNumber",VarModel(SelfServiceStockOrderArticleEntity.salesOrderNumber)).
          setVisible(mainPage.selfServiceStockOrderCriteria.isHistoryMode && linkMap.get(SALES_ORDER_NUMBER_LINK).get.isVisible))
          
      item add wmc

    } //end of populateItem
  } //end of art list DataView object
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  selfServiceStockOrderArticleEntityListDataView.setItemsPerPage(pageSize)
 
  //end of createDataView  
  mainWMC.add(selfServiceStockOrderArticleEntityListDataView)
  mainWMC.add(new TableClickSelectionBehavior("#pageList"))
  mainWMC.add(new TableHighlightBehavior("#pageList"))

  /**
   * Respond on button panel ArtDC view refresh button
   * To refresh/sync the data with DB, unsaved changes are lost
   */
  def doRefresh(target: AjaxRequestTarget, artList: List[SelfServiceStockOrderArticleEntity]) {
    log.debug("Start art dc refresh")
    _masterList.clear
    _masterList.appendAll(artList.sortWith((a, b) => (a.art < b.art)))
    doInitialize
    target.appendJavaScript("document.getElementsByName('first')[0].click();$('input.[tabIndex=1]').select();")
    target.add(mainWMC)
    //target.appendJavaScript("document.getElementsByName('first')[0].click();$('input.[tabIndex=1').select();")

  } //end of doRefresh

  /** Adding the article list pager */
  var selfServiceStockPager = new MSPagingNavigatorWithSizeControl("pager", selfServiceStockOrderArticleEntityListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible(), 
    (c: AjaxLink[String], s: Boolean) => 
       {
      /*  When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time.  */
     mainPage.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      doInitialize
      target add mainWMC
      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  }
  mainWMC.add(selfServiceStockPager)

  /**
   * For any initialization operations.
   */
  def doInitialize = {
    quantityTabIndex = 0
    if (_masterList.size > 0) {
      selectedSelfServiceStockOrderArticleEntity = _masterList.head
    } //end of size check.
  } //end of doInitialize
  /**
   * To know whether any article is added or updated in the list
   */
  def isArticleListChanged(): Boolean = {

    _masterList.filter(SelfServiceStockOrderArticleEntity => {
      SelfServiceStockOrderArticleEntity.getChangeType == StateChangeType.ADD || SelfServiceStockOrderArticleEntity.getChangeType == StateChangeType.UPDATE
    }).size > 0
  }
  /**
   *  Refresh main webmarkup container
   */
  def refreshMainWMC(target: AjaxRequestTarget) {
    target.add(mainWMC)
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
   * This method creates an ajax enabled input field
   */
  
  
  
  def createTextField[T](markupid: String, model: IModel[T], container: WebMarkupContainer
      , selfServiceStockOrderArticleEntity: SelfServiceStockOrderArticleEntity, item: Item[SelfServiceStockOrderArticleEntity], index: Int): MSRichGenTextField[T] = {
    val textField = MSRichGenTextField(markupid, model, container)
    (MSCompSettings(() => linkMap.get(ORDER_QUANTITY_LINK).get.isVisible, () => !mainPage.selfServiceStockOrderCriteria.isHistoryMode && !readOnly))
    
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        mainPage.removeMsg(target)
        mainPage.buttonPanel.setRelease1BtnStatus(true, target)
        
        if(selfServiceStockOrderArticleEntity.orderQuantity > selfServiceStockOrderArticleEntity.availableQuantity) {
          selfServiceStockOrderArticleEntity.setOrderQuantity(selfServiceStockOrderArticleEntity.availableQuantity)
        } else {
          if (selfServiceStockOrderArticleEntity.ordFactor && selfServiceStockOrderArticleEntity.orderQuantity > 0) {
            val resultMoq = getRounded2MOQ(selfServiceStockOrderArticleEntity.orderQuantity, selfServiceStockOrderArticleEntity.moq, selfServiceStockOrderArticleEntity.ordFactor)
    		selfServiceStockOrderArticleEntity.setOrderQuantity(resultMoq)
          } else {
            if (selfServiceStockOrderArticleEntity.orderQuantity > 0 && selfServiceStockOrderArticleEntity.orderQuantity <= selfServiceStockOrderArticleEntity.moq) {
              selfServiceStockOrderArticleEntity.setOrderQuantity(selfServiceStockOrderArticleEntity.moq)
            } else {
              val qty1 = getOneDicimal(selfServiceStockOrderArticleEntity.orderQuantity);
              selfServiceStockOrderArticleEntity.setOrderQuantity(qty1)
            }
          }
        }
      
        if(selfServiceStockOrderArticleEntity.orderQuantity < 0) {
          selfServiceStockOrderArticleEntity.setOrderQuantity(0)
        }
        textField.add(new AttributeModifier("style", "background-color:#FFFFFF;"))
        target.add(textField)
      }
    
    })
    if(selfServiceStockOrderArticleEntity.orderQuantity > selfServiceStockOrderArticleEntity.availableQuantity &&
        !mainPage.selfServiceStockOrderCriteria.isHistoryMode && !readOnly) {
      textField.add(new AttributeModifier("style", "background-color:#FFAAAA;"))
    }
    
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
  } //end of createTextField    
  
  /**
   * Generate Tab Index sequences
   */
  var quantityTabIndex = 0;
  /**
   * Generate Tab Index sequences
   */
  def generateQuantityTabIndex(): Int = {
    quantityTabIndex = quantityTabIndex + 1
    quantityTabIndex
  } //end of generateTabIndex

  /**
   * To set the black color font.
   */
  def getBlackAttModifier(): AttributeModifier = {
    var style = "color:black;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getBlackAttModifier

  /**
   * To set the red color font.
   */
  def getRedAtModifier(): AttributeModifier = {
    var style = "color:red;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getRedAttModifier
}//end of class.  
  
