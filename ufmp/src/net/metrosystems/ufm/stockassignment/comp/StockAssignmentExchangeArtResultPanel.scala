package net.metrosystems.ufm.stockassignment.comp

import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.label.MSLabel
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.html.navigation.paging.PagingNavigator
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.form.Button
import org.apache.wicket.markup.html.panel.FeedbackPanel
import scala.collection.JavaConversions._
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.orderschema.osdefinition.entity.OsDetailsArticleEntity
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.stockassignment.entity.StockAssignExchangeArtEntity
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.stockassignment.entity.StockAssignmentArticleGlue
import net.metrosystems.ufm.stockassignment.entity.StockAssignArtDcStGlue
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.panel.CSSFeedbackPanel
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.ufm.stockassignment.entity.StockAssignArticleEntity
import net.metrosystems.base.util.UFMLogger
import StockAssignmentExchangeArtResultPanel.log
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.ajax.attributes.AjaxCallListener
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.component.util.MSUpdateAttribs
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import scala.math._
import net.metrosystems.base.web.RootApp



object StockAssignmentExchangeArtResultPanel {
	val log = UFMLogger.namedLog(classOf[StockAssignmentExchangeArtResultPanel].getCanonicalName())	
}

class StockAssignmentExchangeArtResultPanel(id: String, var exArtList: List[StockAssignExchangeArtEntity], mainPage:StockAssignmentScreen) extends Panel(id) {

  var selectedRow: StockAssignExchangeArtEntity = null
  val articleGlue = new StockAssignmentArticleGlue()
  val artDcStGlue = new StockAssignArtDcStGlue()
  val selectedART = mainPage.stockAssignArtList.selectedArticle
  var remWishQty =mainPage.stockAssignArtList.selectedArticle.wishQty
  val boxCal = if(selectedART.boxDisplay && selectedART.dcEntities.head.orderFactor ==true && selectedART.kgPiece ==1)true  else false
  if(selectedART.boxDisplay && selectedART.dcEntities.head.orderFactor ==true && selectedART.kgPiece ==1){
         remWishQty = remWishQty / selectedART.dcEntities.head.moq
  }
  val session = getSession().asInstanceOf[RootSession]
  var errorBlurCounter = 0
  var errMsg = ""
  
  var pageSize = 8
  var tabIndex = 10000 //Initialize the starting number
  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1

  val saExchangeArticleResultForm = new Form("saExchangeArticleResultForm")
  this add (saExchangeArticleResultForm)
  saExchangeArticleResultForm.setOutputMarkupId(true)
  
  /* Container to hold the button components for Article and Dc block */
  val btnwmc = new WebMarkupContainer("btnwmc") 
    
  btnwmc.setOutputMarkupId(true)
  btnwmc.setOutputMarkupPlaceholderTag(true)
  saExchangeArticleResultForm.add(btnwmc)

  val mainwmc = new WebMarkupContainer("maingroupwmc")
  mainwmc.setOutputMarkupId(true)
  saExchangeArticleResultForm.add(mainwmc)

  var _masterList: ListBuffer[StockAssignExchangeArtEntity] = new ListBuffer()
  /* Sort the master list articles in ascending order */
  var tampexArtList: ListBuffer[StockAssignExchangeArtEntity]= new ListBuffer()                              //UFM-844
  val wishDCList = mainPage.stockAssignArtList.selectedArticle.dcEntities.filter(_.wishQty > 0).map(_.dcno)  //UFM-844
  tampexArtList.appendAll(exArtList.filter {ele =>(wishDCList.contains(ele.dcEntity.dcNr))})                 //UFM-844
  _masterList.++=:(tampexArtList.sortWith((a, b) => (a.dcEntity.dcNr  < b.dcEntity.dcNr)))                   //UFM-844
	//_masterList.++=:(exArtList.sortWith((a, b) => (a.dcEntity.dcNr  < b.dcEntity.dcNr))) // ufm-769
  
  
  // create Header Information
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  var isAllSelected = false
/*  MSAjaxCheckBox("headcheck", VarModel(isAllSelected,
    (bool: Boolean) => {
      isAllSelected_=(bool);
      //      isAllSelected = !isAllSelected;
      exArtList.foreach(_.selected_=(isAllSelected))
    }),
    (target: AjaxRequestTarget) => { println("headcheck" + isAllSelected); target add mainwmc },
    mainwmc)
*/
  
  mainwmc add createIndicatingAjaxLink("sortgroupLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bundleNumberLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("subsysNumberLink", linkMap)
  mainwmc add createIndicatingAjaxLink("sortTextLink", linkMap)
  var sizetext=createIndicatingAjaxLink("sizeTextLink", linkMap)
  mainwmc add sizetext
  if(RootApp.sortFullTextCheck(mainPage.getSelFilterEntity().puar.toInt)!= null){
    sizetext.setVisible(false)
  }
  mainwmc add createIndicatingAjaxLink("contentBuyingBundleLink", linkMap)
  
  mainwmc add createIndicatingAjaxLink("articleDescriptionLnk", linkMap)
  

  mainwmc add createIndicatingAjaxLink("dcNrLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("dcMoqLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("storeQuantity", linkMap)
  mainwmc add createIndicatingAjaxLink("avlStockLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("allocatedStockLnk", linkMap)
  
  mainwmc add createIndicatingAjaxLink("oldestDelDayLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable{
      def onClick(target: AjaxRequestTarget) {

        /* Clear the master list */
        exArtList = Nil; exArtList.++=(_masterList.toList);
        _masterList.clear();

        /* prepend the newly added articles to the existing master list */
        /* Sorting shall be done for any of the other columns 
           First clear the current list */
        /* _masterList.clear(); */

        var sortingAlg = this.getId() match {
          
          case ("sortgroupLnk") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.sortGrpNr < a2.sortGrpNr) true else false
          case ("sortgroupLnk") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.sortGrpNr > a2.sortGrpNr) true else false
          
          
          case ("artnoLnk") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.art_no < a2.art_no) true else false
          case ("artnoLnk") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.art_no > a2.art_no) true else false
         
          case ("varnoLnk") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.varnr < a2.varnr) true else false
          case ("varnoLnk") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.varnr > a2.varnr) true else false
         
          case ("bundleNumberLnk") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.gebi_nr < a2.gebi_nr) true else false
          case ("bundleNumberLnk") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.gebi_nr > a2.gebi_nr) true else false
          
          case ("subsysNumberLink") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.subsysNumber < a2.subsysNumber) true else false
          case ("subsysNumberLink") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.subsysNumber > a2.subsysNumber) true else false
          
          case ("sortTextLink") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) =>if(a1.sorten_text==null) false else if(a2.sorten_text==null) true else (a1.sorten_text < a2.sorten_text) 
          case ("sortTextLink") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if(a1.sorten_text==null) true else if(a2.sorten_text==null) false else  (a1.sorten_text > a2.sorten_text) 
          
          case ("sizeTextLink") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if(a1.sizeText==null) false else if(a2.sizeText==null) true else (a1.sizeText < a2.sizeText)
          case ("sizeTextLink") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if(a1.sizeText==null) true else if(a2.sizeText==null) false else  (a1.sizeText > a2.sizeText)
          
          case ("contentBuyingBundleLink") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.contentBuyingBundle < a2.contentBuyingBundle) true else false
          case ("contentBuyingBundleLink") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.contentBuyingBundle > a2.contentBuyingBundle) true else false
          
          

          case ("articleDescriptionLnk") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.art_bez < a2.art_bez) true else false
          case ("articleDescriptionLnk") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.art_bez > a2.art_bez) true else false
          
          
          case ("dcNrLnk") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.dcEntity.dcNr < a1.dcEntity.dcNr) true else false
          case ("dcNrLnk") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.dcEntity.dcNr > a1.dcEntity.dcNr) true else false
        

          case ("dcMoqLnk") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.dcmoq < a2.dcmoq) true else false
          case ("dcMoqLnk") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.dcmoq > a2.dcmoq) true else false
          
          case ("storeQuantity") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.stWish < a2.stWish) true else false
          case ("storeQuantity") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.stWish > a2.stWish) true else false
          
          
          case ("avlStockLnk") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.availableStock < a2.availableStock) true else false
          case ("avlStockLnk") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.availableStock > a2.availableStock) true else false

          
          case ("allocatedStockLnk") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.allocatedStock < a2.allocatedStock) true else false
          case ("allocatedStockLnk") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => if (a1.allocatedStock > a2.allocatedStock) true else false

          case ("oldestDelDayLnk") if ascendingSort => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => {
        	  if (a1.oldestDelDay == null) false else if (a2.oldestDelDay == null) true else if ((a1.oldestDelDay).before(a2.oldestDelDay) ) true else false            
          }
          case ("oldestDelDayLnk") => (a1: StockAssignExchangeArtEntity, a2: StockAssignExchangeArtEntity) => { 
            if (a1.oldestDelDay == null) true else if (a2.oldestDelDay == null) false else if ((a1.oldestDelDay).after(a2.oldestDelDay) ) true else false
          }          
          
          
          
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(exArtList.sortWith(sortingAlg))

        /* now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
        //        mainwmc.addOrReplace(osGroupListDataView)

        /* tell the AJAX request target to render the container anew */
        target.add(mainwmc)
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  var ldv = new ListDataProvider[StockAssignExchangeArtEntity](_masterList)

  //start of ListView
  val listview = new DataView[StockAssignExchangeArtEntity]("listview", ldv, pageSize) {
    val serialVersionUID = 1L

    @Override
    def populateItem(item: Item[StockAssignExchangeArtEntity]) {
        /* Reassign the page size, if user changes the page size */
        var isPageChanged = false
        var itemsPerPage = getItemsPerPage
        if (pageSize != itemsPerPage) {
          isPageChanged = true
          pageSize = itemsPerPage.toInt
        } //end of page size change check.

      /* This WebMarkupContainer will hold a master record and all of the detail records
	         this is necessary if one needs to do something which shall effect a master record 
	     and all its detail records e.g. even/odd colorscheme
	  */
      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedRow)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      wmc.setOutputMarkupId(true)
      item add wmc

      val artsearch = item.getModelObject()
      //      MSAjaxCheckBox("check", VarModel(artsearch.selected, artsearch.selected_=),
      //        (target: AjaxRequestTarget) => { println("check") }, wmc)
/*      MSAjaxCheckBox("check", VarModel(artsearch.selected, artsearch.selected_=),
        (target: AjaxRequestTarget) => { 
          setSelectedParentObject(artsearch)
          selectedRow.setChangeType(StateChangeType.ADD)}, wmc){
    	MSCompSettings(()=>true,()=>{!mainPage.isHistoryData})
      } */
       
      wmc add (MSLabel("sortgroup", VarModel(if(artsearch.sortGrpNr != 0)artsearch.sortGrpNr.toString() else "")).setVisible(linkMap.get("sortgroupLnk").get.isVisible))
      wmc add (MSLabel("artno", VarModel(artsearch.art_no.toString())).setVisible(linkMap.get("artnoLnk").get.isVisible))
      wmc add (MSLabel("var-no", VarModel(artsearch.varnr.toString())).setVisible(linkMap.get("varnoLnk").get.isVisible))
      wmc add (MSLabel("bdle", VarModel(artsearch.gebi_nr.toString())).setVisible(linkMap.get("bundleNumberLnk").get.isVisible))
      wmc add (MSLabel("subsysNumber",VarModel(artsearch.subsysNumber.toString)).setVisible(linkMap.get("subsysNumberLink").get.isVisible))
      
      if(RootApp.sortFullTextCheck(mainPage.getSelFilterEntity().puar.toInt)!= null){
        val sortText = if (artsearch.fullsortText != null) artsearch.fullsortText else ""
        wmc add (MSLabel("sortText",VarModel(if(sortText.size<=18){
                        sortText}
                      else{
                       sortText.substring(0,18)})).setVisible(linkMap.get("sortTextLink").get.isVisible)).add(new AttributeModifier("title", sortText))
        sizetext.setVisible(false)
        var sizeTextMSCSettings = MSCompSettings(()=>false)
        wmc add (MSLabel("sizeText",VarModel(artsearch.sizeText))(sizeTextMSCSettings))
      } 
      else{
      wmc add (MSLabel("sortText",VarModel(artsearch.sorten_text)).setVisible(linkMap.get("sortTextLink").get.isVisible))
      wmc add (MSLabel("sizeText",VarModel(artsearch.sizeText)).setVisible(linkMap.get("sizeTextLink").get.isVisible))
      }
      wmc add (MSLabel("contentBuyingBundle",VarModel(artsearch.contentBuyingBundle)).setVisible(linkMap.get("contentBuyingBundleLink").get.isVisible))
      wmc add (MSLabel("artdesc", VarModel(if(artsearch.art_bez.size<14){
									    	artsearch.art_bez}
									    else{
									    	artsearch.art_bez.substring(0,14)
									    })).add(new AttributeModifier("title", artsearch.art_bez)).setVisible(linkMap.get("articleDescriptionLnk").get.isVisible))
      

      wmc.add(new MSLabel("dcNr", VarModel(artsearch.dcEntity.dcNr)).setVisible(linkMap.get("dcNrLnk").get.isVisible))
      wmc.add(new MSLabel("dcMoq", VarModel(artsearch.dcmoq)).setVisible(linkMap.get("dcMoqLnk").get.isVisible))
      wmc.add(new MSCheckBox("dcMoqFactor", VarModel(artsearch.dcMoqFactor,artsearch.dcMoqFactor_=)){
    	MSCompSettings(()=>linkMap.get("dcMoqLnk").get.isVisible,()=>false)
      }.setVisible(linkMap.get("dcMoqLnk").get.isVisible))
      
      var wishQty =0f
        
        val selectedArt =mainPage.stockAssignArtList.selectedArticle
        val dcMoq = artsearch.dcmoq
        
        if(selectedArt.boxDisplay && artsearch.dcMoqFactor ==true && artsearch.kgPiece ==1){
         
        artsearch.tempAllocatedStock_=(artsearch.allocatedStock/dcMoq)
        artsearch.allocatedStock = artsearch.allocatedStock
      }
      else{
        wishQty = artsearch.stWish
        artsearch.allocatedStock = artsearch.allocatedStock
        artsearch.tempAllocatedStock_=(artsearch.allocatedStock)
      }

      wmc add (MSLabel("exStWishQty", VarModel(wishQty)).setVisible(linkMap.get("storeQuantity").get.isVisible))      
      wmc add (MSLabel("availablestock", VarModel(artsearch.availableStock)).setVisible(linkMap.get("avlStockLnk").get.isVisible))      
      
      val getAllocateStockModel={
        
        if(selectedArt.boxDisplay && artsearch.dcMoqFactor ==true && artsearch.kgPiece ==1) VarModel(artsearch.tempAllocatedStock, artsearch.tempAllocatedStock_=)
          else VarModel(artsearch.allocatedStock, artsearch.allocatedStock_=)
      }
       var vModelAssignedStock = getAllocateStockModel
      var txtAssignedStock = createTextField("allocatedstock", vModelAssignedStock,wmc,artsearch,selectedArt.boxDisplay)
      
        val disDelDay:String = if( artsearch.oldestDelDay != null )   session.dateFormat.format(artsearch.oldestDelDay) else ""
        wmc.add(new MSLabel("oldestDelDay", VarModel(disDelDay)).setVisible(linkMap.get("oldestDelDayLnk").get.isVisible))

      
      
    }
  }
      /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  listview.setItemsPerPage(pageSize)
  mainwmc.add(listview)

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", listview, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable ) => c.getId(),
    (c: AjaxLink[String] ) => c.isVisible, 
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      doInitialize
      target add mainwmc
    } //end of onAjaxEvent 
  }//end of pager 
  artListPager.colSelectLnk.setVisibilityAllowed(false)
  mainwmc.add(artListPager)

  def setSelectionData(item: Item[StockAssignExchangeArtEntity]) = {
    selectedRow = item.getModelObject()
    currArtOnPaginatorIndex = item.getIndex() + 1
    currArtIndex = _masterList.indexOf(selectedRow)
  }

  def doInitialize = {
    try {
      tabIndex = 10000
      if (_masterList.size > 0) {
        selectedRow = _masterList.head
        currArtIndex = _masterList.indexOf(selectedRow)
      } //end of size check.

      /* To initiate the article title for store panel header */
      //storeArtTile = setArticleTitleInfo(selectedArticle)
    } catch {
      case e: Exception => log.error(" Aricle list initialization failed:" ,e)
    }
  } //end of doInitialize

  def setSelectedParentObject(selVO: StockAssignExchangeArtEntity): Unit = selectedRow = selVO
  
   var okSubmitLink = MSAjaxSubmitLink("ok",saExchangeArticleResultForm,
       (target: AjaxRequestTarget, form: Form[_]) => {
	    	onExecute(target)
	    	},
    (target: AjaxRequestTarget, form: Form[_]) => {})//end of okSubmitLink

  /*
  var cancelSubmitLink = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
        	//mainPage.artSearch.articleSPanel.isArticleBlockVisible=false
        	mainPage.onAbortSearch(target)
         },
    (target: AjaxRequestTarget) => {})
    
 */
  
  var cancelSubmitLink = new MSAjaxLink[Boolean]("cancel") {
      override val ajaxSettings = new MSAjaxSettings(){
	  var compSet: MSCompSettings = MSCompSettings(() => true, () => true)
	  val aclList: ListBuffer[AjaxCallListener]  =  ListBuffer[AjaxCallListener](BlockingAjaxCallListener())
	  val updateAjaxAttrbutesFct: (AjaxRequestAttributes) => AjaxRequestAttributes = (AjaxRequestAttributes) => {new AjaxRequestAttributes() }
   
  }
   def onClick(target: AjaxRequestTarget) {
      mainPage.onAbortSearch(target)
    }
    def onError(target: AjaxRequestTarget) {}
  }    
    
         
  
  var remWish = MSLabel("remWish", VarModel(remWishQty))
  remWish.setOutputMarkupId(true)

  
  /**
   * Add the exchangeable articles  to the main list
   */
  def onExecute = (target: AjaxRequestTarget) => {
    try {
      val liSelArticles = getSelectedArticles.toList      
      
      val artStr = liSelArticles.map(ele=>ele.art_no).mkString(",")
      
      val exNTSAArt = ListBuffer().++=(artDcStGlue.getArtDcStList(mainPage.getSelFilterEntity(),null,artStr).values)
      
      val noTidArt = for (l1 <- liSelArticles if (exNTSAArt.filter(_.avg == l1.avg) == Nil) )yield l1
    	  					
      val exSAArticles =  ListBuffer().++=(artDcStGlue.getExchangeArtDcStList(noTidArt, mainPage.getSelFilterEntity()).values)
      
      var finalList =(exNTSAArt).++=(exSAArticles)

      
      liSelArticles.foreach(selArticle => {
        finalList.foreach(saArticle => {
          if (selArticle.avg == saArticle.avg) {
            saArticle.dcEntities.foreach(saDc => {
              if ( saDc.dcno == selArticle.dcEntity.dcNr )  saDc.exDCAllocate_=(selArticle.allocatedStock) 
            })
          }
        }) // end of saArticle
      }) // end of selArticle
      
      /* prepare exchangeable article list for allocated qty  greater than zero */
      //val liSAArt = exchangeSAArticles.filter(_.exAllocate > 0)
      var liSAArt = new ListBuffer[StockAssignArticleEntity]()
      finalList.foreach(ele => {
        var blnExDCAllocate = false
        ele.dcEntities.foreach(deEle => {
          if ( deEle.exDCAllocate > 0)  blnExDCAllocate = true 
        })
        if (blnExDCAllocate) liSAArt.append(ele) 
      })
      liSAArt.toList.foreach(ele => ele.evaluateCalcFields())
      
      mainPage.addExchangeArticles(liSAArt, target,boxCal=boxCal, isArtExchange =true)	//UFM-1011
      mainPage.modal.close(target)
      /* if any msg exists in the feed back panel ,remove it  */
      mainPage.removeMsg(target)
      _masterList.clear()
    } catch {
      case e: Throwable => log.debug("",e)
    }
  } 
  
  btnwmc.add(okSubmitLink)
  btnwmc.add(cancelSubmitLink)
  
  saExchangeArticleResultForm.add(remWish)
    
  /** To get the list of selected articles */
  def getSelectedArticles: ListBuffer[StockAssignExchangeArtEntity] = _masterList.filter(_.allocatedStock > 0f)
  
  /** 
   * This method creates an ajax enabled input field 
   */
  def createTextField(markupid: String, model: IModel[Float], container: WebMarkupContainer,saeae: StockAssignExchangeArtEntity, boxDispaly:Boolean = false ): MSRichFloatTextField = {
   /*  QC21211 - fix : MSRichGenTextField is replaced with MSRichFloatTextField
    * val textField = MSRichGenTextField(markupid, model,container,true){
    * 
    * 
    */
    val wishDCLi = mainPage.stockAssignArtList.selectedArticle.dcEntities.filter(_.wishQty > 0).map(_.dcno)
    
     val textField = MSRichFloatTextField(markupid, model,container,2,true){
    	MSCompSettings(()=>linkMap.get("allocatedStockLnk").get.isVisible,()=>(!mainPage.isHistoryData && wishDCLi.contains(saeae.dcEntity.dcNr)) )
      } 
      textField.add(new AttributeModifier("tabindex", generateTabIndex() + ""))

      textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {

        def onUpdate(target: AjaxRequestTarget) {

        val selectedArtKgArt = if (selectedART.dcEntities.head.orderFactor && boxDispaly && selectedART.kgPiece == 1) true else false
        /* if any msg exists in the feed back panel ,remove it  */
        mainPage.removeMsg(target)
        /* initial setting of allocated stk from temp allocated stk based on order factor checks */
        if (boxDispaly && saeae.kgPiece == 1 && saeae.dcMoqFactor) {
          saeae.tempAllocatedStock_=(Math.ceil(saeae.tempAllocatedStock).toFloat)
          saeae.allocatedStock = saeae.tempAllocatedStock * saeae.dcmoq
        } else if (selectedArtKgArt && saeae.kgPiece == 1 && saeae.dcMoqFactor == false && saeae.contentBuyingBundle ==1 ) {
          //  saeae.tempAllocatedStock_=(Math.ceil(saeae.tempAllocatedStock).toFloat)
          val resultMoq = UFMUtils.getRounded2MOQ(saeae.allocatedStock, selectedART.dcEntities.head.moq, true)
          saeae.allocatedStock = resultMoq

        }

        /*
	   * implementing moq factor for the entered Qty 
	   */
        if (saeae.dcMoqFactor && saeae.allocatedStock > 0) {
          val resultMoq = UFMUtils.getRounded2MOQ(saeae.allocatedStock, saeae.dcmoq, saeae.dcMoqFactor)
          /*qc17778*/
          if (saeae.dcmoq > saeae.availableStock) saeae.allocatedStock_=(0)
          else saeae.allocatedStock_=(resultMoq)

          target.add(textField)
        } else if (saeae.allocatedStock > 0 && saeae.allocatedStock < saeae.dcmoq) {
          saeae.allocatedStock_=(saeae.dcmoq)
          target.add(textField)
        }

        /* If allocated stock is greater than the available stock then assigne the available stock to the allocated stock*/
        if (saeae.allocatedStock > 0 && saeae.allocatedStock > saeae.availableStock) {
          
          /*when allocatedstock > avaliable stock adjust avaliable stock to moq and assigna as allocated stock based on order factor checks*/
          if (boxDispaly && saeae.kgPiece == 1 && saeae.dcMoqFactor) {
            val boxAvaliable = saeae.availableStock / saeae.dcmoq
            val floorBoxAvaliable = Math.floor(boxAvaliable).toFloat
            val roundedAvailableStoc = floorBoxAvaliable * saeae.dcmoq
            saeae.allocatedStock_=(roundedAvailableStoc)
          } else if (selectedArtKgArt && saeae.kgPiece == 1 && saeae.dcMoqFactor == false && saeae.contentBuyingBundle ==1) {
            val boxAvaliable = saeae.availableStock / selectedART.dcEntities.head.moq
            val floorBoxAvaliable = Math.floor(boxAvaliable).toFloat
            val roundedAvailableStoc = floorBoxAvaliable * selectedART.dcEntities.head.moq
            saeae.allocatedStock_=(roundedAvailableStoc)
          } else saeae.allocatedStock_=(saeae.availableStock)
          target.add(textField)
        }
        /*handling negative values */
        if (saeae.allocatedStock < 0) {
          saeae.allocatedStock_=(0)
          target.add(textField)
        }

        val oldValue: Float = textField.oldVal match {
          case None => 0f
          case _    => textField.oldVal.get.asInstanceOf[Float]
        }
        /*when allocated stock =0*/
        if (saeae.allocatedStock == 0) { saeae.allocatedStock_=(0); saeae.tempAllocatedStock == 0; target.add(textField) }
       
        /*after moq and avaliable stock checks allocate stk is dervied and now we are setting that to temp allocated stock based on kg orderfactor checks*/
        if( saeae.allocatedStock > 0){
        if (boxDispaly && saeae.kgPiece == 1 && saeae.dcMoqFactor) saeae.tempAllocatedStock_=(saeae.allocatedStock / saeae.dcmoq)
        else if (selectedArtKgArt && saeae.kgPiece == 1 && saeae.dcMoqFactor == false && saeae.contentBuyingBundle ==1 ) {
          saeae.tempAllocatedStock_=(saeae.allocatedStock / selectedART.dcEntities.head.moq)
        }
        }
        
       
        /* kg article checks with remaining wish and old value*/
        if (boxDispaly && saeae.kgPiece == 1 && saeae.dcMoqFactor) {
          if (saeae.tempAllocatedStock > 0) {
            if (remWishQty <= 0) {
              if (oldValue > 0 && saeae.tempAllocatedStock > oldValue)
                saeae.tempAllocatedStock_=(oldValue)
              else if (oldValue == 0) saeae.tempAllocatedStock_=(0)
              target.add(textField)
            } else {
              if (saeae.tempAllocatedStock > (remWishQty + oldValue))
                saeae.tempAllocatedStock_=(Math.ceil(saeae.tempAllocatedStock).toFloat)
              target.add(textField)
            }

          }
          /* final setting of tempallocatedstk to allocated stk */
          if(saeae.tempAllocatedStock > 0){           
          saeae.allocatedStock = saeae.tempAllocatedStock * saeae.dcmoq
          }
          /*final remaining wish setting for kg art */
          if (saeae.tempAllocatedStock > 0) remWishQty = remWishQty + oldValue - saeae.tempAllocatedStock
          else remWishQty = remWishQty + oldValue

          if (remWishQty < 0) mainPage.showError("allocatedQtyExceeds", target)
          target.add(remWish)
        } else {

          // validate the given qty against the total wish quantity, therefore max allowed qty to be exchanged is total wish qty of source article  (qty according to moq of target article) 
          if (saeae.allocatedStock > 0) {
            if (remWishQty <= 0) {
              if (oldValue > 0 && saeae.allocatedStock > oldValue)
                saeae.allocatedStock_=(oldValue)
              else if (oldValue == 0) saeae.allocatedStock_=(0)
              target.add(textField)
            } else {
              /* ufm 1003 - kg article moq true exhanging with kg article cbb1 but moq false article*/
              if (boxDispaly && saeae.kgPiece == 1 && saeae.dcMoqFactor == false && saeae.contentBuyingBundle ==1 ) {
                val remWish = remWishQty * selectedART.dcEntities.head.moq
                if (saeae.allocatedStock > (remWish + oldValue))
                  saeae.allocatedStock_=(UFMUtils.getRounded2MOQ((remWishQty + oldValue), selectedART.dcEntities.head.moq, true))
                target.add(textField)
              } else if (saeae.allocatedStock > (remWishQty + oldValue))
                saeae.allocatedStock_=(UFMUtils.getRounded2MOQ((remWishQty + oldValue), saeae.dcmoq, saeae.dcMoqFactor))
              target.add(textField)
            }

          }

          if (saeae.allocatedStock > 0) { 
            /* ufm 1003 - kg article moq true exhanging with kg article cbb1 but moq false article*/
            if (boxDispaly && saeae.kgPiece == 1 && saeae.dcMoqFactor == false && saeae.contentBuyingBundle ==1 ) {
              remWishQty = remWishQty + oldValue - (saeae.allocatedStock / selectedART.dcEntities.head.moq)
            } else remWishQty = remWishQty + oldValue - saeae.allocatedStock
          } else remWishQty = remWishQty + oldValue

          if (remWishQty < 0) mainPage.showError("allocatedQtyExceeds", target)
          target.add(remWish)
        }

        

        target.add(textField)
         
      } // end of onUpdate 
        
   }) 
    
    log.debug(" !mainPage.isHistoryData:"+mainPage.isHistoryData)

    textField
  } //end of createTextField  
  
  /**
    * Generate Tab Index sequences
    */
  def generateTabIndex(): Int ={
	   tabIndex = tabIndex+1
	   tabIndex
  } //end of generateTabIndex

  /* check Allocated Qty exceeding than Respective DC Level Assigned Qty */
  def isAllocatedQtyExceeds(): Boolean = {

    val selArt = mainPage.stockAssignArtList.selectedArticle
    var totalAllocatedQty = 0f
    var result = false

    selArt.dcEntities.foreach(DCEle => {
      val selExDCLb = getSelectedArticles.filter(e => e.dcEntity.dcNr == DCEle.dcno)
      selExDCLb.foreach(selEle => {
        totalAllocatedQty += (selEle.allocatedStock)
        if (totalAllocatedQty > DCEle.wishQty) result = true
      }) // end of selEle
    }) // end of DCEle loop

    result
  }// isAllocatedQtyExceeds
  
  
}//end of class