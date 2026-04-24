package net.metrosystems.ufm.stockassignment.comp

import scala.collection.JavaConversions._
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormSubmitBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.Model
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxButton
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import net.metrosystems.ufm.stockassignment.entity.StockAssignExchangeArtEntity
import net.metrosystems.ufm.orderschema.osdefinition.entity.OSArticleSearchGlue
import net.metrosystems.ufm.stockassignment.entity.StockAssignmentExchangeArtSearchGlue
import net.metrosystems.ufm.stockassignment.entity.StockAssignSelectedEntity
import net.metrosystems.ufm.common.calc.ArtVarGeb
import org.apache.wicket.AttributeModifier
import net.metrosystems.ufm.stockassignment.entity.SelExArticleDisplayEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignDCEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignArticleEntity
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.label.MSCurrencyLabel
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.stockassignment.StockAssignValidation
import scala.collection.mutable.HashMap
import net.metrosystems.base.util.UFMLogger
import StockAssignmentExchangeArtSearchPanel.log 
import net.metrosystems.base.web.component.button.MSAjaxButton
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.markup.html.AjaxLink

object StockAssignmentExchangeArtSearchPanel {
	val log = UFMLogger.namedLog(classOf[StockAssignmentExchangeArtSearchPanel].getCanonicalName())	
}

class StockAssignmentExchangeArtSearchPanel(id: String, mainPage: StockAssignmentScreen, filterEty: StockAssignSelectedEntity) extends Panel(id) {

  //vars for validation
  var sgnores = ""
  var artnores = ""
  var descres = ""
  var varnores = ""
  var merchres=""

  var isArticleBlockVisible = false
  
  private var isSGNOEmpty: Boolean = _
  private var isNOSelect: Boolean = _

  val validateEx = new StockAssignValidation(mainPage)
  val selExArtDisList: ListBuffer[SelExArticleDisplayEntity] = new ListBuffer()
  val selExArtEnt = mainPage.stockAssignArtList.selectedArticle

  val artExSearchTyp = RootApp.getArtExchangeSearchTyp(filterEty.puar)
  /* Build the display article entity list based on the
   * number of dc's of the selected article to be exchanged
   */
  if (selExArtEnt != null) {
    selExArtEnt.dcEntities.foreach(dcEnt =>
      selExArtDisList.append(SelExArticleDisplayEntity(
        selExArtEnt.sortgroup, selExArtEnt.artNo, selExArtEnt.varNo, selExArtEnt.bundleNo,selExArtEnt.subSysNo,selExArtEnt.sizeText,selExArtEnt.sortText,selExArtEnt.fullsortText,selExArtEnt.cbb, selExArtEnt.articleDesc,
        dcEnt.dcno, dcEnt.wishQty, dcEnt.moq, dcEnt.orderFactor, dcEnt.remQty, dcEnt.quantityGap)))
    //Add extra dc for testing purpose
    //selExArtDisList.append(SelExArticleDisplayEntity(selExArtEnt.sortgroup, selExArtEnt.artNo,selExArtEnt.varNo,selExArtEnt.bundleNo,selExArtEnt.articleDesc, 42100, 100 )) 

  } //end of if block

	var tempselExArtDisList=(selExArtDisList.toList.sortWith((a, b) => (a._dcNo < b._dcNo)))//ufm-769
	
  //  MSLabel("puar", VarModel(mainPage.rootPageParameters.get("paramPUAR").toInt()),this )

  /*currently  selected article webmarkup container */
  val cawmc = new WebMarkupContainer("cawmc")
  cawmc.setOutputMarkupId(true)
  add(cawmc)
  
   var _masterList: ListBuffer[SelExArticleDisplayEntity] = new ListBuffer()
  /* Sort the master list articles in ascending order */
  var tampexArtList: ListBuffer[SelExArticleDisplayEntity]= new ListBuffer()                              //UFM-844
  val wishDCList = mainPage.stockAssignArtList.selectedArticle.dcEntities.filter(_.wishQty > 0).map(_.dcno)  //UFM-844
  tampexArtList.appendAll(selExArtDisList.filter {ele =>(wishDCList.contains(ele.dcNo))})                 //UFM-844
  _masterList.++=:(tampexArtList.sortWith((a, b) => (a.dcNo  < b.dcNo)))                   //UFM-844
  //_masterList.++=:(exArtList.sortWith((a, b) => (a.dcEntity.dcNr  < b.dcEntity.dcNr))) // ufm-769
  
  
  // create Header Information
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  var isAllSelected = false
  
   cawmc add createIndicatingAjaxLink("sortgroupLnk", linkMap)
  cawmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  cawmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  cawmc add createIndicatingAjaxLink("bundleNumberLnk", linkMap)
  cawmc add createIndicatingAjaxLink("subsysNumberLink", linkMap)
  cawmc add createIndicatingAjaxLink("sortTextLink", linkMap)
  var sizetext=createIndicatingAjaxLink("sizeTextLink", linkMap)
  cawmc add sizetext
  cawmc add createIndicatingAjaxLink("contentBuyingBundleLink", linkMap)
  
  cawmc add createIndicatingAjaxLink("articleDescriptionLnk", linkMap)
  
  cawmc add createIndicatingAjaxLink("storeQuantity", linkMap)
  cawmc add createIndicatingAjaxLink("dcNrLnk", linkMap)
  cawmc add createIndicatingAjaxLink("dcMoqLnk", linkMap)
  cawmc add createIndicatingAjaxLink("quantityGapLnk", linkMap)
  cawmc add createIndicatingAjaxLink("availableStockLnk", linkMap)
  var exArtList: List[SelExArticleDisplayEntity] = null
  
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
          
          case ("sortgroupLnk") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.sortgroup < a2.sortgroup) true else false
          case ("sortgroupLnk") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.sortgroup > a2.sortgroup) true else false
          
          
          case ("artnoLnk") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.artNo < a2.artNo) true else false
          case ("artnoLnk") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.artNo > a2.artNo) true else false
         
          case ("varnoLnk") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.varNo < a2.varNo) true else false
          case ("varnoLnk") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.varNo > a2.varNo) true else false
         
          case ("bundleNumberLnk") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.bundleNo < a2.bundleNo) true else false
          case ("bundleNumberLnk") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.bundleNo > a2.bundleNo) true else false
          
          case ("subsysNumberLink") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.subsysNumber < a2.subsysNumber) true else false
          case ("subsysNumberLink") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.subsysNumber > a2.subsysNumber) true else false
          
          case ("sortTextLink") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) =>if(a1.sortText==null) false else if(a2.sortText==null) true else (a1.sortText < a2.sortText) 
          case ("sortTextLink") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if(a1.sortText==null) true else if(a2.sortText==null) false else  (a1.sortText > a2.sortText) 
          
          case ("sizeTextLink") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if(a1.sizeText==null) false else if(a2.sizeText==null) true else (a1.sizeText < a2.sizeText)
          case ("sizeTextLink") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if(a1.sizeText==null) true else if(a2.sizeText==null) false else  (a1.sizeText > a2.sizeText)
          
          case ("contentBuyingBundleLink") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.contentBuyingBundle < a2.contentBuyingBundle) true else false
          case ("contentBuyingBundleLink") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.contentBuyingBundle > a2.contentBuyingBundle) true else false
          
          

          case ("articleDescriptionLnk") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.articleDesc < a2.articleDesc) true else false
          case ("articleDescriptionLnk") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.articleDesc > a2.articleDesc) true else false
          
          case ("storeQuantity") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.wishQty < a1.wishQty) true else false
          case ("storeQuantity") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.wishQty > a1.wishQty) true else false 
          
          case ("dcNrLnk") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.dcNo < a1.dcNo) true else false
          case ("dcNrLnk") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.dcNo > a1.dcNo) true else false
        

          case ("dcMoqLnk") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.dcmoq < a2.dcmoq) true else false
          case ("dcMoqLnk") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.dcmoq > a2.dcmoq) true else false
          
          case ("quantityGapLnk") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.qtyGap < a2.qtyGap) true else false
          case ("quantityGapLnk") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.qtyGap > a2.qtyGap) true else false
          
          
          case ("availableStockLnk") if ascendingSort => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.avlStock < a2.avlStock) true else false
          case ("availableStockLnk") => (a1: SelExArticleDisplayEntity, a2: SelExArticleDisplayEntity) => if (a1.avlStock > a2.avlStock) true else false

          
          
          
          
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(exArtList.sortWith(sortingAlg))

        /* now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
        //        mainwmc.addOrReplace(osGroupListDataView)

        /* tell the AJAX request target to render the container anew */
        target.add(cawmc)
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink
  
  /* Data provider for the table */
  var ldv = new ListDataProvider[SelExArticleDisplayEntity](_masterList)

  /* Data view for the table */
  var sqpdataview = prepareDataView(ldv)
  cawmc.add(sqpdataview)

  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareDataView(ldv: ListDataProvider[SelExArticleDisplayEntity]): DataView[SelExArticleDisplayEntity] = {
    var sqpdataview = new DataView[SelExArticleDisplayEntity]("sqpdtable", ldv) {
      val serialVersionUID = 1L
    
      @Override
      def populateItem(item: Item[SelExArticleDisplayEntity]) {
        val wmc = new WebMarkupContainer("wmc")
        val saArtEntity = item.getModelObject()
        val fullsortText = if (saArtEntity.fullsortText != null) saArtEntity.fullsortText else ""
        val evenOddModel = new Model(if (item.getIndex() % 2 == 0) "even" else "odd")
        wmc.add(new AttributeModifier("class", true, evenOddModel))
        item.setOutputMarkupId(true)
        item add wmc

        wmc.add(new MSLabel("sortgroup", VarModel(if(saArtEntity.sortgroup !=0)saArtEntity.sortgroup else "")))
        wmc.add(new MSLabel("artno", VarModel(saArtEntity.artNo)))
        wmc.add(new MSLabel("varno", VarModel(saArtEntity.varNo)))
        wmc.add(new MSLabel("bundleNumber", VarModel(saArtEntity.bundleNo)))
        wmc.add(new MSLabel("articleDescription", VarModel(if (saArtEntity.articleDesc.size < 14) {
          saArtEntity.articleDesc
        } else {
          saArtEntity.articleDesc.substring(0, 14)
									    })).add(new AttributeModifier("title", saArtEntity.articleDesc)))
        wmc add (MSLabel("subsysNumber", VarModel(saArtEntity.subsysNumber.toString)))
        if(RootApp.sortFullTextCheck(filterEty.puar)!= null){
          val sortText = if (saArtEntity.fullsortText != null) saArtEntity.fullsortText else ""
         wmc add(new MSLabel("sortText", VarModel(
                      if(sortText.size<=26){
                        sortText}
                      else{
                       sortText.substring(0,26)
                      })).add(new AttributeModifier("title", sortText)))
          sizetext.setVisible(false)
          var sizeTextMSCSettings = MSCompSettings(()=>false,()=>false)
          var sizetextt=new MSLabel("sizeText", VarModel(saArtEntity.articleDesc)).setVisible(false)
          wmc add sizetextt
          sizetextt.setVisible(false)
          //wmc add(MSLabel("sizeText", VarModel(saArtEntity.sizeText))(sizeTextMSCSettings))
        }
        else{
        wmc add (MSLabel("sortText", VarModel(saArtEntity.sortText)))
        wmc add (MSLabel("sizeText", VarModel(saArtEntity.sizeText)))
        }
        wmc add (MSLabel("contentBuyingBundle", VarModel(saArtEntity.contentBuyingBundle)))

        wmc.add(new MSLabel("dcNo", VarModel(saArtEntity.dcNo)))
        wmc.add(new MSLabel("dcMoq", VarModel(saArtEntity.dcmoq)))
        wmc.add(new MSCheckBox("dcMoqFactor", VarModel(saArtEntity.dcOrderFactor)) {
          MSCompSettings(() => true, () => false)
        }.setVisible(true))
        
        var wishQty =0f
        var qtyGap =0f
        val dcMoq = selExArtEnt.dcEntities.head.moq
        if(selExArtEnt.boxDisplay && selExArtEnt.dcEntities.head.orderFactor ==true && selExArtEnt.kgPiece ==1){
       
         wishQty = saArtEntity.wishQty/dcMoq
         qtyGap = saArtEntity.qtyGap/dcMoq
      }
      else{
        wishQty = saArtEntity.wishQty
        qtyGap = saArtEntity.qtyGap
      } 
      
      

        wmc.add(new MSLabel("storeQuantity", VarModel(wishQty)))
        //wmc.add(new MSLabel("quantityGap", VarModel(saArtEntity.qtyGap)))
        wmc.add(new MSCurrencyLabel("quantityGap", VarModel(UFMUtils.RoundFloat2BigDec(qtyGap, 1))))
        wmc add (MSLabel("availablestock", VarModel(saArtEntity.avlStock)).setVisible(true))

      } //end of populateItem
    } //end of DataView

    //sqpdataview setItemsPerPage(PAGE_SIZE)
    sqpdataview
  } //end of creating a DataView.

  /* Search articles form */
  var searchform = new Form("searchform") {
    //    override def wantSubmitOnNestedFormSubmit() = {
    //      false
    //    }

  }
  add(searchform)
  searchform.setOutputMarkupId(true)

  /*selected article  description taken over to the exchangeble article search criteria for description filed */
  //  descres_=(UFMUtils.getsubStr(selExArtEnt.articleDesc))
  artExSearchTyp._1 match {
    case RootAppConstants.DESC => descres_=(UFMUtils.getsubStr(selExArtEnt.articleDesc))
    case RootAppConstants.SG =>
      if (selExArtEnt.sortgroup == 0) {
        isSGNOEmpty = true
        sgnores_=("")
      } else sgnores_=(selExArtEnt.sortgroup.toString)
    case RootAppConstants.ART_NO => artnores_=(selExArtEnt.artNo.toString)
    case RootAppConstants.NO     => isNOSelect = true
    case _                       =>
  }
  
  var srchsgno = MSRichGenTextField[String]("srch_sgno", VarModel(sgnores, sgnores_=), searchform)
  var srchartno = MSRichGenTextField[String]("srch_artno", VarModel(artnores, artnores_=), searchform)

  var srchdesc = MSRichGenTextField[String]("srch_desc", VarModel(descres, descres_=), searchform)

  var srchvarno = MSRichGenTextField[String]("srch_varno", VarModel(varnores, varnores_=), searchform)

  var searchbtn = MSAjaxButton("searchbtn",
    (target: AjaxRequestTarget, form: Form[_]) => {
      /* if any msg exists in the feed back panel ,remove it  */
      mainPage.removeMsg(target)

      if (isValidFilterCriteria(target)) {
        searchExecute(target)
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      log.error("error on Ajax communication :")
    });

  searchform add (searchbtn)
  searchform.setDefaultButton(searchbtn)
  // AjaxFormValidatingBehavior.addToAllFormComponents(searchform, "onsubmit") 

  val aBlock = new WebMarkupContainer("articleBlock") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isArticleBlockVisible)
    }
  } //end of artDcBlock wmc def   
  aBlock.setOutputMarkupId(true)
  aBlock.setOutputMarkupPlaceholderTag(true)
 doOnExecute((isSGNOEmpty) | (isNOSelect))
  add(aBlock)

  /* fetch the matching exchageable articles */
  def doOnExecute = (isSGOrNOSelect: Boolean ) => {
     if(!isSGOrNOSelect){
    /*get the exchangeable article from the in-memory data */
    val aSearchGlue = new StockAssignmentExchangeArtSearchGlue().getExchangeArticles(filterEty, artnores, descres, varnores, sgnores,merchres)

    val selEnt = mainPage.stockAssignArtList.selectedArticle
    var selDCLb = selEnt.dcEntities
    /*If already selected article exists in the exchange article list then remove the selected article */
    var lbExArt = aSearchGlue.filterNot(e => (e.avg == selEnt.avg))
        lbExArt = lbExArt.filter { lbart => lbart.availableStock > 0.00 }

    /* Check for selected article DC's matching with exchangeable article DC's */
    exchangeArtDCValidate(lbExArt, selDCLb)

    /*Check for selected article DC's store  matching with exchangeable article DC's store */
    exchangeArtDCStoreValidate(lbExArt, selDCLb)

    val aResult = new StockAssignmentExchangeArtResultPanel("articleResultPanel", lbExArt.toList, mainPage)
    aBlock addOrReplace aResult
    isArticleBlockVisible = true
    // target add aBlock
    lbExArt.clear()
     } else {
      val aResult = new StockAssignmentExchangeArtResultPanel("articleResultPanel", List[StockAssignExchangeArtEntity](), mainPage)
      aBlock addOrReplace aResult
      isArticleBlockVisible = true
    }
  } // end of do doOnExecute

  def searchExecute = (target: AjaxRequestTarget) => {
    doOnExecute(false)
    target add aBlock
  }

  /* Check for selected article DC's matching with exchangeable article DC's 
    * if selected article dc list not match with exchangeable article dc list then remove exchangeable article from the list
    * */
  def exchangeArtDCValidate(lbExArt: ListBuffer[StockAssignExchangeArtEntity], selDCLb: ListBuffer[StockAssignDCEntity]): Unit = {

    var selDCLb: ListBuffer[StockAssignDCEntity] = new ListBuffer()
    val lbExDCNrs = new ListBuffer[Int]
    val selEnt = mainPage.stockAssignArtList.selectedArticle
    selDCLb = selEnt.dcEntities

    val lbArtGroup = lbExArt.groupBy(a => a.art_no).values
    lbArtGroup.foreach(artEle => { /// grouped article list
      /* preparing exchangeable artcile's DC list*/
      artEle.foreach(ele => lbExDCNrs.append(ele.dcEntity.dcNr))

      /* check for the selected dc's are existing in the exchagneable article dc list .
	        * If not exists all the dc's in the exchageable article dc list then remove  the article from the exchageable list. 
	        *  */
      var blnRemove = false
      selDCLb.foreach(dcEle => { if (!lbExDCNrs.contains(dcEle.dcno)) blnRemove = true }) // end of selected DC List Loop

      /*remove no matching article from exchangeable article list */
     // if (blnRemove) artEle.foreach(ele => lbExArt.-=(ele))

      /*clear for each grouped collection*/
      lbExDCNrs.clear()
    }) // end of grouped article list
  } // end of exchangeArtDCValidate

  /* Check for selected article DC's store  matching with exchangeable article DC's store  
	 * if selected article dc's store  list not match with exchangeable article dc's store  list then remove exchangeable article from the list
	 * */
  def exchangeArtDCStoreValidate(lbExArt: ListBuffer[StockAssignExchangeArtEntity], selDCLb: ListBuffer[StockAssignDCEntity]): Unit = {

    val lbExDCNrs = new ListBuffer[Int]
    var hmExDCStores = new HashMap[Int, ListBuffer[Int]]
    var lbArtStoreGroup = lbExArt.groupBy(a => a.art_no).values

    lbArtStoreGroup.foreach(artEle => { /// grouped article list

      /* preparing exchangeable artcile's DC list*/
      artEle.foreach(ele => {
        lbExDCNrs.append(ele.dcEntity.dcNr)
        val lbExStores = new ListBuffer[Int]
        /*collecting the all the store for each DC*/
        ele.dcEntity.stEntities.foreach(stEle => lbExStores.append(stEle.hierLFD))

        /*Preparing HM using key:dcNr and value:List of stores */
        hmExDCStores += (ele.dcEntity.dcNr -> lbExStores)
      }) // end of  artEle.foreach

      /* check for the selected dc's store are existing in the exchagneable article dc's  store list .
	        * If not exists all the dc's stores in the exchageable article dc's store list then remove  the article from the exchageable list. 
	        *  */
      var blnRemove = false
      selDCLb.foreach(dcEle => { // selected DC List Loop
        if (lbExDCNrs.contains(dcEle.dcno)) {
          /*get all the store for the matching DC */
          val lbSt = hmExDCStores.get(dcEle.dcno).getOrElse(new ListBuffer())

          /* check for the wish stores only*/
          val selStore = dcEle.stEntities.filter(_.wishQty > 0)

          selStore.foreach(stEle => {
            if (!lbSt.contains(stEle.hier_lfd)) blnRemove = true
          }) // end of selStore.foreach

        } // end of contains 
      }) // end of selected DC List Loop

      /*remove no matching article from exchangeable article list */
     // if (blnRemove) artEle.foreach(ele => lbExArt.-=(ele))

      /*clear for each grouped collection*/
      lbExDCNrs.clear()
      hmExDCStores.clear()
    }) // end of grouped article list     

  } // end of exchangeArtDCStoreValidate

  /**
   * To check whether the given filter criteria is valid or not.
   */
  def isValidFilterCriteria(target: AjaxRequestTarget): Boolean = {
    var sbRes = new StringBuffer(); var isValid = true

    /* Check for sgNr ,artNr,artDesc and varNr valid input */
    sbRes = validateEx.isValidExcahngeArtCriteriaString(artnores, descres, varnores, sgnores)
    if (sbRes.length > 0) { mainPage.showErrorMsg(sbRes.toString(), target); isValid = false }

    (isValid) match {
      case true => {
        /* Check for sgNr,artNr,artDesc   and varNr valid input */
        sbRes = validateEx.isValidExcahngeArtVarCriteriaString(artnores, varnores, descres)
        if (sbRes.length > 0) { mainPage.showErrorMsg(sbRes.toString(), target); isValid = false }
      }
      case false => /* Do nothing */
    }

    isValid
  } //end of doValidate
}
