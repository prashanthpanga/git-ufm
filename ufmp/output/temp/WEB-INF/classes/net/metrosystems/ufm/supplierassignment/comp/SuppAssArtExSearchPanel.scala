package net.metrosystems.ufm.supplierassignment.comp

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
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxButton
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.common.calc.ArtVarGeb
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.label.MSCurrencyLabel
import net.metrosystems.ufm.common.util.UFMUtils
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.supplierassignment.entity.SuppAssArtExEntity
import net.metrosystems.ufm.supplierassignment.SupplierAssignmentScreen
import net.metrosystems.ufm.supplierassignment.entity.SelExArticleDisplayEntity
import net.metrosystems.ufm.supplierassignment.entity.SuppAssArtExSearchGlue
import net.metrosystems.ufm.supplierassignment.entity.SuppAssSelectedEntity
import org.apache.wicket.markup.html.basic.Label
import net.metrosystems.ufm.supplierassignment.SuppAssValidation
import net.metrosystems.ufm.supplierassignment.entity.SuppAssDCEntity
import net.metrosystems.ufm.supplierassignment.entity.SuppAssFilterEntity
import net.metrosystems.ufm.supplierassignment.entity.SupplierAssignmentGlue
import net.metrosystems.ufm.supplierassignment.entity.RemainingStockEntity
import net.metrosystems.ufm.supplierassignment.entity.StoreOrderQuantityEntity
import net.metrosystems.ufm.supplierassignment.entity.SuppAssArticleEntity
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.supplierassignment.SAScreen
import java.util.Date
import net.metrosystems.base.web.component.button.MSAjaxButton
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.RootApp

class SuppAssArtExSearchPanel(id: String //, mainPage: SupplierAssignmentScreen
, mainPage: Option[Any], originalArticle: Option[SuppAssArticleEntity], artInfo: Option[ArticleInfoEntity], orderDate: Date, deliveryDayStore: Date, cutOff: Int, suppAssFilterEntity: SuppAssFilterEntity) extends Panel(id) {

  //vars for validation
  var sgnores  = ""
  var artnores = ""
  var descres  = ""
  var varnores = ""
  var isArticleBlockVisible = false
  var isExchArtLbEmpty = true
  
  private var isSGNOEmpty: Boolean = _
  private var isNOSelect: Boolean = _

  val parentScreen = if(mainPage.get.isInstanceOf[SAScreen]) mainPage.get.asInstanceOf[SAScreen] else mainPage.get.asInstanceOf[SupplierAssignmentScreen]
  val filterEty = createSuppAssSelectedEntities(originalArticle, artInfo, orderDate, deliveryDayStore, cutOff)
  val validateEx = new SuppAssValidation(mainPage)
  
  val artExchangeSearchTyp = RootApp.getArtExchangeSearchTyp(filterEty.head.puar)

  /** ====================== Layout stuff =========================== */

  /** prepare and fill Display-Entity of Header */
  val selExArtDisList: ListBuffer[SelExArticleDisplayEntity] = new ListBuffer()
  // sort by DC Number and then fill the list used for displaying with SelExArticleDisplayEntity
  filterEty.sortWith((a, b) => (a.dc < b.dc)).foreach(a => {
    selExArtDisList.append(
        SelExArticleDisplayEntity(
        a.sg, a.artNo, a.varNo, a.bundleNo, a.sortText, a.sizeText, a.subSys, a.desc,a.cbb, a.dc, a.storeQty, a.dcmoq, a.dcMoqFactor, a.remStock, a.orderQty //dcEnt.qtyGap  
   	))
  })

  /** currently  selected article webmarkup container */
  val cawmc = new WebMarkupContainer("cawmc")
  cawmc.setOutputMarkupId(true)
  add(cawmc)

  /** Data provider for Modal Window Header */
  val ldv = new ListDataProvider[SelExArticleDisplayEntity](selExArtDisList)

  /** Data view for Modal Window Header */
  val sqpdataview = prepareDataView(ldv)
  cawmc.add(sqpdataview)

  /** Header DataView object based on the given ListDataProvider */
  def prepareDataView(ldv: ListDataProvider[SelExArticleDisplayEntity]): DataView[SelExArticleDisplayEntity] = {
    val sqpdataview = new DataView[SelExArticleDisplayEntity]("sqpdtable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[SelExArticleDisplayEntity]) {
        var stgrp:String = null
        val wmc = new WebMarkupContainer("wmc")
        val saArtEntity = item.getModelObject()
        val evenOddModel = new Model(if (item.getIndex() % 2 == 0) "even" else "odd")
        wmc.add(new AttributeModifier("class", true, evenOddModel))
        item.setOutputMarkupId(true)
        item add wmc

		//wmc.add(new MSLabel("sortgroup", VarModel(saArtEntity.sortgroup)))
		
    if(saArtEntity.sortgroup != 0) stgrp = saArtEntity.sortgroup.toString else "" 
    wmc.add(new MSLabel("sortgroup", VarModel(stgrp)))
    
    wmc.add(new MSLabel("artno", VarModel(saArtEntity.artNo)))
    wmc.add(new MSLabel("varno", VarModel(saArtEntity.varNo)))
		wmc.add(new MSLabel("bundleNumber", VarModel(saArtEntity.bundleNo)))
		wmc.add(new MSLabel("subsysNumber", VarModel(saArtEntity.subSys)))
		wmc.add(new MSLabel("articleDescription", VarModel(saArtEntity.articleDesc)))
		wmc.add(new MSLabel("sortText", VarModel(saArtEntity.sortText)))
		wmc.add(new MSLabel("sizeText", VarModel(saArtEntity.sizeText)))
		wmc.add(new MSLabel("contentBuyingBundle", VarModel(saArtEntity.cbb)))
		wmc.add(new MSLabel("dcNo", VarModel(saArtEntity.dcNo)))
		wmc.add(new MSLabel("dcMoq", VarModel(saArtEntity.dcmoq)))
        wmc.add(new MSCheckBox("dcMoqFactor", VarModel(saArtEntity.dcOrderFactor)) {
          MSCompSettings(() => true, () => false)
		}.setVisible(true))

       wmc.add(new MSLabel("storeQuantity", VarModel(saArtEntity.wishQty)))
       wmc.add(new MSCurrencyLabel("quantityGap", VarModel(UFMUtils.RoundFloat2BigDec(saArtEntity.qtyGap, 1))))
        wmc add (MSLabel("availablestock", VarModel(saArtEntity.avlStock)).setVisible(true))
        wmc.add(new MSLabel("promotion", VarModel(saArtEntity.promotion)))
      } //end of populateItem
    } //end of DataView
    sqpdataview
  } //end of creating a DataView.

  /** Article search Form */
  val searchform = new Form("searchform")
  add(searchform)
  searchform.setOutputMarkupId(true)

  /** Description is unique in ModalW-Header */
  //descres_=(UFMUtils.getsubStr(filterEty.head.desc))
  artExchangeSearchTyp._1 match {
    case RootAppConstants.DESC => descres_=(UFMUtils.getsubStr(filterEty.head.desc))
    case RootAppConstants.SG =>
      if (filterEty.head.sg == 0) {
        isSGNOEmpty = true
        sgnores_=("")
      } else
        sgnores_=(filterEty.head.sg.toString())
    case RootAppConstants.ART_NO => artnores_=(filterEty.head.artNo.toString())
    case RootAppConstants.NO     => isNOSelect = true
    case _                       =>
  }

  val srchsgno = MSRichGenTextField[String]("srch_sgno", VarModel(sgnores, sgnores_=), searchform)
  val srchartno = MSRichGenTextField[String]("srch_artno", VarModel(artnores, artnores_=), searchform)
  srchartno.add(new ArticleNoFilterValidator())
  srchartno.setOutputMarkupId(true)
  val srchdesc = MSRichGenTextField[String]("srch_desc", VarModel(descres, descres_=), searchform)
  val srchvarno = MSRichGenTextField[String]("srch_varno", VarModel(varnores, varnores_=), searchform)
  
  val searchbtn = MSAjaxButton("searchbtn",
    (target: AjaxRequestTarget, form: Form[_]) => {
      /** if any msg exists in the feed back panel ,remove it  */
      parentScreen.removeMsg(target)
      log.info("onSubmit")
      target.add(parentScreen.feedbackPanel)

      if (isValidFilterCriteria(target)) {
        searchExecute(target)
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      target.add(parentScreen.feedbackPanel)
      log.error("error on Ajax communication :")
    });
    
  searchform add (searchbtn)
  searchform.setDefaultButton(searchbtn)

  val aBlock = new WebMarkupContainer("articleBlock") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isArticleBlockVisible)
    }
  } //end of artDcBlock wmc def   
  aBlock.setOutputMarkupId(true)
  aBlock.setOutputMarkupPlaceholderTag(true)
 doOnExecute((isSGNOEmpty) | (isNOSelect))
  add(aBlock)

  /** ====================== Process stuff =========================== */

  /** Fetch exchangeable Articles, Default Article Description */
  def doOnExecute(isSGOrNOSelect: Boolean) {
    if (!isSGOrNOSelect) {
      /** extract selectedArticle from exchangeable Article */
      val adjustedExchArt = getArtExResEntites
      isExchArtLbEmpty = if (adjustedExchArt.isEmpty) true else false
      val aResult = new SuppAssArtExResultPanel("articleResultPanel", adjustedExchArt.toList, mainPage, suppAssFilterEntity)
      aBlock addOrReplace aResult
      isArticleBlockVisible = true
    } else {
      val aResult = new SuppAssArtExResultPanel("articleResultPanel", List[SuppAssArtExEntity](), mainPage, suppAssFilterEntity)
      aBlock addOrReplace aResult
      isArticleBlockVisible = true
    }
  }
  /** Fetch exchangeable Articles, Default Article Description */
  def doOnExecute1 = (target: AjaxRequestTarget) => {
    /** extract selectedArticle from exchangeable Article */
    val adjustedExchArt = getArtExResEntites
	isExchArtLbEmpty = if(adjustedExchArt.isEmpty) true else false
    val aResult = new SuppAssArtExResultPanel("articleResultPanel", adjustedExchArt.toList, mainPage, suppAssFilterEntity)
    aBlock addOrReplace aResult
    isArticleBlockVisible = true
    if (isExchArtLbEmpty) parentScreen.showInfoMsg(parentScreen.getKeyVal("osArticleNotFound"), target)
  }

  def getArtExResEntites(): ListBuffer[SuppAssArtExEntity] = {
    /** get exchangeable Articles */
    val aSearchGlue = new SuppAssArtExSearchGlue().getExchangeArticles(filterEty.head, artnores, descres, varnores, sgnores)

    val lbDc: ListBuffer[SuppAssDCEntity] = if (originalArticle.isDefined) originalArticle.get.dcEntities else ListBuffer()

    /** extract selectedArticle from exchangeable Article */
    val adjustedExchArt = aSearchGlue.filterNot(ele => ele.avg == (if (mainPage.get.isInstanceOf[SAScreen]) {mainPage.get.asInstanceOf[SAScreen].saArtEx.selectedArtID}
    else mainPage.get.asInstanceOf[SupplierAssignmentScreen].selectedArtID ))

    //    adjustedExchArt.foreach( a => a.dcEntity.stEntities.foreach( b => println(a.art_no + " " + a.dcEntity.dcNr + " " + b.hierLFD)))

	/** Check for selected article DC's matching with exchangeable article DC's */
	validateExArtDC(adjustedExchArt, lbDc)

	/** Check for selected article DC's matching with exchangeable article DC's and stores*/
	validateExArtDCStore(adjustedExchArt, lbDc)

	/** get remaining Stock for the result article list of exchangeable articles */
	val remDCStockList = new SupplierAssignmentGlue().loadRemainingStock(suppAssFilterEntity)

	setExchangeArtRemStock(adjustedExchArt.toList, remDCStockList)

    /** get Store Order Quantities for the result article list of exchangeable articles */
	val storeOrderQuantityList = new SupplierAssignmentGlue().loadStoreOrderQuantities(suppAssFilterEntity)

	setExchangeArtStoreOrderQuantities(adjustedExchArt.toList, storeOrderQuantityList)
    adjustedExchArt
  }

  def setExchangeArtRemStock(exchangeArticles: List[SuppAssArtExEntity], remDCStockList: List[RemainingStockEntity]) = {
    // group available resultlist by article/variant/bundle
    val avgList = exchangeArticles.groupBy(_.avg)
    // for each of these AVG...
    avgList.foreach(exchangeArticleAVG => {
      // ..check all possible DCEntities
      exchangeArticleAVG._2.foreach(artDCEntity => {
        // and if there exists remaining stock for one of these AVG/DC combinations then set the available stock accordingly 
        val remStockEntity = remDCStockList.filter(e => (artDCEntity.avg == e.avg) && (artDCEntity.dcEntity.dcNr == e.lager_lief_nr)) //.foreach(e => remStock = remStock + e.remStk)
        if (!remStockEntity.isEmpty) {
          artDCEntity.availableStock = remStockEntity.head.remStk
          artDCEntity.oldestDelDay_=(remStockEntity.head.oldestDeliveryDay)
        }
      })
    })
  }

  def setExchangeArtStoreOrderQuantities(exchangeArticles: List[SuppAssArtExEntity], storeOrderQuantityList: List[StoreOrderQuantityEntity]) = {
    // group available resultlist by article/variant/bundle
    val avgList = exchangeArticles.groupBy(_.avg)
    // for each of these AVG...
    avgList.foreach(exchangeArticleAVG => {
      // ..check all possible DCEntities
      exchangeArticleAVG._2.foreach(artDCEntity => {
        // and if there is a store order quantity for one of these AVG/DC combinations then set the store order quantity accordingly 
        val StoreOrderQuantityEntity = storeOrderQuantityList.filter(e => (artDCEntity.avg == e.avg) && (artDCEntity.dcEntity.dcNr == e.lager_lief_nr)) //.foreach(e => remStock = remStock + e.remStk)
        if (!StoreOrderQuantityEntity.isEmpty) artDCEntity.existingStoreQuantity = StoreOrderQuantityEntity.head.storeOrderQuantity
      })
    })
  }

  def searchExecute = (target: AjaxRequestTarget) => {
    doOnExecute1(target)
    target add aBlock
  }

  /**
   * To check whether the given filter criteria is valid or not.
   */
  def isValidFilterCriteria(target: AjaxRequestTarget): Boolean = {
    var sbRes = new StringBuffer()

    /* Check for sgNr ,artNr,artDesc and varNr valid input */
    sbRes = validateEx.isValidExchangeArtCriteriaString(artnores, descres, varnores, sgnores)
    if (sbRes.length > 0) { parentScreen.showErrorMsg(sbRes.toString(), target); return false }

    /* Check for sgNr,artNr,artDesc   and varNr valid input */
    sbRes = validateEx.isValidExchangeArtVarCriteriaString(artnores, varnores, descres)
    if (sbRes.length > 0) { parentScreen.showErrorMsg(sbRes.toString(), target); return false }

    if (sbRes.length == 0) return true else false
  } //end of isValidFilterCriteria

  /**
   * Check if selected Article DC's is matching with exchangeable Article DC's Combination
   * If selected Article-Dc Combinations are not matching with exchangeable Article-Dc Combination
   * then remove exchangeable Article from the List
   */
  def validateExArtDC(lbExArt: ListBuffer[SuppAssArtExEntity], selDCLb: ListBuffer[SuppAssDCEntity]): Unit = {
    val lbExDCNrs = new ListBuffer[Int]
    val lbArtGroup = lbExArt.groupBy(a => a.art_no).values
    lbArtGroup.foreach(artEle => { /// grouped article list
      /* preparing exchangeable artcile's DC list*/
      artEle.foreach(ele => lbExDCNrs.append(ele.dcEntity.dcNr))

	  /* check for the selected dc's are existing in the exchagneable article dc list .
	   * If not exists all the dc's in the exchageable article dc list then remove  the article from the exchageable list. 
	   */
      var blnRemove = false
      selDCLb.foreach(dcEle => { if (!lbExDCNrs.contains(dcEle.dcno)) blnRemove = true }) // end of selected DC List Loop

	  /*remove no matching article from exchangeable article list */
      if (blnRemove) artEle.foreach(ele => lbExArt.-=(ele))

	  /*clear for each grouped collection*/
	  lbExDCNrs.clear()
    }) // end of grouped article list
  } // end of exchangeArtDCValidate

  /**
   * Check for selected Article-DC-Store Combination is matching with exchangeable Article-DC-Store Combination.
   * If comparison is not matching, remove exchangeable Article from the list
   */
  def validateExArtDCStore(lbExArt: ListBuffer[SuppAssArtExEntity], selDCLb: ListBuffer[SuppAssDCEntity]): Unit = {

    val lbExDCNrs = new ListBuffer[Int]
    val hmExDCStores = new HashMap[Int, ListBuffer[Int]]
    val lbArtStoreGroup = lbExArt.groupBy(a => a.art_no).values

    lbArtStoreGroup.foreach(artEle => { /// grouped article list
      /* preparing exchangeable artcile's DC list*/
      artEle.foreach(ele => {
        lbExDCNrs.append(ele.dcEntity.dcNr)
	    val lbExStores      = new ListBuffer[Int]
	    /*collecting the all the store for each DC*/
        ele.dcEntity.stEntities.foreach(stEle => lbExStores.append(stEle.hierLFD))
	      /*Preparing HM using key:dcNr and value:List of stores */
	      hmExDCStores += (ele.dcEntity.dcNr -> lbExStores)
	  }) // end of  artEle.foreach

	  /* check for the selected dc's store are existing in the exchagneable article dc's  store list .
	   * If not exists all the dc's stores in the exchageable article dc's store list then remove  the article from the exchageable list. 
	   */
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
      if (blnRemove) artEle.foreach(ele => lbExArt.-=(ele))

	  /*clear for each grouped collection*/
	  lbExDCNrs.clear()
	  hmExDCStores.clear()
    }) // end of grouped article list     
   } // end of validateExArtDCStore

  /**
   * Result: 1 to N DCs for selected Article, will be displayed in ModalW-Header
   */
  def createSuppAssSelectedEntities(selectedSuppAssArticleEntity: Option[SuppAssArticleEntity], additionalArticleInfo: Option[ArticleInfoEntity], SuppAssOrderDate: Date, SuppAssDeliveryDayStore: Date, SuppAssCutOff: Int): List[SuppAssSelectedEntity] = {
    val tempSelEntity: ListBuffer[SuppAssSelectedEntity] = ListBuffer()
    selectedSuppAssArticleEntity.foreach(artE => {
      artE.dcEntities.foreach(dcE => {
        tempSelEntity += new SuppAssSelectedEntity(artE.sortgroup	// sg
        , artInfo.get.eksg // puar 
        , artInfo.get.projId.toInt // projektID
        , artE.artNo, artE.varNo, artE.bundleNo // bundleNo
        , artE.sortText
        , artE.sizeText
        , artE.subSysNo 
        , artE.articleDesc // desc
        , artE.cbb 
        , SuppAssOrderDate, SuppAssDeliveryDayStore // deliveryDaySID
        , SuppAssCutOff // cutOffTime
        , dcE.dcno // dc
        , dcE.moq // dcmoq 
        , dcE.orderFactor // dcMoqFactor
        , dcE.wishQty // storeQty on DC Level
        , dcE.assQty // orderQty on DC Level
        , dcE.remQty //remaining stock on DC Level
        )
      }) //artE.dcEntities
    }) //searchEntity

    log.debug("DC size: WISH [SOURCE]:" + selectedSuppAssArticleEntity.get.dcEntities.size)
    log.debug("selectedSuppAssArticleEntity: WISH [SOURCE]:" + selectedSuppAssArticleEntity.get.dcEntities.head.wishQty)

    tempSelEntity.toList
  }

}