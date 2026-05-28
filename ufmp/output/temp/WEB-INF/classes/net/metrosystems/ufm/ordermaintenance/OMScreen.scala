package net.metrosystems.ufm.ordermaintenance

import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import org.apache.wicket.Component
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.common.util.articlesearch.comp.ArtSearchPanel
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtSearchParentParamEntity
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.ordermaintenance.stocord.comp.OMSOPanel
import net.metrosystems.ufm.ordermaintenance.stocord.OMSOButtonPanel
import net.metrosystems.ufm.ordermaintenance.xdock.OMXDButtonPanel
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.common.masterdata.StoreInfoEntity
import net.metrosystems.ufm.ordermaintenance.entity.OMStoreSearchEntity
import net.metrosystems.ufm.common.masterdata.StoreInfoGlue
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.ordermaintenance.stocdist.comp.OMSDPanel
import net.metrosystems.ufm.ordermaintenance.xdock.comp.OMXDPanel
import net.metrosystems.ufm.ordermaintenance.stocdist.OMSDButtonPanel
import java.text.NumberFormat
import net.metrosystems.ufm.common.util.articlesearch.ArtSearchUtil._
import net.metrosystems.ufm.ordermaintenance.entity.OMStoreSearchEntity
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.ufm.ordermaintenance.entity.OMStoreSearchEntity
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import net.metrosystems.base.web.RootAppConstants
import java.util.Date
import net.metrosystems.base.web.behavior.KeyBehavior
import net.metrosystems.ufm.ordermaintenance.entity.OMStoreSearchEntity
import net.metrosystems.ufm.ordermaintenance.entity.OMStoreSearchEntity
import scala.collection.JavaConverters._
import scala.collection.mutable.ArrayBuffer
import net.metrosystems.base.util.UFMLogger
import OMScreen.log

object OMScreen {
  val log = UFMLogger.namedLog(classOf[OMScreen].getCanonicalName()) 
}

/**
 * Main screen for OrderMaintenace, based on the selected type the respective panels will be loaded.
 */
class OMScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
  log.info("====== OMScreen ========")
  def pageCaption(): String = { getKeyVal("omTitle") }
  def content(): String = { "OM Screen" }
  
  val NO_TYP = "*"
  var tranEnd = ""
  var numFormat = NumberFormat.getNumberInstance(RootApp.getDBLocale4Number)
  var isOrderSchemaBtnDis: Boolean = true
  var isOrderSchemaBtnEnable: Boolean = false
  var isOrderSchemaBtnValDis: Boolean = false
  var isOrderSchemaBtnValEnable: Boolean = false
  var isFromSTAScreen : Boolean = false
  var isFomSAScreen : Boolean = false 
  var selectOrderNum: String = ""
  
  
  var storeInfoGlue: StoreInfoGlue = new StoreInfoGlue()
  val storeMD = RootApp.proxyMD.getStoreInfoMap().values.toList
  /* Load all existing stores */
  val omArtFunc = (stInfoEnty:StoreInfoEntity) => OMStoreSearchEntity(stInfoEnty.stNr, stInfoEnty.stName)
  var allStores : ListBuffer[OMStoreSearchEntity] = null;
   if (!isNewDist) 
  				{ allStores = (ListBuffer().++=:(storeInfoGlue.getAllStoresInfoMap().values.toList.map(ele => omArtFunc(ele)))).sortBy(_.id) } 
  					else 
  				{ allStores = (ListBuffer().++=:(storeMD.map(ele => omArtFunc(ele)))).sortBy(_.id) }
  var validate = new OMValidation(this)
  val assrtLi: List[AssortmentEntity] = rootSession.userAssortments
  
  val assortNameIdMap = HashMap(assrtLi map {a => (a.assrtName, a.projektID)} : _*)
  
  val OMUserRole =  validate.getOMUserRole(this)
  var filterImg = false
  var btnPanel: OMBaseButtonPanel = null
 
  //coms order number through rootApp
  val comsOrdNUm = RootApp.comsOrderBy
 
	val MoqPermap=RootApp.moqPercmap(rootSession.userAssortments)

  /* To decide whether the empty image need to be shown or not */
  var isDataExists = true;
  var dcDBList = RootApp.proxyMD.getDCInfoMap().keys.toList.map(s => s.toString())
  
  var tempModalOrdEnty: OMSOOrderEntity = null
  
  /* Filter -- Yellow Panel */
  var yelPanel: OMYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): OMYellowPanel = {
    if (yelPanel == null) { yelPanel = new OMYellowPanel("yellowPanel", pageParam, this) }
    yelPanel
  }

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(false)
  this.add(img)

  /* Button panel, get the required button panel */
  def buttonPanel = getButtonPanel
  def getButtonPanel() = {
    val selOrdType = getSelOrdType
    selOrdType match {
      case x if (x == null || x.trim().equals("")) => { btnPanel = new OMEmptyButtonPanel("buttonPanel", this) }
      case STOC_TYP_UI => {
        if (btnPanel == null || !(btnPanel.isInstanceOf[OMSOButtonPanel])) btnPanel = new OMSOButtonPanel("buttonPanel", this)
      }
      case STOC_DIST_TYP_UI => {
        if (btnPanel == null || !(btnPanel.isInstanceOf[OMSDButtonPanel])) btnPanel = new OMSDButtonPanel("buttonPanel", this)
      }
      case (RUSH_TYP_UI | BBXD_TYP_UI) => {
        if (btnPanel == null || !(btnPanel.isInstanceOf[OMXDButtonPanel])) btnPanel = new OMXDButtonPanel("buttonPanel", this)
      }
      case _ => { btnPanel = new OMEmptyButtonPanel("buttonPanel", this) }
    }
    btnPanel
  } //end of getButtonPanel

  /* 
   * Retrieve the selected filter entity from stock distribution screen on return
   */
  val preSelFlEnty = new UFMUtils().getOrderMaintenanceFilter(rootSession.userId())

  /** Add article search functionality */

  var modalform = new Form("modalform")
  var modal = new MSModalWindow("articleSearch")
  var articleSearch = new ArtSearchPanel(modal.getContentId(), modal, this)
  modal.setInitialWidth(810)
  modal.setInitialHeight(570)
  modal.setContent(articleSearch)

  modalform add modal
  this add modalform

  /* The lazy val is initialized on demand when first time they are used.
   * The pageParam variable calls determinePageParam method to set all the 
   * parameters that are needed for Stock Assignment. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method */
  lazy val pageParam = loadPageParams

  def loadPageParams = {
    if(preSelFlEnty != None) {
      /* Set the page parameters when coming back from supplier communication screen */
      pageParameters.set("paramsSavedFilter", preSelFlEnty.get.savedFilter)
      pageParameters.set("paramPUAR", preSelFlEnty.get.puar)
      pageParameters.set("paramAssortment", preSelFlEnty.get.assortment)
      pageParameters.set("paramOrderType", preSelFlEnty.get.disOrdTyp)
      pageParameters.set("paramDc", preSelFlEnty.get.dcNo)
      pageParameters.set("paramOrdNos", preSelFlEnty.get.ordNos)
      pageParameters.set("paramSuppNos", preSelFlEnty.get.suppNos)
      pageParameters.set("paramSuppName", preSelFlEnty.get.suppName)
      pageParameters.set("paramSupNo", preSelFlEnty.get.supNo)
      pageParameters.set("paramSupName", preSelFlEnty.get.supName)
      pageParameters.set("paramArtNos", preSelFlEnty.get.artNos)
      pageParameters.set("paramSgNr", preSelFlEnty.get.sgNr)
      pageParameters.set("paramSubSysNr", preSelFlEnty.get.subSysNr)
      pageParameters.set("paramArtDesc", preSelFlEnty.get.artDesc)
   	  pageParameters.set("paramMerchGrp", preSelFlEnty.get.merGroupId)
      pageParameters.set("paramSelStNos", preSelFlEnty.get.selStIdLi.mkString(","))
      pageParameters.set("paramStIdLbl", "")
      pageParameters.set("paramIsNewDist", preSelFlEnty.get.isNewDist)
      pageParameters.set("paramIsNotifiedStocOrds", preSelFlEnty.get.isNotifiedOrders)
      pageParameters.set("paramisrecievedOrders", preSelFlEnty.get.isrecievedOrders)
      pageParameters.set("paramisPreferredSt", preSelFlEnty.get.isPreferredSt)
      pageParameters.set("paramOrderView", preSelFlEnty.get.orderView)
      pageParameters.set("paramArtSelect", preSelFlEnty.get.artSelect)       
      pageParameters.set("paramOrderDay", if(preSelFlEnty.get.ordDay == null) "" else rootSession.dateFormat format preSelFlEnty.get.ordDay)
      pageParameters.set("paramDelDayFrom", if(preSelFlEnty.get.delDayFrom == null) "" else rootSession.dateFormat format preSelFlEnty.get.delDayFrom)
      pageParameters.set("paramDelDayUntil", if(preSelFlEnty.get.delDayUntil == null) "" else rootSession.dateFormat format preSelFlEnty.get.delDayUntil)
      pageParameters.set("isFromfilter", "true")
      pageParameters.set("paramDistributionKey", preSelFlEnty.get.getDistributionKey)
    } else if (rootPageParameters.getValues("paramPUAR").isEmpty()) {
      /* Capture the selected puar */
      val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
      rootPageParameters.set("paramPUAR", (selPuarOpt.isDefined) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false =>  rootSession.getEksg() })
      rootSession.capture.put(rootSession.sel_puar, rootSession.getEksg())
      
      /* Capture the selected assortment */
      val selAssort = if (rootSession.capture.get(rootSession.sel_assort).isDefined) rootSession.capture.get(rootSession.sel_assort).get + "" else ""
      val reqAssortment = validate.getPuarAssortment(rootPageParameters.get("paramPUAR").toInt(), assrtLi, selAssort)
      rootPageParameters.set("paramAssortment", reqAssortment)
      rootSession.capture.put(rootSession.sel_assort, rootPageParameters.get("paramAssortment").toString())
      
      //rootPageParameters.set("paramPUAR", rootSession.getEksg())
      rootPageParameters.set("paramOrderType", NO_TYP) //STOC_TYP
      rootPageParameters.set("paramOrderDay", ""/*rootSession.dateFormat format (DateUtil.getDate(""))*/)
      rootPageParameters.set("paramDelDayFrom", rootSession.dateFormat format (DateUtil.getNextDayDate()))
      rootPageParameters.set("paramDelDayUntil", rootSession.dateFormat format (DateUtil.getNextDayDate()))
      rootPageParameters.set("paramDc", if (dcDBList.size > 0) dcDBList.sorted.head else "")
      //rootPageParameters.set("paramAssortment", if (rootSession.userAssortments.size > 0) rootSession.userAssortments.head.assrtName else "")
      rootPageParameters.set("paramSelStNos", "")
      rootPageParameters.set("paramssavedfilter", "")
      rootPageParameters.set("paramStIdLbl", "")
      rootPageParameters.set("paramsSavedFilter", "")
      
      log.debug("created rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } else {
      log.debug("got rootPageParameters: " + rootPageParameters)
      /* Capture the selected puar */
      val selPuarStrValue = rootPageParameters.get("paramPUAR")
      rootSession.capture.put(rootSession.sel_puar, (selPuarStrValue.isNull()) match { case true => rootSession.getEksg(); case false => (selPuarStrValue.toString().toInt)})
      
      /* Capture the selected assortment */
      val selAssortStrValue = rootPageParameters.get("paramAssortment")
      val reqAssortment = (selAssortStrValue.isNull() || assrtLi.filter(_.assrtName.equalsIgnoreCase(selAssortStrValue.toString())).isEmpty) match { 
          case true => ""  
          case false => selAssortStrValue.toString() }
      rootSession.capture.put(rootSession.sel_assort,   reqAssortment)
      
      rootPageParameters
    } //end of user id check.

    rootPageParameters
  } //end of determinePageParam 

  def openModalSearch(component: Component, target: AjaxRequestTarget) {
    target.focusComponent(component)
   var articleSearch = new ArtSearchPanel(modal.getContentId(), modal, this)
  modal.setInitialWidth(810)
  modal.setInitialHeight(570)
  modal.setContent(articleSearch)
    /*
     * The Reason for:
     * 		target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;")
    modal.show(target)
    getSelOrdType match {
      case (RUSH_TYP_UI | BBXD_TYP_UI) =>  articleSearch.loadOrderMap(xdArtPnl.getArtDCOrderMap)
      case _ => /* No need to add order nos dynamically */
    }
  }

  /**
   * To get the filter entity
   */
  def getFilterEntity(): Option[OMFilterEntity] = {
    var entity: Option[OMFilterEntity] = None
    try {
      if (!rootPageParameters.getValues("paramPUAR").isEmpty() && preSelFlEnty == None) {
        val selSavedFilter   = pageParameters.get("paramsSavedFilter").toString()
        val selPuar = pageParameters.get("paramPUAR").toString().toInt
        val selAssortment = pageParameters.get("paramAssortment").toString()
        var selOrderType = pageParameters.get("paramOrderType").toString()
        val selDc = pageParameters.get("paramDc").toString()
        val selOrdNos = pageParameters.get("paramOrdNos").toString()
        val selSuppNos = pageParameters.get("paramSuppNos").toString()
        val selSuppName = pageParameters.get("paramSuppName").toString()
        val selSupName = pageParameters.get("paramSupName").toString()
        val selSupNo   = pageParameters.get("paramSupNo").toString()
        val selArtNos = pageParameters.get("paramArtNos").toString()
        val selSgNr = pageParameters.get("paramSgNr").toString()
        val selSubSysNr = pageParameters.get("paramSubSysNr").toString()
        val selArtDesc = pageParameters.get("paramArtDesc").toString()
        val selAssortmentID = pageParameters.get("paramArtDesc").toString()
        val isNewDist = pageParameters.get("paramIsNewDist")
        val isNotifiedOrders = pageParameters.get("paramIsNotifiedStocOrds")
        val isrecievedOrders = pageParameters.get("paramisrecievedOrders")
        val selStNos = pageParameters.get("paramSelStNos").toString()
        val orderView = pageParameters.get("paramOrderView").toString()
        val artSelect = pageParameters.get("paramArtSelect").toString()
        val merchGrp = pageParameters.get("paramMerchGrp").toString()
        val isPreferredSt = pageParameters.get("paramisPreferredSt")
        val isDistributionKey = pageParameters.get("paramDistributionKey")
       isOrderSchemaBtnDis = pageParameters.get("paramOrderSchemaBtnDis").toBoolean()
       isOrderSchemaBtnEnable = pageParameters.get("paramOrderSchemaBtnEnable").toBoolean()
       isOrderSchemaBtnValDis = pageParameters.get("paramOrderSchemaBtnValDis").toBoolean()
       isOrderSchemaBtnValEnable = pageParameters.get("paramOrderSchemaBtnValEnable").toBoolean()
        tranEnd = pageParameters.get("tranEnd").toString()
        isFromSTAScreen = if(!pageParameters.get("isSTASFilter").isNull())pageParameters.get("isSTASFilter").toBoolean() else false 
        isFomSAScreen = if(!pageParameters.get("isSAFilter").isNull())pageParameters.get("isSAFilter").toBoolean() else false
        val isFromFilter = pageParameters.get("isFromfilter").toString
        val selOrdDay = {
          if (pageParameters.get("paramOrderDay").toString == null || pageParameters.get("paramOrderDay").toString == "") null
          else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("paramOrderDay").toString)
        }

        val selDelDayFrom = {
          if (pageParameters.get("paramDelDayFrom").toString == null || pageParameters.get("paramDelDayFrom").toString == "") null
          else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("paramDelDayFrom").toString)
        }

        val selDelDayUntil = {
         
          /*
           *     UFM-572 SDCORP-242323 -- MCC DE UFM | Stock order Del day update is not possible in OM
           * */
         /* if (isFromFilter == "false" && selOrderType == RootAppConstants.STOC_DIST_TYP_UI) {
            if (pageParameters.get("newStockOrdDelDay").toString == null || pageParameters.get("newStockOrdDelDay").toString == "") null
            else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("newStockOrdDelDay").toString)
          } else {*/
            if (pageParameters.get("paramDelDayUntil").toString == null || pageParameters.get("paramDelDayUntil").toString == "") null
            else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("paramDelDayUntil").toString)
         // }
        
        }
         val chanDelday = {
          if (pageParameters.get("deldayDcNo").toString == null || pageParameters.get("deldayDcNo").toString == "") null
          else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("deldayDcNo").toString)
        }
         val changedDeldaysWithDc = {
          if (pageParameters.get("deldayDcNos").toString == null || pageParameters.get("deldayDcNos").toString == "") null
          else pageParameters.get("deldayDcNos").toString()
        }
        val prmBC = if(pageParameters.get("paramBC").toString()==null)"" else pageParameters.get("paramBC").toString()
    
  val selectedDcs = ArrayBuffer[String]()
      val paramDcList = pageParameters.get("paramDcList").toString()
      if (paramDcList != null && paramDcList.length() > 0) {
        selectedDcs.clear()
        paramDcList.split(",").foreach((selectedDc: String) => selectedDcs.append(selectedDc.trim))
      } else {
        selectedDcs.clear()
      }
        //log.info(" Assortement:" + selAssortment + " PUAR:" + selPuar)

        entity = Some(OMFilterEntity(selPuar, selAssortment, "", selDc, selOrdDay, selDelDayFrom, selDelDayUntil, selOrdNos
        					  , selSuppNos, selSuppName, selArtNos, selSgNr, selSubSysNr, selArtDesc,merchGrp)) 
        entity.get.prmBC_=(prmBC)
        entity.get.savedFilter=(selSavedFilter)
        entity.get._dcNos=(selectedDcs)
        entity.get.disOrdTyp_=(selOrderType)
        if(!isNewDist.isNull() && !isNewDist.isEmpty()) entity.get.isNewDist_=(isNewDist.toBoolean())
        if(!isNotifiedOrders.isNull() && !isNotifiedOrders.isEmpty()) entity.get.isNotifiedOrders_=(isNotifiedOrders.toBoolean())
         if(!isrecievedOrders.isNull() && !isrecievedOrders.isEmpty()) entity.get.isrecievedOrders_=(isrecievedOrders.toBoolean())
        entity.get.assortNameIdMap_=(assortNameIdMap)					  
        /* To set the logged in user id */
        entity.get.loggedInUserID_=(getLoggedInUserID())
        entity.get.supNo_=(selSupNo); entity.get.supName_=(selSupName)
        entity.get.orderView_=(orderView)
        entity.get.artSelect_=(artSelect)        
        /* To clear and reset the selected st ids */
        entity.get.selStIdLi.clear()
        if(selStNos != null && !(selStNos.trim().equals(""))) entity.get.selStIdLi.appendAll((selStNos.split(",")).toList)
        entity.get.changedDelDay = chanDelday
        if (!isNewDist.isNull() && !isNewDist.isEmpty() && changedDeldaysWithDc != null) {
          changedDeldaysWithDc.split(";").foreach { ele =>
            val dcdeldatemap = ele.toString().replaceAll("^\\(|\\)$", "").split(",")
            val dcdeldatemapdate = getSession().asInstanceOf[RootSession].dateFormat.parse(dcdeldatemap.last.toString)
            entity.get.dcDeldateMap.+=(dcdeldatemap.head.trim() -> DateUtil.df.format(dcdeldatemapdate))
          }
        } else if (chanDelday != null) {
          entity.get.dcDeldateMap.+=(selDc -> DateUtil.df.format(chanDelday))
        }
        entity.get.setDistributionKey_=(isDistributionKey.toBoolean())
        /** setting the selected puar and assortment into rootsession */
        rootSession.capture.put(rootSession.sel_puar, selPuar.toInt)
        rootSession.capture.put(rootSession.sel_assort,selAssortment)
        
      } else if (preSelFlEnty != None) {
        loadPageParams
        /* setting selected entity to null ,to avoid the immediate database call */
        entity = None
        setResponsePage(classOf[OMScreen], pageParameters)
      } //end of else 
      
      (entity != None) match {case true => entity.get.assrtPuarDbList_=(assrtLi.toArray); case false => /* Do nothing */}
    } catch {
      case e: Exception => log.debug("getSelFilterEntity failed:" ,e);
    } //end of try

    entity
  } //end of getFilterEntity

  /**
   * creating the DIV Blocks, so one can address the article and DC block in one call and the store Block
   */
  val showDataWmc = MSWebMarkupContainer("showData") (MSCompSettings(() => isDataExists, () => true))
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)

  val panel:Panel = getRequiredPanel
  showDataWmc add (panel)

  def getRequiredPanel(): Panel = {
    val selOrdType = getSelOrdType
    var result:Panel =  new OMEmptyPanel("OrdTypePanel")
    selOrdType match {
      case STOC_TYP_UI      => result = new OMSOPanel("OrdTypePanel", getLoggedInUserID, this)
      case STOC_DIST_TYP_UI => result = new OMSDPanel("OrdTypePanel", getLoggedInUserID, this)
      case (RUSH_TYP_UI | BBXD_TYP_UI) => result = new OMXDPanel("OrdTypePanel", getLoggedInUserID, this)
      case _ => /* Nothing to do*/
    }
    
    result
  }//end of getRequiredPanel
  
  
  /**
   * Switch additional filter image webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(isDataExists: Boolean): Unit = {
    img.setVisible(!isDataExists)
    this.isDataExists = isDataExists
  } //end of setVisibilityStatus 	

  /**
   * Article search specific parameters (params which are loaded while screen launch )
   */
  override def getArtSearchSpecificParams:ArtSearchParentParamEntity = {
    loadPageParams
    var selPuar = pageParameters.get("paramPUAR").toString().toInt
    val artSearchInfo = ArtSearchParentParamEntity(" ", selPuar)
    
    val selOrdType = getSelOrdType
    selOrdType match {
      case STOC_TYP_UI      => { artSearchInfo.className_=(OMScreen_SO) }
      case STOC_DIST_TYP_UI => { artSearchInfo.className_=(OMScreen_SD) }
      case RUSH_TYP_UI      => { artSearchInfo.className_=(OMScreen_RU) }
      case BBXD_TYP_UI      => { artSearchInfo.className_=(OMScreen_BBXD); 
                                 if(getFilterEntity != None) artSearchInfo.dt_=(getFilterEntity.get.getDelDate()) }
      case _ => log.debug("Unsupported order type in getArtSearchSpecificParams")
    }
    
    artSearchInfo
  } 
  
  /**
   * Article search specific parameters (params which are loaded dynamically based on some selection)
   */
  override def getArtSearchDymamicParams:Option[ArtSearchParentParamEntity] = {
    var selPuar = pageParameters.get("paramPUAR").toString().toInt
    var artSearchInfo = ArtSearchParentParamEntity(" ", selPuar)
    val selOrdType = getSelOrdType
    selOrdType match {
      case STOC_TYP_UI => { 
        artSearchInfo.className_=(OMScreen_SO) 
        if(panel != null && soPnl.selectedOrd != null) artSearchInfo.parentParam_=(Option(soPnl.selectedOrd))
      }
      case STOC_DIST_TYP_UI => { 
        artSearchInfo.className_=(OMScreen_SD)
        if (getFilterEntity != None) artSearchInfo.parentParam_=(getFilterEntity) 
      }
      case RUSH_TYP_UI => {
        artSearchInfo.className_=(OMScreen_RU)
        articleSearch.loadOrderMap(xdArtPnl.getArtDCOrderMap)
        if (articleSearch.getSelOrderNo != -1) {
          val selectOrder = articleSearch.getSelOrderNo
          artSearchInfo.parentParam_=(
            xdArtPnl._masterList.filter(me => (me.dcEntities.map(_.distOrderNo).contains(articleSearch.getSelOrderNo)) && me.dcEntities.filter(ele => ele.distOrderNo==articleSearch.getSelOrderNo).head._tid >0).headOption)
        }
      }
      case BBXD_TYP_UI => { 
        artSearchInfo.className_=(OMScreen_BBXD)
		articleSearch.loadOrderMap(xdArtPnl.getArtDCOrderMap)
        if (articleSearch.getSelOrderNo != -1) artSearchInfo.parentParam_=(
            xdArtPnl._masterList.filter(me => (me.dcEntities.map(_.distOrderNo).contains(articleSearch.getSelOrderNo)) && me.dcEntities.filter(ele => ele.distOrderNo==articleSearch.getSelOrderNo).head._tid >0).headOption)
      }
      
      case _ => log.debug("Unsupported order type in getArtSearchSpecificParams")
    }  
      
    Option(artSearchInfo)
  }
  
  /**
   * Get the selected article list from art search dialog 
   */
  override def setSelectedArticle(artSel: List[ArtResultEntity], target: AjaxRequestTarget) = {
    val selOrdType = getSelOrdType
    selOrdType match {
      case STOC_TYP_UI => { 
         log.info(s"${RootAppConstants.TRANS_BEGIN} OMSO Add article process started")
        val newSelartList = soPnl.readGlue.getNewArticles(artSel, soPnl.selectedOrd.suppNo, soPnl.selectedOrd.ordDay)
	    newSelartList.foreach(ele => ele.setChangeType(StateChangeType.ADD))
	    soPnl.addNewArticles(newSelartList)
	    soPnl.populateChildRecords(target, Option(soPnl.selectedOrd))
	    log.info(s"${RootAppConstants.TRANS_END} OMSO Add article process ended")
	    /* Set the btns status accordingly in button panel and reset the selection in article level for all orders */
	    if(newSelartList.size > 0) { 
	      soBtnPnl.setButtonStatus(STATUS_ADD); soBtnPnl.enableSaveStatus_=(true); soPnl.resetSelection 
	      target.add(soPnl.artWmc); target.add(soBtnPnl.wmc) 
	    }//end of size check
      } //end of so type

      case STOC_DIST_TYP_UI => {
        log.info(s"${RootAppConstants.TRANS_BEGIN} OMSD Add article process started")
        val tidProjArtIds = artSel.map(ele => "\'"+ ele.tid + ":" + ele.projArtId + "\'").mkString(",")
        val newSelArtList = sdArtPnl.readGlue.getSelectedAddArticles(tidProjArtIds)
        sdArtPnl.addNewArticles(newSelArtList)
        target.add(sdPnl.artWmc)
        log.info(s"${RootAppConstants.TRANS_END} OMSD Add article process ended")
      }//end of sd type
      
      case (RUSH_TYP_UI | BBXD_TYP_UI) => {
        log.debug("Sel Arts:" + artSel)
        log.info(s"${RootAppConstants.TRANS_BEGIN} OM RUSH/BBXD Add article process started")
        val tidProjArtIds = artSel.map(ele => "\'"+ ele.tid + ":" + ele.projArtId + "\'").mkString(",")
        val tplResult = xdArtPnl.readGlue.getSelAddArticles(artSel, xdArtPnl._masterList, selOrdType)
        xdArtPnl.addNewArticles(tplResult._1, selOrdType)
        xdBtnPnl.setButtonStatus(STATUS_ADD)
        xdBtnPnl.setArtSavebtnStatus(true)
        tplResult._2.nonEmpty match {
          case true => {
            showInfoMsg(this.getKeyVal("omArtDCStRelNotExists")+ "[" +tplResult._2.mkString("; ")+"]",target)
          }
          case _    => /**/ 
        } 
        xdPnl.artDCPanel._dcmasterList.clear()
        xdPnl.artDCPanel._dcmasterList.appendAll(xdPnl.getDCEntities)
        target.add(xdPnl.artWmc); target.add(xdBtnPnl.artwmc)
        log.info(s"${RootAppConstants.TRANS_END} OM RUSH/BBXD Add article process ended")
      }//end of sd type
      
      case _ => log.debug("Unsupported order type in getArtSearchSpecificParams")
    }
  }// setSelectedArticle
  
  /**
   * To do the initial operations of a page
   */


  def f10callbackFN = (target: AjaxRequestTarget) => {
    log.trace("f10 called ...")
   // target.focusComponent(save)
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    //save.onClick(target)
  }
  override def onInitialize() {
    log.info("entering onInitialize()")
    super.onInitialize()
    this add showDataWmc
   //     add(KeyBehavior(120, f10callbackFN))

    
    log.info("leaving onInitialize()")
    if(tranEnd !="" || tranEnd !=null){
    log.info(s"${tranEnd} OM submitparameters: " + pageParameters)
    pageParameters.remove("tranBegin", RootAppConstants.TRANS_BEGIN)
    }
  // add(KeyBehavior(120, f10callbackFN))
  }
//
//  def f10callbackFN = (target: AjaxRequestTarget) => {
//    log.trace("f10 called ...")
//    target.focusComponent(save)
//    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
//    save.onClick(target)
//  }
  /* Utility methods to fetch the required data/objects */
  def getSelDc = pageParameters.get("paramDc").toString().toInt
  def getSelOrdType = pageParameters.get("paramOrderType").toString()
  def getSelectedOrderView = pageParameters.get("paramOrderView").toString()

  def isBacktoStockView: Boolean = {
    val isStkView = pageParameters.get("isFromStockOrdView")
    if (!isStkView.isNull() && !isStkView.isEmpty()) isStkView.toBoolean() else false
  }
  
  def getStockOrdNewDelDay: Date = {
     if (pageParameters.get("newStockOrdDelDay").isNull() || pageParameters.get("newStockOrdDelDay").toString == "") null
     else  RootApp.dateFormat.parse(pageParameters.get("newStockOrdDelDay").toString)
  }

  def getOmSelStockFilter(): PageParameters = {
    val paramOm = rootSession.capture.get(rootSession.sel_om_filter)
    val omSelFilter = if (paramOm.isDefined) {
      rootSession.capture.put(rootSession.sel_om_filter, "")
      paramOm.get.asInstanceOf[PageParameters]
    } else {
      pageParameters.set("paramOrderType", RootAppConstants.STOC_TYP_UI)
      pageParameters.set("paramOrdNos", "")
      pageParameters
    }
    omSelFilter
  }
  
  def isNewDist:Boolean   = { 
    val isNewDist = pageParameters.get("paramIsNewDist")
    if(!isNewDist.isNull() && !isNewDist.isEmpty()) isNewDist.toBoolean()
    else false
  }
  
  def soBtnPnl = btnPanel.asInstanceOf[OMSOButtonPanel]
  def sdBtnPnl = btnPanel.asInstanceOf[OMSDButtonPanel]
  def xdBtnPnl = btnPanel.asInstanceOf[OMXDButtonPanel]
  
  def soPnl = panel.asInstanceOf[OMSOPanel]
  
  def sdPnl    = panel.asInstanceOf[OMSDPanel]
  def sdArtPnl = sdPnl.articlePnl
  def sdStPnl  = sdPnl.storePnl
  def sdArtOrdPnl = sdPnl.articleOrdPnl
  def sdArtOrdStPnl  = sdPnl.storeArtOrdPnl
  
  def xdPnl    = panel.asInstanceOf[OMXDPanel]
  def xdArtPnl = xdPnl.articlePnl
  def xdStPnl  = xdPnl.storePnl
  def xdDcPanel = xdPnl.artDCPanel
  
  /* Check user role is full access or read access, and is it history. */
  def isFullAccess :Boolean = validate.isFullAccess
  
  /* To check only whether user has full access or not */
  def isValiduser: Boolean = validate.isValidUser
}//end of class.