package net.metrosystems.ufm.supplierassignment

import java.sql.SQLException
import java.text.DecimalFormat
import java.text.DecimalFormatSymbols
import java.text.NumberFormat
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.mutableMapAsJavaMap
import scala.collection.mutable.ListBuffer
import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.DateUtil
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.calc.CalcRoutine
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.common.util.articlesearch.ArtSearchUtil.SuppAssignScreen
import net.metrosystems.ufm.common.util.articlesearch.comp.ArtSearchPanel
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtSearchParentParamEntity
import net.metrosystems.ufm.supplierassignment.comp.SAArtPanel
import net.metrosystems.ufm.supplierassignment.comp.SADCPanel
import net.metrosystems.ufm.supplierassignment.comp.SAStorePanel
import net.metrosystems.ufm.supplierassignment.comp.SAYellowPanel
import net.metrosystems.ufm.supplierassignment.entity.SAArtExchange
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import net.metrosystems.ufm.supplierassignment.entity.SACUDGlue
import net.metrosystems.ufm.supplierassignment.entity.SADCEntity
import net.metrosystems.ufm.supplierassignment.entity.SAFilterGlue
import net.metrosystems.ufm.supplierassignment.entity.SAOperations
import net.metrosystems.ufm.supplierassignment.entity.SAReadGlue
import net.metrosystems.ufm.supplierassignment.entity.SASelFilterEntity
import net.metrosystems.ufm.supplierassignment.entity.SAStoreEntity
import net.metrosystems.ufm.orderschema.osstoregroupmaintenance.entity.OSMaintenanceGroupGlue
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.supplierassignment.entity.SASelFilterEntity
import net.metrosystems.ufm.common.util.storeadlinfo.entity.StoreUFOInfoEntity
import net.metrosystems.ufm.storequantities.entity.SQOpenOrderArticleEntity
import net.metrosystems.ufm.common.util.storeadlinfo.entity.StoreUFOGlue
import scala.concurrent._
import ExecutionContext.Implicits.global
import scala.util.Success
import scala.util.Failure
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.vkpricemaintenance.VKPMScreen
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import org.springframework.beans.factory.annotation.Autowired
import org.apache.wicket.spring.injection.annot.SpringBean
import net.metrosystems.ufm.palfactor.service.PalFactorService
import net.metrosystems.base.util.UFMLogger
import SAScreen.log

object SAScreen {
  val log = UFMLogger.namedLog(classOf[SAScreen].getCanonicalName()) 
}

class SAScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
  log.info("====== Creating Supplier Assignment ========")
  //def pageCaption(): String = { "Supplier Assignment" }
  def pageCaption: String = getKeyVal("mainmenu_supplierassignment")
  def content(): String = { "Supplier Assignment Screen" }
  
  var tranEnd = ""

  var filterImg = false
  /** To decide whether the order no is displayed or not */
  val dcDatabaseList = RootApp.proxyMD.getDCInfoMap().keys.toList.map(s => s.toString())
  val osmgGlue = new OSMaintenanceGroupGlue(getLoggedInUserID)
  val islandStoreGroupsList = osmgGlue.loadGroups
  
  val dcMD = RootApp.proxyMD.getDCInfoMap()
  val dcDBList = new ListBuffer[String]()
  dcMD.foreach(eleDC => {
    dcDBList.append(eleDC._2.dcNr.toString())
  })
  val session = getSession().asInstanceOf[RootSession]
  val validate = new SAValidation(this)
  val sdf = RootApp.dateFormat
  val saFilterGlue = new SAFilterGlue()
  val operations = new SAOperations(this)
  var saArtEx: SAArtExchange = null
  var mdArtDcSaLb = ListBuffer[SAArticleEntity]()
  val calcRoutine = new CalcRoutine()
  var tempFltrEnty: SASelFilterEntity = null
  val decimalFormat = new DecimalFormat("##,###.##",new DecimalFormatSymbols(RootApp.getDBLocale4Number))
  decimalFormat.setMinimumIntegerDigits(1)
  decimalFormat.setMinimumFractionDigits(2)
  decimalFormat.setMaximumFractionDigits(2)
  
  var isSAFromFilter : Boolean = false
  var storePromoSet = Set[(ArtVarGeb, Int)]()
  var storePromoList = ListBuffer[Int]()
  
  val dateFormat = rootSession.dateFormat
  var dsdDeliveryDay = dateFormat.parse(dateFormat.format(new Date()))  
  //coms order number through rootApp
  val comsOrdNUm = RootApp.comsOrderBy 
  var isHistoryData = false
  var saReadGlue: SAReadGlue = null
  var sacudGlue: SACUDGlue = null
  var numFormat = NumberFormat.getNumberInstance(RootApp.getDBLocale4Number)
  var addedArtList = ListBuffer[ArtVarGeb]()
  var saleInfoList = ListBuffer[StoreUFOInfoEntity]()
  var openOrdList = ListBuffer[SQOpenOrderArticleEntity]()
  var salesOpenStockList =(ListBuffer[StoreUFOInfoEntity](),ListBuffer[SQOpenOrderArticleEntity]())
    
  var (artPage, pageArt) = (0, 0)
  
  @SpringBean
  var palSAFactorService:PalFactorService=_

   /** Get the list of available Assortments form the database related to BBXD,BBXDAUTO and BBXDDSD */
  //val assrtdbList: List[AssortmentEntity] = session.userAssortments.filter( ele => ele.assortType == RootAppConstants.BBXD || ele.assortType == RootAppConstants.BBXDAUTO || ele.assortType == RootAppConstants.BBXDDSD||ele.assortType == RootAppConstants.DSD)
  val assrtdbList: List[AssortmentEntity] = session.userAssortments.filter( ele => ele.isvalidDSDAsstrt==true &&(ele.assortType == RootAppConstants.BBXD || ele.assortType == RootAppConstants.BBXDAUTO || ele.assortType == RootAppConstants.BBXDDSD||ele.assortType == RootAppConstants.DSD))
 
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)
  
  /** To decide whether the search results need to be shown or not */
  var isArtDCBlockVisible = false
  var isStoreBlockVisible = false

  /** To decide whether the search results need to be shown by Level wise */
  var level = ""

  /** to get logged in user */
  val saUserRole = validate.getSAUserRole

  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: SAYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): SAYellowPanel = {
    if (yelPanel == null) { yelPanel = new SAYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel

  var btnPanel: SAButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: SAButtonPanel = {
    if (btnPanel == null) { btnPanel = new SAButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!isArtDCBlockVisible)
  img.setOutputMarkupId(true)
  img.setOutputMarkupPlaceholderTag(true)
  this.add(img)

  /**
   * Retrieve the selected DSD Order filter entity from supplier communication screen on return
   */
  val preSelFlEnty = null //getAssortInfoFromSession

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    if (mdArtDcSaLb.size == 0) {
      this.isArtDCBlockVisible = false
      img.setVisible(true)
    } else {
      this.isArtDCBlockVisible = true
      img.setVisible(false)
    }
    this.isStoreBlockVisible = false
  } //end of setVisibilityStatus

  /**
   * The lazy val is initialized on demand when first time they are used.
   * The pageParams variable calls determinePageParam method to set all the
   * parameters that are needed for Stock Assignment. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method
   */
  lazy val pageParams = loadPageParams

  def loadPageParams = {
    // val selAssortEntity = getAssortInfoFromSession
    var selAssortEntity: AssortmentEntity = null
    var selAssort = if (rootSession.capture.get(rootSession.sel_assort).isDefined) rootSession.capture.get(rootSession.sel_assort).get + "" else "*"
    if (!selAssort.equals("*") && !selAssort.trim.equals("")) {
      val assortOption = assrtdbList.filter(_.assrtName.equals(selAssort)).headOption
      selAssortEntity = assortOption match { case Some(x) => assortOption.get; case _ => selAssort = "*"; null }
    } 
    val od = session.dateFormat format new Date(System.currentTimeMillis())
    val isFromFilter = pageParameters.get("isFromFilter")
    val awq = false
    val swq = false
    if ((selAssortEntity != null && selAssortEntity.assortType != 2) && (isFromFilter.isNull() || (!isFromFilter.isNull() && !isFromFilter.toString.equals("true")))) {

      val filterEntity = saFilterGlue.loadAll(RootAppConstants.STAS, DateUtil.toSqlDate(od), selAssortEntity.projektID)
      /*Set initial store delivery day */
      val ddsid = session.dateFormat format {
        if (!filterEntity.isEmpty && filterEntity(0).deliveryDaySID != null) filterEntity(0).deliveryDaySID
        else new Date(System.currentTimeMillis())
      }
      /*Setting DC delivery day */
      val dddc = session.dateFormat format {
        if (!filterEntity.isEmpty && filterEntity(0).deliveryDayDC != null && !filterEntity(0).deliveryDayDC.before(session.dateFormat.parse(od))) filterEntity(0).deliveryDayDC
        else new Date(System.currentTimeMillis())
      }
      /*Set the initial cutoff time*/
      //val cut = if (!filterEntity.isEmpty() && filterEntity(0).cutOffTime > 0) filterEntity(0).cutOffTime.toString() else "1"

      rootPageParameters.set("asrt", selAssortEntity.assrtName)
      rootPageParameters.set("puar", selAssortEntity.puar.toString())
      rootPageParameters.set("pid", selAssortEntity.projektID.toString())
      rootPageParameters.set("periodFrom", sdf.format(selAssortEntity.validFrom))
      rootPageParameters.set("periodTo", sdf.format(selAssortEntity.validUntil))
      rootPageParameters.set("status", selAssortEntity.status)
      rootPageParameters.set("od", od)
      rootPageParameters.set("ddsid", ddsid)
      rootPageParameters.set("dddc", dddc)
      rootPageParameters.set("cut", "1")
      rootPageParameters.set("awq", awq)
      rootPageParameters.set("swq", swq)
      rootPageParameters.set("qg", "")
      rootPageParameters.set("paramMerchGrp","")
      rootPageParameters.set("supp", "")
      rootPageParameters.set("assortType", selAssortEntity.assortType)
      if(selAssortEntity.isSplitAllowed)rootPageParameters.set("stgrpname", RootAppConstants.SPLIT_BASIC) else rootPageParameters.set("stgrpname", "")
      rootPageParameters.set("isSplitAllowed",  selAssortEntity.isSplitAllowed)
    } else if (rootPageParameters.getValues("puar").isEmpty()) {
      val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
      val selPuar = (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false => rootSession.getEksg() }
      val saPuarSet = assrtdbList.sortWith((a, b) => a.puar < b.puar).groupBy(_.puar).keySet
      // val selAssort = if (rootSession.capture.get(rootSession.sel_assort).isDefined) rootSession.capture.get(rootSession.sel_assort).get + "" else "*"
      rootPageParameters.set("puar", saPuarSet.contains(selPuar) match {
        case true => selPuar
        case _ => if(saPuarSet.size >=1) saPuarSet.head else 0
      })
      rootPageParameters.set("asrt", selAssort)
      rootPageParameters.set("pid", "")
      rootPageParameters.set("periodFrom", "")
      rootPageParameters.set("periodTo", "")
      rootPageParameters.set("status", "")
      rootPageParameters.set("od", od)
      rootPageParameters.set("ddsid", "")
      rootPageParameters.set("dddc", "")
      rootPageParameters.set("cut", "1")
      rootPageParameters.set("awq", awq)
      rootPageParameters.set("swq", swq)
      rootPageParameters.set("qg", "")
      rootPageParameters.set("paramMerchGrp","")
      rootPageParameters.set("supp", "")
      rootPageParameters.set("stgrpname", "")
      rootPageParameters.set("assortType","0")
    } else rootPageParameters
    rootPageParameters
  } //end of determinePageParam 

  /**
   * To get the filter entity
   */
  def getSelFilterEntity(): SASelFilterEntity = {
    var entity: SASelFilterEntity = null
    val isFromFilter = pageParameters.get("isFromFilter").toString
    val isVKFromfilter = pageParameters.get("isVKFromfilter").toString
     isSAFromFilter = pageParameters.get("isSAFilter").toBoolean()
    log.debug("isFromFilter:" + isFromFilter + " preSelFlEnty:" + preSelFlEnty)
    if (isFromFilter != null && isFromFilter.equals("true")||(isVKFromfilter != null && isVKFromfilter.equals("true")) || ( isSAFromFilter == true)) {
      val projektID = pageParameters.get("pid").toString()
      val assortment = pageParameters.get("asrt").toString()
      val puar = pageParameters.get("puar").toString()
      val orderDay = session.dateFormat.parse(pageParameters.get("od").toString)
      val delDayDC = if (pageParameters.get("dddc").toString().trim().equals("")) null else session.dateFormat.parse(pageParameters.get("dddc").toString())
      val delDaySID = pageParameters.get("ddsid").toString
      val cutOffTime = pageParameters.get("cut").toString
      val artWithQuant = pageParameters.get("awq").toBoolean
      val storesWithQuant = pageParameters.get("swq").toBoolean
      val qtyGap = pageParameters.get("qg").toString()
      val sgNrs = pageParameters.get("sgno").toString()
      val artNrs = pageParameters.get("artno").toString()
      val subSysNrs = pageParameters.get("subsysno").toString()
      val artDesc = pageParameters.get("artdesc").toString()
      val merchGrp = pageParameters.get("paramMerchGrp").toString()
      val suppliers = pageParameters.get("supp").toString()
      val status = pageParameters.get("status").toString()
      val assortType = pageParameters.get("assortType").toString
      val pageNo= if (!pageParameters.get("pageNo").isNull()) pageParameters.get("pageNo").toString else "0"
     
      val proValidFrom = session.dateFormat.parse(pageParameters.get("periodFrom").toString)
      val proValidUntil = session.dateFormat.parse(pageParameters.get("periodTo").toString)
       tranEnd = pageParameters.get("tranEnd").toString()
      val stGropName = pageParameters.get("stgrpname").toString()

      //log.debug(" Assortement:" + assortment + " PUAR:" + puar)
      //log.debug("ProjectID:" + projektID + "OrderDay:" + orderDay + " DeliveryDaySID:" + delDaySID)

      //set the default DSD delivery date
      dsdDeliveryDay = dateFormat.parse(delDaySID)
      
      entity = SASelFilterEntity(projektID.toInt, assortment, puar.toInt, orderDay, delDaySID, cutOffTime,
        artWithQuant, storesWithQuant, qtyGap, sgNrs, artNrs, subSysNrs, artDesc,merchGrp, suppliers, delDayDC)

      entity.status_=(status); 
      entity.proValidFrom_=(proValidFrom); 
      entity.proValidUntill_=(proValidUntil);
      entity.assortType_=(assortType.toInt)
      entity.userID_=(rootSession.userId()); entity.storeGroupName_=(stGropName)      
      entity.storeGroupName.nonEmpty match {
        case true =>  {
          val selIslandStgLi = islandStoreGroupsList.filter(_.groupName.equalsIgnoreCase(entity.storeGroupName))
          if(selIslandStgLi.nonEmpty) { entity.storeGroupID_=(selIslandStgLi.head.groupID) } else entity.storeGroupID = None
        }
        case false => entity.storeGroupID = None
      }

      val headOption=assrtdbList.filter(_.projektID==projektID.toInt).headOption
      headOption match{
        case Some(x) => entity.isSplitAllowed_=(headOption.get.isSplitAllowed)
        case _ => entity.isSplitAllowed_=(false) 
      }
      
      log.debug("entity.isSplitAllowed"+entity.isSplitAllowed)

      /** setting the selected puar and assortment into rootsession */
      rootSession.capture.put(rootSession.sel_puar, puar.toInt)
      rootSession.capture.put(rootSession.sel_assort, assortment)
      
       if(pageNo!=null){      
         entity.pageNo=pageNo.toInt
      }
      
    }
    
    entity
  } //end of getFilterEntity

  val selFLEnty = getSelFilterEntity
  /**Check user have rights to modify or Only Read Permissions */ /*
  var isAccessAllow = (isFullAccess && ! (selFLEnty != null && selFLEnty.cutOffTime.equals("1+2")))*/

  //Get the SA data from database
  getSATreeEntities()

  def getSATreeEntities(): Unit = {
    if (selFLEnty != null) {
      try {
        mdArtDcSaLb = getSAReadGlue.getArticles()
        //Defect 40624 - Enhance store sub screens in SA, STAS and OM by helpful attributes from SQS
        if (RootApp.isUFOAttributesReq && !mdArtDcSaLb.isEmpty) {
          new StoreUFOGlue().getSalesOpenStockInfo(mdArtDcSaLb.groupBy(_.avg).keySet, selFLEnty.puar).onComplete {
            case Success(temp) => { salesOpenStockList = temp; log.debug("@@@@ salesOpenStockList Data reloaded") }
            case Failure(list) =>
          }
        }

        if (!mdArtDcSaLb.isEmpty) {
          val dt = getSession().asInstanceOf[RootSession].dateFormat.parse(getSelFilterEntity.deliveryDaySID)
          new PromotionInfoGlue().getPromoStoreIds(Set.empty ++ mdArtDcSaLb.groupBy(_.avg).keySet, dt).onComplete {
            case Success(x)  => storePromoSet = x
            case Failure(ex) =>
          }
        }
        doHistoryDataCheck(selFLEnty.orderDay, selFLEnty.cutOffTime)
      } catch {
        case se: SQLException =>
          log.error("Loading article is failed :", se)
          mdArtDcSaLb = ListBuffer[SAArticleEntity]()
          showMsg("In memory data not loaded.Please contact Administrator...", "error")
        case e: Exception =>
          log.error(" Loading article is failed :", e)
          mdArtDcSaLb = ListBuffer[SAArticleEntity]()
          showMsg("In memory data not loaded.Please wait for while...", "error")
      }
    }
  }
  
  
 

  
    def showVKPMScreen(target: AjaxRequestTarget) = {     
    log.debug("VKPMScreen from STGScreen")   
      var navigationArticles=saArtList._masterList.filter(_.getSPSMCheck)      
      if(navigationArticles.filter(_.avg.equals(getSelectedArticle.avg)).size>0){
        
      }
      else{
        navigationArticles.+=(getSelectedArticle())
      }
    var totalDcList=navigationArticles.map(_.dcList.map(_.dcNo)).flatten.distinct 
    val naviMap= prepareNavigationString(navigationArticles)
    var filterEtity = getSelFilterEntity
    var submitPageParams = new PageParameters()  
    val selectedArticle=getSelectedArticle()
    submitPageParams.set("isSAFilter", true)
    submitPageParams.set("isFromFilter", false)
    submitPageParams.set("paramPUAR", filterEtity.puar)
    submitPageParams.set("paramProName", filterEtity.assrtName)
    submitPageParams.set("pid", filterEtity.projektID)
    submitPageParams.set("pageNo",saArtList.artListDataView.getCurrentPage )
    if (totalDcList.size> 0) {
          val dcNr = totalDcList.mkString(",")
          submitPageParams.set("paramDC",dcNr)
        } else submitPageParams.set("paramDC", dcDBList.mkString(","))

        if (totalDcList.size> 0) {
          submitPageParams.set("paramDcList",totalDcList.mkString(","))
        } else submitPageParams.set("paramDcList", "")   
        submitPageParams.set("paramstoreGroups", filterEtity.storeGroupName)
        submitPageParams.set("paramstoreGroupId", (if(filterEtity.storeGroupID.isDefined)filterEtity.storeGroupID else 0))
        submitPageParams.set("paramartNos", if (navigationArticles.size == 0) "" else navigationArticles.map(_.artNr).distinct.mkString(","))
       // submitPageParams.set("paramartDesc", if (selectedArticle.desc== null) "" else selectedArticle.desc) 
       submitPageParams.set("paramVarNos", if (navigationArticles.size == 0) "" else navigationArticles.map(_.varNr).distinct.mkString(","))
      submitPageParams.set("paramGebiNos", if (navigationArticles.size == 0) "" else navigationArticles.map(_.gebiNr).distinct.mkString(","))
    /* Open the VKPMScreen screen */
      submitPageParams.set("paramNaviMap", if (naviMap == null) "" else naviMap)
    setResponsePage(classOf[VKPMScreen], pageParameters.mergeWith(submitPageParams))

  }
  

    
    
  def prepareNavigationString( navigationArticles: ListBuffer[SAArticleEntity]):String={
   
    
  val resultStr  =navigationArticles.map(
    
        ele=>ele.avg.artNo+":"+ele.avg.varNo+":"+ele.avg.gebNo+"&"+ele.dcList.map(_.dcNo).mkString(":")
    ).mkString(",")
    
    resultStr
  }
    
    
  /**
   * To know whether the screen is launched as history data or not, based on the order date.
   * 1. If the order date is previous date - the screen will open on read mode.
   * 2. Even though the order date is today, if user is having only read role, the screen will open in read mode.
   * 3. If user selects cutoff time as 1+2, it will be treated as history, no operation is possible.
   * 4. if export is already done - the screen will open on read/history mode.
   */
  def doHistoryDataCheck(orderDay: java.util.Date, cutoffTime: String): Boolean = {
    if (isFullAccess) {
      isHistoryData = (!(DateUtil.isSameDay(orderDay, new Date())) || orderDay.compareTo(new Date()) > 0 || cutoffTime.equals("1+2"))
      if (!isHistoryData) isHistoryData = operations.isProExported()
    } else isHistoryData = true
    isHistoryData
  } //end of history check.

  /**
   * creating the DIV Blocks, so one can address the DSD article Block
   */
  val artDcBlock = new WebMarkupContainer("artDcBlock") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isArtDCBlockVisible)
    }
  } //end of artDcBlock wmc def   
  artDcBlock.setOutputMarkupId(true)
  artDcBlock.setOutputMarkupPlaceholderTag(true)

  val storeBlock = new WebMarkupContainer("storeBlock") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isStoreBlockVisible)
    }
  } //end of storeBlock wmc def   
  storeBlock.setOutputMarkupId(true)
  storeBlock.setOutputMarkupPlaceholderTag(true)

  /* Article table */
  val saArtList = new SAArtPanel("saArtPanel", mdArtDcSaLb, this)
  saArtList.setOutputMarkupId(true)
  artDcBlock add saArtList

  var liDCEntities = ListBuffer[SADCEntity]()
  /* To show the list of DCs for a first article record if any */
  if (mdArtDcSaLb != null && mdArtDcSaLb.size > 0) {
    //liDCEntities.appendAll(saArtList.selectedArticle.dcList)
    //temp only
      //liDCEntities.++=(saArtList._masterList.head.dcList) 
      if(isSAFromFilter){
       val pageNum = saArtList.artListDataView.getCurrentPage().toInt
       val itemsperpage = saArtList.artListDataView.getItemsPerPage.toInt
       val currentArtIndex = (pageNum) * (itemsperpage)
       if(saArtList._masterList.size > currentArtIndex){
        saArtList.selectedArticle =saArtList. _masterList(currentArtIndex)
        liDCEntities.++=(saArtList.selectedArticle.dcList)
       }
     }else{ 
       liDCEntities.++=(saArtList._masterList.head.dcList)
     }
  }
  
  val dcList= saArtList._masterList.flatMap { ele => ele.dcList }.map(ele=>ele.dcNo).distinct

 dcList.foreach(ele=>{   
  var tDate=(ele,DateUtil.df.format(getSACUDGlue.calLeadtimeCorrDelDateForDC(ele,selFLEnty.orderDay,DateUtil.getDate(selFLEnty.deliveryDaySID) )))
  selFLEnty.dcDeldateMap.+=(tDate)
   })

  val saDCPanel = new SADCPanel("saDCPanel", liDCEntities, this)
  saDCPanel.setOutputMarkupId(true)
  if(selFLEnty !=null && selFLEnty.assortType == RootAppConstants.BBXDDSD)
  saDCPanel.setVisible(false)
    
  artDcBlock add saDCPanel

  /* Store table */
  val saStorePanel = new SAStorePanel("saStorePanel", Map[Int, List[SAStoreEntity]](), this)
  storeBlock add saStorePanel

  /* Exchange Article dialogue */
  val mainPage = this
  var modalform = new Form("modalform")
  var modal = new MSModalWindow("modalsearch")
  modal.setInitialWidth(920)
 // modal.setUseInitialHeight(false)
  modal.setInitialHeight(100)
  //modal.setContent(artSearch)

  modalform add modal
  mainPage.add(modalform)

  //change the visibility
  setVisibilityStatus

  /** Add article search functionality */

  def openModal(component: Component, target: AjaxRequestTarget) {
    target.focusComponent(component)
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  }

  /**
   * To open the search article panel.
   */
  def callModalPanel(target: AjaxRequestTarget): Unit = {
    log.debug("Add article Modal Panel  called......")
    try {
      var articleSearch = new ArtSearchPanel(modal.getContentId(), modal, this)
      articleSearch.onExecute(target)
      modal.setInitialWidth(810)
      modal.setInitialHeight(570)
      modal.setContent(articleSearch)
      openModal(articleSearch, target)
    } catch { case e: Throwable => log.error("Add Article callModalPanel failed..."); throw e }

  }
  
  /**
   * Open Send to DSD Modal Panel
   */
  def callDsdModalPanel(target: AjaxRequestTarget): Unit = {
    log.debug("Send to DSD Modal Panel  called......")
    try {
      var sendToDsdModal = new SendToDsdModalPanel(modal.getContentId(), modal, this)
      //sendToDsdModal.onExecute(target)
      modal.setInitialWidth(600)
      modal.setInitialHeight(400)
      modal.setContent(sendToDsdModal)
      openModal(sendToDsdModal, target)
    } catch { case e: Throwable => log.error("Send to DSD callModalPanel failed..."); throw e }

  }

  /**
   * Article search specific parameters (params which are loaded while screen launch )
   */
  override def getArtSearchSpecificParams: ArtSearchParentParamEntity = {
    loadPageParams
    val selPuar = pageParameters.get("puar").toString().toInt
    val saEntiy = selFLEnty
    val artSearchInfo = ArtSearchParentParamEntity(SuppAssignScreen, selPuar)
    artSearchInfo.parentParam_=(Option(saEntiy))
    artSearchInfo
  }

  /**
   * Article search specific parameters (params which are loaded dynamically based on some selection)
   */
  override def getArtSearchDymamicParams: Option[ArtSearchParentParamEntity] = {
    val selPuar = pageParameters.get("puar").toString().toInt
    val artSearchInfo = ArtSearchParentParamEntity(SuppAssignScreen, selPuar)
    Option(artSearchInfo)
  }

  /**
   * Get the selected article list from art search dialog
   */
  override def setSelectedArticle(artSel: List[ArtResultEntity], target: AjaxRequestTarget) = {
    log.info("selected article size :" + artSel.size)
    try {
      if (artSel.size > 0) {
        val result = getSACUDGlue.saveNewArtDcStList(artSel, getSelFilterEntity)
        addedArtList = result._2
        buttonPanel.operation.doArtDCRefresh(target)
        if (result._1.size > 0) result._1.foreach(params => showInfoMsg(getKeyValue(params.containsKey("NotAdded") match { case true => "noDelDayDefined"; case _ => "artAdded" }, params), target))
      }
    } catch {
      case se: SQLException =>
        log.error(" ADD ART is failed :" , se)
        showMsg("Add Art Operation aborted...", "error")
      case e: Exception =>
        log.error(" ADD ART is failed :" ,e)
        showMsg("Add Art Operation aborted...", "error")
    }

  } // setSelectedArticle

  /**
   * Method to view the Article, DC info
   */
  def showArtDCView(target: AjaxRequestTarget) = {
    this.isArtDCBlockVisible = true
    this.isStoreBlockVisible = false

    val currSelArt = saArtList.selectedArticle
    saArtList.currArtIndex_=(saArtList._masterList.indexOf(currSelArt))

    //selects the navigated article of SA store view
    //val (artPage, pageArt) = (saArtList.currArtIndex / saArtList.pageSize, saArtList.currArtIndex % saArtList.pageSize)
    artPage = saArtList.currArtIndex / saArtList.pageSize
    pageArt = saArtList.currArtIndex % saArtList.pageSize + 1
    saArtList.artListDataView.setCurrentPage(artPage)
    saArtList.currArtOnPaginatorIndex_=(pageArt)

    target.add(artDcBlock)
    saArtList.populateChildRecords(target, currSelArt)
    target.add(storeBlock)

    // for focussing 
    //target.appendJavaScript("var txtfield=$('input.[tabIndex=" + (saArtList.currArtOnPaginatorIndex + 1) + "-1" + "]');$(txtfield).select();")
    //target.appendJavaScript("$('tr[name=articleRow]').filter(function(){ return $(this).attr('tabIndex') == '" + (saArtList.currArtIndex + 1) + "'; }).click();")
    
    if(artPage != 0) target.appendJavaScript("$('input[name=next]').click();")//target.appendJavaScript("$('span[name=pageNumber]').filter(function(){ return $(this).text() == '" + (artPage + 1) + "'; }).parent().click()")
    else target.appendJavaScript("$('#pageList > tbody').find('tr[tabindex=" + pageArt + "]').click();")
    
    setBtnVisibility(true, target)

  } //end of changeToMainView

  /**
   * Method to view the store info
   */
  def showStoreView(target: AjaxRequestTarget,isSaveReq:Boolean) = {
    //hide the article-DC view and display the store view
    this.isArtDCBlockVisible = false
    this.isStoreBlockVisible = true
    target.add(artDcBlock)
    target.add(storeBlock)
    if(isSaveReq) btnPanel.setStoreSaveBtnStatus(isSaveReq, target)
    btnPanel.setBtnVisibility(false, target)
   // saStorePanel.setArticlesStoresStock(getSelectedArticle())
  } //end of showStoreView

  /* To enable/disable the save button */
  def setBtnVisibility(isArtDCView: Boolean, target: AjaxRequestTarget) = {
    btnPanel.setBtnVisibility(isArtDCView, target)
  }

  /**
   * To get the selected article, in artcle panel.
   */
  def getSelectedArticle(): SAArticleEntity = {
    saArtList.selectedArticle
  }

  /**create Glue object with selected filter entity*/
  def getSAReadGlue = {
    
    if (saReadGlue == null) saReadGlue = new SAReadGlue(selFLEnty,palSAFactorService)
    saReadGlue
  } //end of getDsdGlue

  /**create Glue object with selected filter entity*/
  def getSACUDGlue = {
    if (sacudGlue == null) sacudGlue = new SACUDGlue(selFLEnty)
    sacudGlue
  } //end of getSACUDGlue

  def showMsg(msg: String, msgType: String): Unit = {
    msgType match {
      case "info" => info(msg)
      case "error" => error(msg)
      case _ => "Not supported type"
    } //end of match
    add(feedbackPanel)
  } //end of showMsg  

  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.debug("entering onInitialize()")
    super.onInitialize()
    this add artDcBlock
    this add storeBlock
    log.debug("leaving onInitialize()")
    if (tranEnd != "" || tranEnd != null) {
      log.info(s"${tranEnd} submitparameters: " + pageParameters)
      pageParameters.remove("tranBegin", RootAppConstants.TRANS_BEGIN)
    }
  } //end of onInitialize

  def getAssortInfoFromSession(): AssortmentEntity = {
    val proInfo = session.capture.get(session.sel_assortment)
    val enty = proInfo match {
      case Some(x) => proInfo.get.asInstanceOf[AssortmentEntity]
      case _ => null
    }
    enty
  }

  /**Set the Assortment in session*/
  def setProjectInSession(ae: AssortmentEntity) = {
    session.capture.put(session.sel_assortment, ae)
    session.capture.put(session.sel_assort, ae.assrtName)
  } //setProjectInSession

  /* def setOrderButtonStatus() = {
    try {
      val isNewOrdersExist = getSAReadGlue.getOrderStatus("'NEW', 'NOTIFIED'")
      if (isNewOrdersExist) { buttonPanel.enableNotifySuppStatus_=(true); buttonPanel.enableSendOrdStatus_=(true); buttonPanel.enableExportStatus_=(false) }
      else {
        val isOrderedOrdersExist = getSAReadGlue.getOrderStatus("'ORDERED', 'EXP_TD','EXP_MDLS'")
        val isNewExpPreOrdersExist = getSAReadGlue.getPreOrderStatus()

        if (isOrderedOrdersExist) { buttonPanel.enableNotifySuppStatus_=(false); buttonPanel.enableSendOrdStatus_=(false); buttonPanel.enableExportStatus_=(true) }
        else if (isNewExpPreOrdersExist._1 && !isNewExpPreOrdersExist._2) { buttonPanel.enableNotifySuppStatus_=(false); buttonPanel.enableSendOrdStatus_=(false); buttonPanel.enableExportStatus_=(true) }
        else if (isNewExpPreOrdersExist._2) { buttonPanel.enableNotifySuppStatus_=(false); buttonPanel.enableSendOrdStatus_=(false); buttonPanel.enableExportStatus_=(false) }
        else {
          val isExpOrdersExist = getSAReadGlue.getOrderStatus("'EXP'")
          if (isExpOrdersExist) { buttonPanel.enableNotifySuppStatus_=(false); buttonPanel.enableSendOrdStatus_=(false); buttonPanel.enableExportStatus_=(false) }

        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("setOrderButtonStatus() operation isfailed" ,sqlE)
      }
      case e: Exception => {
        log.error("setOrderButtonStatus() operation is failed" ,e)
      }
    }
  }
*/

  /**setting sales info and open stock info to store entites*/
  def setSalesOpenStockInfo(storeList: ListBuffer[SAStoreEntity], selArtEnty: SAArticleEntity) {
    var salesInfoMap = ListBuffer[StoreUFOInfoEntity]()
    storeList.foreach { stEntity =>
      {

        /**setting sales info to store entity*/
        val stSalesList = salesOpenStockList._1.filter(ele => ele.avg == selArtEnty.avg && ele.storeHierLfd == stEntity.storeHierLfd)
        if (!stSalesList.isEmpty) {
          stEntity.standardSales = stSalesList.head.standardSales
          stEntity.promoSales = stSalesList.head.promoSales
          stEntity.storeStock_=(stSalesList.head.storeStock)
        }

        storePromoSet.groupBy(_._1).get(selArtEnty.avg) match {
          case Some(x) =>
            storePromoList.clear(); x.foreach(ele => storePromoList += ele._2)
          case None => //
        }

       /* *//**setting sales info to store entity*//*
        mainPage.SaleInfoList.contains(selArtEnty.avg) match {
          case true => {
            val artEntity = mainPage.SaleInfoList.get(selArtEnty.avg).get
            artEntity.contains(stEntity.storeHierLfd) match {
              case true => {
                stEntity.standardSales = artEntity.get(stEntity.storeHierLfd).get.standardSales
                stEntity.promoSales = artEntity.get(stEntity.storeHierLfd).get.promoSales
              }
              case false =>
            }
          }
          case false =>
        }*/

        /**setting open stock info to store entity*/
        val stOpenOrdList = salesOpenStockList._2.filter(ele => ele.avg == selArtEnty.avg && ele.storeHierLfd == stEntity.storeHierLfd)
        if (!stOpenOrdList.isEmpty) {
          stEntity.openOrdersToday_=(stOpenOrdList.filter(_.deliveryDate == DateUtil.today).foldLeft(0f)(_ + _.OrdQty))
          stEntity.openOrdersFuture_=(stOpenOrdList.filter(ele => DateUtil.isFutureDate(ele.deliveryDate)).foldLeft(0f)(_ + _.OrdQty))
        }

      }
    }
  }

  /**setting open stock info to store entity*/ /*
  def setOpenStockInfo(storeList: ListBuffer[SAStoreEntity], selArtEnty: SAArticleEntity) {
    storeList.foreach { stEntity =>
      {
        val stOpenOrdList = mainPage.openOrdList.filter(ele => ele.avg == selArtEnty.avg && ele.storeHierLfd == stEntity.storeHierLfd)
        if (!stOpenOrdList.isEmpty) {
          stEntity.openOrdersToday_=(stOpenOrdList.filter(_.deliveryDate == DateUtil.today).foldLeft(0f)(_ + _.OrdQty))
          stEntity.openOrdersFuture_=(stOpenOrdList.filter(ele => DateUtil.isFutureDate(ele.deliveryDate)).foldLeft(0f)(_ + _.OrdQty))
        }
      }

    }
  }*/

  def doKeyDist(target: AjaxRequestTarget) = {

    val artListWithQtyGap = saArtList._masterList.filter(x => x.dcList.filter { x => x.quantityGap > 0 }.size > 0)
    val selArt = saArtList.selectedArticle
    artListWithQtyGap.foreach { saArtEnty =>
      saArtList.selectedArticle = saArtEnty
      var diffQty = saArtEnty.orderQuantity - saArtEnty.wishQuantity
      var stkdif = if (saArtEnty.stockOrderQuantity >= diffQty) diffQty else saArtEnty.stockOrderQuantity
      var dca = saArtEnty.dcList.filter { _._quantityGap > 0 }.map { x => x.dcNo }
      //do compute on stock order level first to adjust the pust qty
      if (stkdif > 0) {
        saArtEnty.dcList.foreach { x =>
          x.stockList.foreach {
            saOrd => saArtList.doRunCalcRoutine(target, RootAppConstants.DC, saOrd, dcNo = x.dcNo, iskey = true)
          }
        }
      }
      //compute on supplier orders level if pust difference is more than stock qty diff
      if (diffQty != stkdif) {
        saArtEnty.dcList.foreach { x =>
          x.supplierList.foreach {
            saOrd => saArtList.doRunCalcRoutine(target, RootAppConstants.DC, saOrd, dcNo = x.dcNo, iskey = true)
          }
        }
      }

      saArtList.populateChildRecords(target, saArtEnty)
    }
    buttonPanel.enableArtDcSaveStatus_=(true); buttonPanel.enableNotifySuppStatus_=(true)
    buttonPanel.enableSendOrdStatus_=(true); buttonPanel.enableStoreSaveStatus_=(true)
    val artls = saArtList._masterList

    saArtList.selectedArticle=selArt
    val index = artls.indexOf(selArt)
    val iskey = artls.filter { x => x.dcList.filter { x => x.quantityGap > 0 }.size > 0 }.size > 0
    mainPage.buttonPanel.setArtDcKeyDist(iskey, target)
    target add buttonPanel.stWmc
    target add buttonPanel.artWmc
    target add saArtList.mainwmc
    saArtList.artSelRow = index + 1
    saArtList.currArtOnPaginatorIndex = index + 1
    saArtList.currArtIndex = index
    removeMsg(target)
  }
  
  /**check user role is full access or read access */
  def isFullAccess: Boolean = if (saUserRole == UserRole.FULLACCESS) true else false
  
  /**
   * To get the traffic light signal related code.
   */
  def getSignalCode(param: Boolean): Byte = if (param) 1 else 2
  
}//end of class.