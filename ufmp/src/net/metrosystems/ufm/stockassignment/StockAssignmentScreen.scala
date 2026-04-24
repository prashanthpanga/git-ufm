package net.metrosystems.ufm.stockassignment

import java.text.NumberFormat
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.{mutableMapAsJavaMap, seqAsJavaList}
import scala.collection.mutable.{HashMap, ListBuffer}
import org.apache.wicket.RestartResponseException
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.model.Model
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.DateUtil._
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.{RootApp, RootAppConstants, RootWebpage}
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.welcome.Welcome
import net.metrosystems.ufm.common.calc.{ArtVarGeb, CalcRoutine}
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.stockassignment.comp.{StockAssignAddArticle, StockAssignDCPanel, StockAssignStorePanel, StockAssignmentArtList, StockAssignmentFilterPanel}
import net.metrosystems.ufm.stockassignment.entity.{StockAssignArtDcStGlue, StockAssignArticleEntity, StockAssignDCEntity, StockAssignExportCheckGlue, StockAssignExportGlue, StockAssignFilterGlue, StockAssignSelectedEntity, StockAssignStoreEntity, StockAssignmentArticleGlue}
import net.metrosystems.ufm.stockassignment.comp.StockAssignmentExchangeArtSearchModel
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.Component
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.ufm.stockassignment.entity.StockAssignFilterEntity
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.stockassignment.entity.StockAssignParamEntity
import net.metrosystems.base.util.UFMLogger
import StockAssignmentScreen.log
import net.metrosystems.ufm.stockassignment.comp.StockAssignmentOperations
import java.text.SimpleDateFormat
import net.metrosystems.ufm.common.util.storeadlinfo.entity.StoreUFOInfoEntity
import net.metrosystems.ufm.storequantities.entity.SQOpenOrderArticleEntity
import net.metrosystems.ufm.common.util.storeadlinfo.entity.StoreUFOGlue
import scala.concurrent._
import ExecutionContext.Implicits.global
import scala.util.Success
import scala.util.Failure
import net.metrosystems.ufm.stockassignment.entity.StockAssignStoreEntity
import net.metrosystems.ufm.stockassignment.entity.ExportPreCheck
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.stockassignment.comp.StockDetailsUpdate
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.stockassignment.entity.StockOrderEntity
import net.metrosystems.ufm.stockassignment.entity.SplitEntity
import scala.util.control.Breaks.{ break, breakable }
import net.metrosystems.ufm.vkpricemaintenance.VKPMScreen
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderOperations
import net.metrosystems.ufm.stockassignment.entity.StockAssignExchangeArtEntity
import net.metrosystems.ufm.stockassignment.comp.StockAssignmentExchangeArtSearchPanel
import net.metrosystems.ufm.stockassignment.entity.StockAssignmentExchangeArtSearchGlue
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.stockassignment.entity.BBDArtEntity
import java.sql.Connection
import scala.math.{ abs, pow, round }

object StockAssignmentScreen {
	val log = UFMLogger.namedLog(classOf[StockAssignmentScreen].getCanonicalName())	
}


class StockAssignmentScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
  log.debug("====== Creating Stock Assignment ========")
  setOutputMarkupId(true)
 
  //coms order
  val comsOrdNUm = RootApp.comsOrderBy
    
  var calcRoutine = new CalcRoutine()
  var artDcStGlue = new StockAssignArtDcStGlue()
  var stAssArtGlue = new StockAssignmentArticleGlue()
  var stAssExpGlue = new StockAssignExportGlue()
  var stAssExpChkGlue = new StockAssignExportCheckGlue()
  var filterImg = false
  var dcDBList = RootApp.proxyMD.getDCInfoMap().keys.toList.map(s => s.toString())
  
  var addedArtList = ListBuffer[ArtVarGeb]()
  val stockAssignmentOperations =new StockAssignmentOperations(this)
  var excahngeBBDList = ListBuffer[StockAssignExchangeArtEntity]()
  
 
  var tranEnd = ""
  
   var isAutoExpAllowed: Boolean = _
   var pushthrough: Boolean = false
   var ws_Export: Boolean = false

  //  def pageCaption: String = { new ResourceModel("StockAssignment", "XX").getObject() }
  def pageCaption: String = { getKeyVal("mainmenu_stock_assignment") }

  def content(): String = { "Stock Assignment" }

  /* Button panel*/
  def buttonPanel = getButtonPanel
  var btnPanel: StockAssignButtonAction = null

  /* Variables which will be used in onConfigure */
  var isArtDCBlockVisible = false
  var isStoreBlockVisible = false
  var validate = new StockAssignValidation(this)
  val stkAssUserRoule = getStkAssUserRole
  var isHistoryData = false
  var numFormat = NumberFormat.getNumberInstance(RootApp.getDBLocale4Number)
  val dcExpMap = HashMap[Int, Boolean]()
  var salesOpenStockList =(ListBuffer[StoreUFOInfoEntity](),ListBuffer[SQOpenOrderArticleEntity]())
  val MoqPermap=RootApp.moqPercmap(rootSession.userAssortments)
  
  var storePromoSet = Set[(ArtVarGeb, Int)]()
  var storePromoList = ListBuffer[Int]()
  
  var autoSGNoRes = ""
  var autoArtNoRes = ""
  var autoArtNo: Boolean = _
  
  /* Get country code, for launching stock order  */
  lazy val country = getSession().asInstanceOf[RootSession].getLocale().getCountry()

  /* To make the button panel call singleton */
  def getButtonPanel(): StockAssignButtonAction = {
    /* History check to create a respective button panel */
    if (isHistoryData) {
      log.debug("Create an instance of button panel for history")
      if (btnPanel == null || !(btnPanel.isInstanceOf[StockAssignHistoryButtonPanel]))
        btnPanel = new StockAssignHistoryButtonPanel("buttonPanel", this)
    } else {
      log.debug("Create an instance of button panel for current date")
      if (btnPanel == null || !(btnPanel.isInstanceOf[StockAssignButtonPanel]))
        btnPanel = new StockAssignButtonPanel("buttonPanel", this)
    }

    btnPanel
  } //end of getButtonPanel

  /* Filter -- Yello Panel */
  def yellowPanel = getYellowPanel
  var yelPanel: StockAssignmentFilterPanel = null

  /* To make the Yello panel call singleton */
  def getYellowPanel(): StockAssignmentFilterPanel = {
    if (yelPanel == null) { yelPanel = new StockAssignmentFilterPanel("yellowPanel", pageParam, this) }
    yelPanel
  } //end of getButtonPanel

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(false)
  this.add(img)

    val session = getSession().asInstanceOf[RootSession]

  /** Get the list of available Assortments form the database related to STAS */
    val assrtdbList: List[AssortmentEntity] = session.userAssortments.filter( ele => ele.assortType == RootAppConstants.STAS)
    log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /* The lazy val is initialized on demand when first time they are used.
   * The pageParam variable calls determinePageParam method to set all the 
   * parameters that are needed for Stock Assignment. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method */
  lazy val pageParam = determinePageParam
 
  def determinePageParam = {
    //val session = getSession().asInstanceOf[RootSession]
    val sdf = RootApp.dateFormat
   var selStasInfo = session.getAttribute("UserAssortment").asInstanceOf[StockAssignParamEntity]
   val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
   val selPuar = (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false => rootSession.getEksg() }
   val satsPuarSet = assrtdbList.sortWith((a, b) => a.puar < b.puar).groupBy(_.puar).keySet
   val checkPuar = satsPuarSet.contains(selPuar) match {
          case true => true
          case _    => false
        }
    if (selStasInfo == null) {
     var  selUserAssrtmnt = getUserAssortment(session.userAssortments)
      var selStasInfo = (selUserAssrtmnt.isEmpty) match {
      case true => null
        case _ => selUserAssrtmnt.get
      }
      session.setAttribute("UserAssortment", selStasInfo)
    }
    
    val projectEnty = session.capture.getOrElse(session.sel_assortment, null).asInstanceOf[AssortmentEntity]
    
    //if (checkPuar == true &&  projectEnty != null && (session.userAssortments.filter(ele => ((ele.assortType == RootAppConstants.BBXD|| ele.assortType == RootAppConstants.BBXDAUTO || ele.assortType == RootAppConstants.BBXDDSD||ele.assortType == RootAppConstants.DSD ) && (ele.projektID == projectEnty.projektID))).size > 0)) {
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
      //val pid  = projectEnty.projektID.toString()

      //changes related to UFM-559
      if ( (checkPuar == true) && (projectEnty != null) &&( projectEnty.assortType != 2)&& (isFromFilter.isNull() || (!isFromFilter.isNull() && !isFromFilter.toString.equals("true")))) {

      var filterEntity = new StockAssignFilterGlue().loadAll(RootAppConstants.STAS, toSqlDate(od), selStasInfo.projektID)
        /*Set initial store delivery day */
        val ddsid = session.dateFormat format {
        if (!filterEntity.isEmpty() && filterEntity(0).deliveryDaySID != null) filterEntity(0).deliveryDaySID
          else new Date(System.currentTimeMillis())
        }
        /*Setting DC delivery day */
        val dddc = session.dateFormat format {
        if (!filterEntity.isEmpty() && filterEntity(0).deliveryDayDC != null) filterEntity(0).deliveryDayDC
          else new Date(System.currentTimeMillis())
        }

      if (rootPageParameters.getValues("puar").isEmpty()) {
        val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
        val selPuar = (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false => rootSession.getEksg() }
        val satsPuarSet = assrtdbList.sortWith((a, b) => a.puar < b.puar).groupBy(_.puar).keySet
        val puar =satsPuarSet.contains(selPuar) match {
          case true => selPuar
          case _    => if (satsPuarSet.size >= 1) satsPuarSet.head else 0
        }
        rootPageParameters.set("paramPUAR", puar)
        rootPageParameters.set("asrt", selAssort)
        rootPageParameters.set("pid", projectEnty.projektID.toString())
        rootPageParameters.set("od", od)
        rootPageParameters.set("ddsid", ddsid)
        rootPageParameters.set("dddc", dddc)
        rootPageParameters.set("cut", 1)
        rootPageParameters.set("awq", awq)
        rootPageParameters.set("swq", swq)
        rootPageParameters.set("varMerchGrp", "")
        rootPageParameters.set("qg", "")
        rootPageParameters.set("remstkcriteria", "")
        rootPageParameters.set("dc", "")
      } 
    }
    else 
    { 
    selStasInfo = session.getAttribute("UserAssortment").asInstanceOf[StockAssignParamEntity]

    if (selStasInfo == null) {
        val params = new PageParameters()
        params.set("msg", getKeyVal("noAssortmentsAvaialableForSa")) //"There are no assortments available for stock assignment")
        throw new RestartResponseException(classOf[Welcome], params)
    } else if (selStasInfo.orderDay == null) {
        val od = session.dateFormat format new Date(System.currentTimeMillis())
      var liSAFE = new StockAssignFilterGlue().loadAll(RootAppConstants.STAS, toSqlDate(od), selStasInfo.projektID)
        /*Set initial store delivery day */
        val ddsid = session.dateFormat format {
        if (!liSAFE.isEmpty() && liSAFE(0).deliveryDaySID != null) liSAFE(0).deliveryDaySID
          else new Date(System.currentTimeMillis())
        }
        /*Setting DC delivery day */
        val dddc = session.dateFormat format {
        if (!liSAFE.isEmpty() && liSAFE(0).deliveryDayDC != null) liSAFE(0).deliveryDayDC
          else new Date(System.currentTimeMillis())
        }

        /*Set the initial cutoff time*/
        val cut = "1" //always need to 
        val awq = false
        val swq = false
        val qg = ""
        val remStkCriteria = ""
      var asrt = selStasInfo.assrtName
      var puar = selStasInfo.puar.toString()
      var pid  = selStasInfo.projektID.toString()
      
        rootPageParameters.set("asrt", asrt)
        rootPageParameters.set("paramPUAR", puar)
        rootPageParameters.set("pid", pid)
        rootPageParameters.set("od", od)
        rootPageParameters.set("ddsid", ddsid)
        rootPageParameters.set("dddc", dddc)
        rootPageParameters.set("cut", cut)
        rootPageParameters.set("awq", awq)
        rootPageParameters.set("swq", swq)
        rootPageParameters.set("varMerchGrp","")
        rootPageParameters.set("qg", qg)
        rootPageParameters.set("remstkcriteria", remStkCriteria)
        rootPageParameters.set("dc", "")
      
      /* Place it in the session */
      selStasInfo.orderDay = DateUtil.today; selStasInfo.deliveryDaySID = ddsid      
      //session.selStasInfo = Some(selStasInfo)
      session.setAttribute("UserAssortment", selStasInfo)
      
        log.debug("created rootPageParameters: " + rootPageParameters)
    } else {
      log.debug("got rootPageParameters: " + rootPageParameters)
          
      rootPageParameters.set("paramPUAR", selStasInfo.puar.toString)
      rootPageParameters.set("pid",       selStasInfo.projektID.toString)  
      rootPageParameters.set("asrt",      selStasInfo.assrtName)
      
	  /* Capture the selected puar and set it to session
       * */
      val selPuarStrValue = rootPageParameters.get("paramPUAR")
      rootSession.capture.put(rootSession.sel_puar, (selPuarStrValue.isNull()) match { case true => rootSession.getEksg(); case false => (selPuarStrValue.toString().toInt) })

      /* Capture the selected assortment and set it to session 
         * */
      val selAssortStrValue = rootPageParameters.get("asrt")
      val reqAssortment = (selAssortStrValue.isNull()) match {
        case true => ""
        case false => selAssortStrValue.toString()
      }
      rootSession.capture.put(rootSession.sel_assort, reqAssortment)
	  
      (selStasInfo.selDC != null && selStasInfo.selDC.nonEmpty) match {
        case true  => rootPageParameters.set("dc", selStasInfo.selDC)
        case false => /* Do nothing */
      } 
      
      (selStasInfo.orderDay != null) match {
        case true  => rootPageParameters.set("od", dateFormat format selStasInfo.orderDay toString)
        case false => /* Do nothing */
      } 
      
      (selStasInfo.deliveryDaySID != null && selStasInfo.deliveryDaySID.nonEmpty) match {
        case true  => rootPageParameters.set("ddsid", selStasInfo.deliveryDaySID)
        case false => /* Do nothing */
      } 
      
      (selStasInfo.cutOffTime != null && selStasInfo.cutOffTime.nonEmpty) match {
        case true  => rootPageParameters.set("cut", selStasInfo.cutOffTime)
        case false => /* Do nothing */
      } 
      
      (selStasInfo.artWithQuant == true) match {
        case true => rootPageParameters.set("awq", selStasInfo.artWithQuant)
        case _ => /* Do nothing */
      }
      
      (selStasInfo.storesWithQuant == true) match {
        case true => rootPageParameters.set("swq", selStasInfo.storesWithQuant)
        case _ => /* Do nothing */
      }
       rootPageParameters.set("varMerchGrp","")
       
      (selStasInfo.quantityGap != null && selStasInfo.quantityGap.nonEmpty) match {
        case true => rootPageParameters.set("qg", selStasInfo.quantityGap)
        case _ => /* Do nothing */
      }     
    }//end of if check
    
    rootPageParameters
    }
    rootPageParameters
  } //end of determinePageParam 

  
  /**
   * This method will get assortments of logged in user.
   */
  def getUserAssortment(userAssortments: List[AssortmentEntity]): Option[StockAssignParamEntity] = {

    (userAssortments.filter(_.assortType == RootAppConstants.STAS).nonEmpty) match {
      case true => {
        val assEntity = userAssortments.filter(_.assortType == RootAppConstants.STAS).head
        Some(StockAssignParamEntity(assEntity.puar, assEntity.projektID, assEntity.assrtName))
      }
      case fase => None
    }

  }

  /**
   * To get the StockAssignSelectedEntity, with the selected values in the setfilter dialog
   */
  def getSelFilterEntity(): StockAssignSelectedEntity = {
    var entity: StockAssignSelectedEntity = null
    try {
      val isFromFilter = pageParameters.get("isFromfilter").toString
      if (isFromFilter != null && isFromFilter.equals("true")) {
        val projIdInt = pageParameters.get("pid").toString().toInt
        val puarInt = pageParameters.get("paramPUAR").toString().toInt  
        val vAssortment = pageParameters.get("asrt").toString()
        val vOrderDay = {
          if (pageParameters.get("od").toString == null || pageParameters.get("od").toString == "") new Date()
          else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("od").toString)
        }

        /* main filter criteria */
        val cutOffTime = pageParameters.get("cut").toString
        val awq = pageParameters.get("awq").toString()
        val swq = pageParameters.get("swq").toString()
        val awqBoolean = if (awq != null && awq.trim().equalsIgnoreCase("true")) true else false
        val swqBoolean = if (swq != null && swq.trim().equalsIgnoreCase("true")) true else false
        val qtyGap = pageParameters.get("qg").toString
        val deliveryDayStr = pageParameters.get("ddsid").toString
        val cutOfTimeInt: String = if (cutOffTime != null && !(cutOffTime.trim().equals(""))) cutOffTime.trim() else ""

        log.debug(" Assortement:" + vAssortment + " PUAR:" + puarInt)
        log.debug("ProjectID:" + projIdInt + "OrderDay:" + vOrderDay + " DeliveryDaySID:" + deliveryDayStr)
        
        isAutoExpAllowed = pageParameters.get("isAutoExp").toBoolean()
        pushthrough = pageParameters.get("pushthrough").toBoolean()
        ws_Export = pageParameters.get("wsexport").toBoolean()

        /* additional filter criteria */
        val sgNo = pageParameters.get("sgno").toString
        val artNo = pageParameters.get("artno").toString()
        val subSysNo = pageParameters.get("subsysno").toString()
        val merchGrp = pageParameters.get("varMerchGrp").toString()
        val artDesc = pageParameters.get("artdesc").toString()
        val remStkCriteria = pageParameters.get("remstkcriteria").toString()
        val selDc = pageParameters.get("dc").toString()
        tranEnd = pageParameters.get("tranEnd").toString()
        val pageNo= if (!pageParameters.get("pageNo").isNull()) pageParameters.get("pageNo").toString else "0"

        var delDayDC: Option[Date] = None
        if (pageParameters.get("deldaydc").toString != null && !(pageParameters.get("deldaydc").toString.equals(""))) {
          delDayDC = Some(getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("deldaydc").toString))
        }
        log.debug("For a given project id, delday sid the fetched delDay DC is:" + projIdInt + " " + vOrderDay + " " + deliveryDayStr + " " + delDayDC)

        /* Create the selected criteria, with selected information */
        entity = StockAssignSelectedEntity(projIdInt, vAssortment, puarInt, vOrderDay,
          deliveryDayStr, cutOfTimeInt, awqBoolean, swqBoolean, qtyGap, sgNo, artNo, subSysNo,merchGrp, artDesc, remStkCriteria, selDc, delDayDC)

        /* To set the logged in user id */
        entity.loggedInUserID_=(getLoggedInUserID())

        entity.projetVlXdId_=(stAssArtGlue.getProjectVlXdId(projIdInt))

        filterImg = validate.isAdlFilterCriteriaExists(entity)

      /** changes related to UFM-559 | setting the selected puar and assortment into rootsession */
      rootSession.capture.put(rootSession.sel_puar, projIdInt)
      rootSession.capture.put(rootSession.sel_assort, vAssortment)

        if(pageNo!=null){      
         entity.pageNo=pageNo.toInt
      }
      
        /* To decide whether the selection is for history or not */
        isHistoryData = doHistoryDataCheck(vOrderDay, deliveryDayStr, cutOfTimeInt, projIdInt) //check for future date also 		
        log.debug(" isForHistory filter Status: " + isHistoryData)
      } //end of filter from check.
    } catch {
      case e: Exception => log.debug("getSelFilterEntity failed:" ,e); isHistoryData = true
    } //end of try

    entity
  } //end of getSelFilterEntity

  /* Get the list of article entities based on the selected criteria */
  var masterArtDcStList = doInitialize(getArticleDCStoreList(false).values.toList)
     
  /**
   * To get the list of article dc stores for a selected filter entity
   */
  def getArticleDCStoreList(isFromRefresh:Boolean,artEnty: StockAssignArticleEntity = null): HashMap[ArtVarGeb, StockAssignArticleEntity] = {
    var result = new HashMap[ArtVarGeb, StockAssignArticleEntity]
    try {
   
      if(getSelFilterEntity!=null&&getSelFilterEntity.orderDay!=null){
      if (artEnty == null) result = artDcStGlue.getArtDcStList(getSelFilterEntity)
      else result = artDcStGlue.getArtDcStList(getSelFilterEntity, artEnty)
      val artExSearchTyp = RootApp.getArtExchangeSearchTyp(getSelFilterEntity.puar)
      if(artExSearchTyp._2==RootAppConstants.NO) autoArtNo = true
      }

      if (!isFromRefresh && !result.isEmpty) {
        val dt = getSession().asInstanceOf[RootSession].dateFormat.parse(getSelFilterEntity.deliveryDaySID)
        new PromotionInfoGlue().getPromoStoreIds(Set.empty ++ result.keySet, dt).onComplete {
          case Success(x)  => storePromoSet = x
          case Failure(ex) =>
        }
      }
      
      //Defect 40624 - Enhance store sub screens in SA, STAS and OM by helpful attributes from SQS
      if (!isFromRefresh && RootApp.isUFOAttributesReq && !result.isEmpty) {
        new StoreUFOGlue().getSalesOpenStockInfo(Set.empty ++ result.keySet, getSelFilterEntity.puar).onComplete {
          case Success(temp) => { salesOpenStockList = temp; log.debug("@@@@ salesOpenStockList Data reloaded") }
          case Failure(list) =>
        }
      }
      result=   result.map(ele=>{ 
   if(MoqPermap.get(getSelFilterEntity().projektID).isDefined)
      ele._2.reqPerc__=(MoqPermap.get(getSelFilterEntity().projektID).getOrElse(0))
      ele
    })
    } catch {
      case e: Exception => log.debug("Failed to get ArticleDCStoreList: " ,e)
    }
    result 
  
  } //end of getArticleDCStoreList

  /**
   * For any initialization operations on master list
   */
  def doInitialize(mList: List[StockAssignArticleEntity]): List[StockAssignArticleEntity] = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} doInitialize STAS process started.")
    var lbResultMaster = new ListBuffer[StockAssignArticleEntity]()
    var lbTempFilter = new ListBuffer[StockAssignArticleEntity]()
    try {
      if (mList != null && mList.size > 0) {
        log.info("No of articles (Inclu. dc and st) fetched from the DB:" + mList.size)
        mList.foreach(artEnty => {
          artEnty.dcEntities.foreach(dcEnty => {
            /* To set the selected order status of an order (will be used in StockDetails dialog), 
					 * if it is not exists it will be deleted from orderList param */
            var exisOrdNoLi = dcEnty.ordStMap.keySet.toList
            dcEnty.orderList.foreach(ordEnty => {
              /* As dc always fetching all orders, here we are filtering it.
							 * if the order is not distributed it will not find the entry in the ordstmap, 
							 * so remove that order from order list */
              if (!(exisOrdNoLi.contains(ordEnty.ordNo)) && ordEnty.getChangeType == StateChangeType.NONE) {
                dcEnty.orderList.-=(ordEnty)
              }
            })
          }) //end of each DC		  	 
        }) //end of each article    			  			

        log.debug("Removing operation of orders of all dcs in all artilces are done")

        /* To initialize the calculation fields 
		     * like wisQty, assQty, qtyGap, rem.stock. etc of dc and article*/
        mList.foreach(_.evaluateCalcFields)
        
        mList.foreach(ele => ele.dbActQty = ele.remQty)

        /* Apply quantity gap filter, on master list */
        var filterEty = getSelFilterEntity
        if (filterEty != null && filterEty.quantityGap != null &&
          (!filterEty.quantityGap.trim().equals(""))) {
          filterEty.quantityGap.trim() match {
            case "<0" => lbResultMaster.++=:(mList.filter(_.quantityGap < 0))
            case ">0" => lbResultMaster.++=:(mList.filter(_.quantityGap > 0))
            case "=0" => lbResultMaster.++=:(mList.filter(_.quantityGap == 0))
            case _ => /* Nothing to do */
          }
          log.info("No of articles (Inclu. dc and st) fetched from the DB after QtyGap Filter:" + lbResultMaster.size)
        } else {
          lbResultMaster.++=:(mList)
        } //end of filter criteria check.

        /* Apply article description filter, on master list */
        if (filterEty != null && filterEty.artDesc != null && (!filterEty.artDesc.trim().equals(""))) {
          /* Wild card search */
          if (filterEty.artDesc.trim().startsWith("%") && filterEty.artDesc.trim().endsWith("%")) {
            var descCriteria = filterEty.artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
            lbTempFilter.++=:(lbResultMaster.filter(_.articleDesc.toLowerCase.contains(resDescCriteria.toLowerCase)))
          } else if (filterEty.artDesc.trim().startsWith("%")) {
            var descCriteria = filterEty.artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
            lbTempFilter.++=:(lbResultMaster.filter(_.articleDesc.toLowerCase.endsWith(resDescCriteria.toLowerCase)))
          } else if (filterEty.artDesc.trim().endsWith("%")) {
            var descCriteria = filterEty.artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
            lbTempFilter.++=:(lbResultMaster.filter(_.articleDesc.toLowerCase.startsWith(resDescCriteria.toLowerCase)))
          } else {
            lbTempFilter.++=:(lbResultMaster.filter(_.articleDesc.trim.equalsIgnoreCase(filterEty.artDesc.trim())))
          }
          log.info("No of articles (Inclu. dc and st) fetched from the DB after ArtDesc Filter:" + lbTempFilter.size)
        } else {
          lbTempFilter.++=:(lbResultMaster)
        } //end of filter criteria check.        
        lbResultMaster.clear; lbResultMaster.++=:(lbTempFilter); lbTempFilter.clear;
          
        //merch group filtering
         if (filterEty.merchGrp != null && (!filterEty.merchGrp.trim().equals(""))) {
        if (filterEty.merchGrp.trim().endsWith("/")) {
            lbTempFilter.++=:(lbResultMaster.filter(_.merchGrp.toLowerCase.startsWith(filterEty.merchGrp.toLowerCase)))
          } else {
            lbTempFilter.++=:(lbResultMaster.filter(_.merchGrp.trim.equalsIgnoreCase(filterEty.merchGrp.trim())))
          }
         }else {
         lbTempFilter.++=:(lbResultMaster)
        } //end of filter criteria check.        
        lbResultMaster.clear; lbResultMaster.++=:(lbTempFilter); lbTempFilter.clear;

        
        /* Apply article wish qty filter,  check box of Article with quantity in filter */
        if (filterEty != null && filterEty.artWithQuant) {
          lbTempFilter = lbResultMaster.filter(_.wishQty > 0)
        } else {
          lbTempFilter.++=:(lbResultMaster)
        } //end of art with qty
        lbResultMaster.clear; lbResultMaster.++=:(lbTempFilter); lbTempFilter.clear;

        /* Apply rem. qty filter criteria */
        if (filterEty != null && filterEty.isRemStockCriteriaExists) {
          filterEty.remStockCriteria.trim() match {
            case "<0" => lbTempFilter.++=:(lbResultMaster.filter(_.remQty < 0))
            case ">0" => lbTempFilter.++=:(lbResultMaster.filter(_.remQty > 0))
            case "=0" => lbTempFilter.++=:(lbResultMaster.filter(_.remQty == 0))
            case _ => /* Nothing to do */
          }
          log.info("No of articles (Inclu. dc and st) fetched from the DB after rem.stock Filter:" + lbTempFilter.size)
        } else {
          lbTempFilter.++=:(lbResultMaster)
        } //end of filter criteria check.
        lbResultMaster.clear; lbResultMaster.++=:(lbTempFilter); lbTempFilter.clear;
        
        /* Set the export status of each DC */
        dcExpMap.clear()
        lbResultMaster.map(_.dcEntities).flatten.map(_.dcno).distinct.foreach(dcNo => { 
          dcExpMap.+=(dcNo -> stAssExpGlue.chkExpStatus(filterEty.orderDay, filterEty.deliveryDaySID, filterEty.cutOffTime, filterEty.projektID, dcNo + ""))})
          
        doHistoryDataCheck(filterEty.orderDay, filterEty.deliveryDaySID, filterEty.cutOffTime, filterEty.projektID)
      } //end of existence check.
    } catch {
      case e: Exception => log.error(" Aricle list (Inclu. dc and st) initialization failed:" ,e)
    }
    log.info(s"${RootAppConstants.TRANS_END} doInitialize STAS process ended.")
    lbResultMaster.toList
  } //end of doInitialize

  /**
   * To know whether the screen is launched as history data or not, based on the order date.
   * 1. If the order date is previous date - the screen will open on read mode.
   * 2. Even though the order date is today, if user is having only read role, the screen will open in read mode.
   * 3. If user selects cutoff time as 1+2, it will be treated as history, no operation is possible.
   * 4. if export is already done - the screen will open on read/history mode.
   */
  def doHistoryDataCheck(orderDay: java.util.Date, delDaySID: String, cutoffTime: String, projId: Int): Boolean = {
    if (!isHistoryMode) {
      isHistoryData = (!(isSameDay(orderDay, new Date())) || orderDay.compareTo(new Date()) > 0 || cutoffTime.equals("1+2"))
      if (!isHistoryData) {
        isHistoryData = isDCExported 
      }
    } else isHistoryData = isHistoryMode

    isHistoryData
  } //end of history check.

  def isDCExported = { dcExpMap.filter(_._2 == true).nonEmpty }
  
  def reloadDcExpMap(filterEty: StockAssignSelectedEntity) = {
    dcExpMap.clear()
    stockAssignArtList._masterList.map(_.dcEntities).flatten.map(_.dcno).distinct.foreach(dcNo => { 
          dcExpMap.+=(dcNo -> stAssExpGlue.chkExpStatus(filterEty.orderDay, filterEty.deliveryDaySID, filterEty.cutOffTime, filterEty.projektID, dcNo + ""))})
  }
  
  def getExportedDCs = dcExpMap.filter(_._2 == true).map(_._1).toList.sorted.mkString(",") 
  
  def getUnExportedDCs = dcExpMap.filter(_._2 == false).map(_._1).toList.sorted.mkString(",")

  /* Set the visibility based on result taken */
  setVisibilityStatus
  /* End of Integration */

  /**
   * creating the DIV Blocks, so one can address the article and DC block in one call and the store Block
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
  } //end of artDcBlock wmc def   
  storeBlock.setOutputMarkupId(true)
  storeBlock.setOutputMarkupPlaceholderTag(true)

  /* Article table */
  val stockAssignArtList = new StockAssignmentArtList("stockAssignArtPanel", masterArtDcStList, this)
  artDcBlock add stockAssignArtList

  var liDCEntities = ListBuffer[StockAssignDCEntity]()
  /* To show the list of DCs for a first article record if any */
  if (masterArtDcStList != null && masterArtDcStList.size > 0) {
    if(stockAssignArtList.selectedArticle == null )stockAssignArtList.selectedArticle= stockAssignArtList._masterList.head
    liDCEntities.appendAll(stockAssignArtList.selectedArticle.dcEntities)
  }
  val stockAssignDCPanel = new StockAssignDCPanel("stockAssignDCPanel", liDCEntities, this)
  artDcBlock add stockAssignDCPanel

  /* Store table */
  val stockAssignStorePanel = new StockAssignStorePanel("stockAssignStorePanel", Map[Int, List[StockAssignStoreEntity]](), this)
  storeBlock add stockAssignStorePanel 

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    if (masterArtDcStList.size == 0) {
      this.isArtDCBlockVisible = false
      img.setVisible(true)
    } else {
      this.isArtDCBlockVisible = true
      img.setVisible(false)
    }

    this.isStoreBlockVisible = false
  } //end of setVisibilityStatus 	

  /**
   * To respond on button panel ArtDC view save button
   */
  def doSaveArtDc(target: AjaxRequestTarget, isForStasToStoc:Boolean = false):Boolean = {
    log.debug("Article And DC view save is clicked")
    doSaveArticle(target, isForStasToStoc)
  }

  /**
   * UFM-285 allow recalc for all active items in one step
   * To respond on button panel ArtDC view Recalc button
   */
  def doRecalc(target: AjaxRequestTarget) {
    log.info("Article And DC view Recalc is clicked started.")
    val artListWithQtyGap = (stockAssignArtList._masterList).filter(!_.isQuantityGapBalanced())
    val negativeRemStocArticles = (stockAssignArtList._masterList).filter(_.isNegativeRemStockExist)
    val finalArtList = (artListWithQtyGap ++ negativeRemStocArticles).distinct
    if (finalArtList.size > 0) doFairshare4ButtonPanel(finalArtList, target)
  }
  
    def doArtExchForAll(target: AjaxRequestTarget) {
    log.info("doArtExchForAll process is  started.")
    val artExchangeGlue = new StockAssignmentExchangeArtSearchGlue()
    val artDcStGlue = new StockAssignArtDcStGlue()
    val noTidArt = ListBuffer[StockAssignExchangeArtEntity]()
    val liSAArt = new ListBuffer[StockAssignArticleEntity]()
    val listArticles = (stockAssignArtList._masterList).filter(ele => ele.wishQty > 0 && !ele.getChangeType().toString().equalsIgnoreCase("ADD") && !ele.isQuantityGapBalanced())
    val filterEnty = getSelFilterEntity()
    val artExSearchTyp = RootApp.getArtExchangeSearchTyp(filterEnty.puar)
    excahngeBBDList.clear()
   // val articleSearchPanel = new StockAssignmentExchangeArtSearchPanel("articleSearchPanel", mainPage, filterEnty)

    listArticles.foreach(selExArtEnt => {
      val boxCal = if(selExArtEnt.boxDisplay && selExArtEnt.dcEntities.head.orderFactor ==true && selExArtEnt.kgPiece ==1)true  else false
  
     if(artExSearchTyp._2.equalsIgnoreCase(RootAppConstants.ART_NO)) filterEnty.artNo=selExArtEnt.artNo.toString()
      liSAArt.clear()
      mainPage.stockAssignArtList.selectedArticle = selExArtEnt
       artExSearchTyp._2 match {
        case RootAppConstants.ART_NO => autoArtNoRes_=(selExArtEnt.artNo.toString)
        case RootAppConstants.SG =>
          if (selExArtEnt.sortgroup == 0) autoSGNoRes_=("0")
          else autoSGNoRes_=(selExArtEnt.sortgroup.toString)
        case RootAppConstants.NO => autoArtNo = true
        case _ =>
      }
      if(autoSGNoRes!="0"){
      var bbdArtList = artExchangeGlue.getBBDArtList(filterEnty, autoSGNoRes, autoArtNoRes)
        bbdArtList = if (RootAppConstants.ART_NO == artExSearchTyp._2) bbdArtList.filter { x => (selExArtEnt.bundleNo == x.gebiNr) } else bbdArtList
        bbdArtList = bbdArtList.filter(_.bbdQty > 0)
        if (bbdArtList.size > 0) {
          log.info("doArtExchForAll process is  started insdie BBD process.")
          if(selExArtEnt.assQty >0) {
          /* when bbd and bbd articles present for a given article then remove if any assignment from imports*/
          selExArtEnt.assQty = 0
          stockAssignArtList.doRunCalcRoutine(target,selExArtEnt.ARTICLE)
          }
          var gap = 0f
          val targetArtList = artExchangeGlue.getBBDExchangeArticles(filterEnty, autoArtNoRes, "", "", autoSGNoRes, "", true, true, bbdArtList)
          val selArtDCEntites = selExArtEnt.dcEntities
    
      
      val exchangeArtList = targetArtList.filterNot(e => (e.avg == selExArtEnt.avg)).filter { lbart => lbart.availableStock > 0  }
      log.info("BBD article exchange articles with ufmstock >0 size "+exchangeArtList.size)
      
      exchangeArtDCValidate(exchangeArtList, selArtDCEntites)
      
      exchangeArtDCStoreValidate(exchangeArtList, selArtDCEntites)
      var remainingGap = selExArtEnt.quantityGap.unary_-
      var balQty = 0f

     // geArtList.foreach { e=>println(e.avg+" :: "+e.dcEntity.dcNr)}
      val dclist=selArtDCEntites.filter { x => x.quantityGap<0 }.map(_.dcno)
      val qtyAllocatedArtMap = HashMap[(ArtVarGeb,Int),StockAssignExchangeArtEntity]()  
      
      log.info("doArtExchForAll BBD Exchange art list size is." + exchangeArtList.size )
      exchangeArtList.foreach(ele => {
      if(MoqPermap.get(getSelFilterEntity().projektID).isDefined)
      ele.reqPerc__=(MoqPermap.get(getSelFilterEntity().projektID).getOrElse(0))
      log.info("Before moq percentage bbd qty for article" +ele.avg + " is " + ele.bbdQty)
      if(ele.reqPerc >0) ele.bbdQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(ele.bbdQty, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
      else  ele.bbdQty = calcRoutine.getCeiled2MOQ(ele.bbdQty, ele.dcmoq, ele.dcMoqFactor)
     // ele.bbdQty = calcRoutine.getRounded2MOQ(ele.bbdQty, ele.dcmoq, ele.dcMoqFactor)
                          
      log.info("after moq percentage bbd qty for article" +ele.avg + " is " + ele.bbdQty)
      })
      exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) }sortWith ((a, b) => a.bbdDate.before(b.bbdDate)) foreach(ele => {
        var canExcahnge = false
        val alreadyAllocatedQtyatDCLevel = qtyAllocatedArtMap.values.filter{ x => dclist.contains(x.dcEntity.dcNr) }.foldLeft(0f)(_ + _.allocatedStock)
        
      // ele.ufmStock = UFMUtils.roundQtyToMoqBasedonPercForBBD(ele.ufmStock, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
       ele.availableStock = UFMUtils.roundQtyToMoqBasedonPercForBBD(ele.availableStock, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
       
        /* we have to adjust the Dc level gap for already existing article when same avg is looping again */
        gap = selArtDCEntites.filter { x => x.dcno==ele.dcEntity.dcNr }.map(_.quantityGap.unary_-).head
        gap = gap - alreadyAllocatedQtyatDCLevel

            /*first check same avg and dc ele exists in the map ..if yes adjust the available stock/ DC gap  of the this element by removing already allocated stock of the existing ele*/
               if (qtyAllocatedArtMap.contains((ele.avg, ele.dcEntity.dcNr))) {
              val existingEle = qtyAllocatedArtMap.get((ele.avg, ele.dcEntity.dcNr)).get
             // ele.ufmStock = ele.ufmStock - existingEle.allocatedStock
              ele.availableStock = ele.availableStock - existingEle.allocatedStock
              if (gap >= ele.availableStock && gap != 0 && remainingGap > 0) {
                if (ele.bbdQty >= ele.availableStock) {
                  remainingGap = remainingGap - ele.availableStock
                  gap = gap - ele.availableStock
                  ele.dist_Qty = ele.dist_Qty + ele.availableStock
                  ele.allocatedStock = ele.availableStock
                  ele.availableStock = ele.availableStock - ele.availableStock
                  ele.canExcahnge = true
                } else {
                  remainingGap = remainingGap - ele.bbdQty
                  gap = gap - ele.bbdQty
                  ele.dist_Qty = ele.dist_Qty + ele.bbdQty
                  ele.availableStock = ele.availableStock - ele.bbdQty
                  ele.allocatedStock = ele.bbdQty
                  ele.canExcahnge = true
                }
              } else if (gap < ele.availableStock && gap != 0 && remainingGap > 0) {
                if (ele.bbdQty >= gap) {
                  ele.allocatedStock = gap
                  remainingGap = remainingGap - gap
                  ele.availableStock = ele.availableStock - gap
                  ele.dist_Qty = ele.dist_Qty +gap
                  gap = gap - gap
                  ele.canExcahnge = true
                } else {
                  ele.allocatedStock = ele.bbdQty
                  remainingGap = remainingGap - ele.bbdQty
                  ele.availableStock = ele.availableStock - ele.bbdQty
                  gap = gap - ele.bbdQty
                  ele.dist_Qty = ele.dist_Qty+ele.bbdQty
                  ele.canExcahnge = true
                }
              }
              
              //var tarQty = balQty + ele.allocatedStock here we are not adding bal qty of any thing is missing 
                  /*var tarQty = ele.allocatedStock
                    if (ele.availableStock >= tarQty) {
                       val adjustedtarQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(tarQty, ele.dcmoq, ele.dcMoqFactor,selExArtEnt.reqPerc)
                        
                       remainingGap = remainingGap + ele.allocatedStock
                      gap = gap + ele.allocatedStock
                      ele.ufmStock = ele.ufmStock + ele.allocatedStock
                      ele.dist_Qty=ele.dist_Qty - ele.allocatedStock
                      
                      ele.allocatedStock =adjustedtarQty
                      remainingGap = remainingGap - adjustedtarQty
                      ele.dist_Qty=ele.dist_Qty +adjustedtarQty
                                           
                    } else if (ele.availableStock < tarQty){
                       log.info("before remaining qty before rounding  " +ele.avg + " is " + ele.availableStock)
                       val adjustedRemQty = if(ele.reqPerc >0) UFMUtils.roundQtyToMoqBasedonPerc(remQty, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
                       else calcRoutine.getCeiled2MOQ(remQty, ele.dcmoq, ele.dcMoqFactor)
                      
                      val adjustedRemQty = UFMUtils.roundQtyToMoqBasedonPerc(ele.availableStock, ele.dcmoq, ele.dcMoqFactor,selExArtEnt.reqPerc)
                      log.info("after remaining qty before rounding" +ele.avg + " is " + adjustedRemQty)
                      
                       Adjusting the previous calculation as we are decreasing allocated qty
                      remainingGap = remainingGap + ele.allocatedStock
                      gap = gap + ele.allocatedStock
                      ele.ufmStock = ele.ufmStock + ele.allocatedStock
                      ele.dist_Qty=ele.dist_Qty - ele.allocatedStock
                      
                      ele.allocatedStock =adjustedRemQty
                      remainingGap = remainingGap - adjustedRemQty
                      ele.dist_Qty=ele.dist_Qty +adjustedRemQty
                     
                    }else{
                      remainingGap = remainingGap + ele.allocatedStock
                      gap = gap + ele.allocatedStock
                      ele.ufmStock = ele.ufmStock + ele.allocatedStock
                      ele.dist_Qty=ele.dist_Qty - ele.allocatedStock
                      ele.allocatedStock =0
                      ele.dist_Qty=ele.dist_Qty +0
                    }
                  */
                  /*Adjusting the final allocated stock  and availableStock of the existing element in the map */
              var tarQty = ele.allocatedStock
              val roundeTarQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(tarQty, ele.dcmoq, ele.dcMoqFactor, selExArtEnt.reqPerc)
              ele.allocatedStock =roundeTarQty
              
              existingEle.allocatedStock = existingEle.allocatedStock + ele.allocatedStock
              existingEle.availableStock = existingEle.availableStock - ele.allocatedStock

            } else {

              if (gap >= ele.availableStock && gap != 0 && remainingGap > 0) {
                if (ele.bbdQty >= ele.availableStock) {
                  remainingGap = remainingGap - ele.availableStock
                  gap = gap - ele.availableStock
                  ele.dist_Qty= ele.dist_Qty+ele.availableStock
                  ele.allocatedStock = ele.availableStock
                  ele.availableStock = ele.availableStock - ele.availableStock                  
                  ele.canExcahnge = true
                  
                } else {
                  remainingGap = remainingGap - ele.bbdQty
                  gap = gap - ele.bbdQty
                  ele.dist_Qty =  ele.dist_Qty+ele.bbdQty
                  ele.allocatedStock = ele.bbdQty
                  ele.availableStock = ele.availableStock - ele.bbdQty
                  ele.canExcahnge = true
                  
                }
              } else if (gap < ele.availableStock && gap != 0 && remainingGap > 0) {
                if (ele.bbdQty >= gap) {
                  ele.allocatedStock = gap
                  remainingGap = remainingGap - gap
                  ele.dist_Qty = ele.dist_Qty + gap                  
                  ele.availableStock = ele.availableStock - gap 
                  gap = gap - gap
                  ele.canExcahnge = true
                  
                } else {
                  ele.allocatedStock = ele.bbdQty
                  remainingGap = remainingGap - ele.bbdQty
                  gap = gap - ele.bbdQty
                  ele.availableStock = ele.availableStock - ele.bbdQty
                  ele.dist_Qty = ele.dist_Qty+ ele.bbdQty
                  ele.canExcahnge = true
                 
                }
              }
              var tarQty = ele.allocatedStock
              val roundeTarQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(tarQty, ele.dcmoq, ele.dcMoqFactor, selExArtEnt.reqPerc)
              ele.allocatedStock =roundeTarQty
              
                  //var tarQty = balQty + ele.allocatedStock here we are not adding bal qty of any thing is missing 
                  /*var tarQty = ele.allocatedStock
                    if (ele.availableStock >= tarQty) {
                      val roundeTarQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(tarQty, ele.dcmoq, ele.dcMoqFactor, selExArtEnt.reqPerc)
                      remainingGap = remainingGap + ele.allocatedStock
                      gap = gap + ele.allocatedStock
                      ele.ufmStock = ele.ufmStock + ele.allocatedStock
                      ele.dist_Qty=ele.dist_Qty - ele.allocatedStock
                      
                      
                      ele.allocatedStock =roundeTarQty
                      ele.dist_Qty=ele.dist_Qty + roundeTarQty
                      remainingGap = remainingGap - roundeTarQty
                      qtyAllocatedArtMap.+=((ele.avg, ele.dcEntity.dcNr) -> ele)
                     
                    } else if (ele.availableStock < tarQty) {
                       log.info("before remaining qty before rounding  " +ele.avg + " is " + ele.availableStock)
                       val adjustedRemQty = if(ele.reqPerc >0) UFMUtils.roundQtyToMoqBasedonPerc(remQty, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
                       else calcRoutine.getCeiled2MOQ(remQty, ele.dcmoq, ele.dcMoqFactor)
                      
                      val adjustedRemQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(ele.availableStock, ele.dcmoq, ele.dcMoqFactor,selExArtEnt.reqPerc)
                      log.info("after remaining qty before rounding" +ele.avg + " is " + adjustedRemQty)
                       Adjusting the previous calculation as we are decreasing allocated qty
                      remainingGap = remainingGap + ele.allocatedStock
                      gap = gap + ele.allocatedStock
                      ele.ufmStock = ele.ufmStock + ele.allocatedStock
                      ele.dist_Qty=ele.dist_Qty - ele.allocatedStock
                      
                      remainingGap = remainingGap - adjustedRemQty
                      ele.allocatedStock =adjustedRemQty
                      ele.dist_Qty=ele.dist_Qty +adjustedRemQty
                      qtyAllocatedArtMap.+=((ele.avg, ele.dcEntity.dcNr) -> ele)
                    }*/
               qtyAllocatedArtMap.+=((ele.avg, ele.dcEntity.dcNr) -> ele)
            }
          })
          if (gap > 0) {
              filterEnty.artNo = selExArtEnt.artNo.toString()
              val targetArtList = artExchangeGlue.getExchangeArticles(filterEnty, autoArtNoRes, "", "", autoSGNoRes, "", true)
              val selArtDCEntites = selExArtEnt.dcEntities
              /*ufm 1085 change ..here selected article also included in exchange listas we are making zero distribution if artalready ass qty*/
              val exchangeArtList = targetArtList./*filterNot(e => (e.avg == selExArtEnt.avg)).*/filter { lbart => lbart.availableStock > 0.00 }
              // articleSearchPanel.
              exchangeArtDCValidate(exchangeArtList, selArtDCEntites)
              //articleSearchPanel.
              exchangeArtDCStoreValidate(exchangeArtList, selArtDCEntites)
              val alreadyDistWithBBD = qtyAllocatedArtMap.values.foldLeft(0f)((a,ele)=> (ele.allocatedStock + a))
              log.info("In open orders dist : Already distributed from BBD process " + alreadyDistWithBBD )

              var remainingGap = selExArtEnt.quantityGap.unary_-
              remainingGap = remainingGap - alreadyDistWithBBD
              
              var balQty = 0f
              
              //      exchangeArtList.foreach { e=>println(e.avg+" :: "+e.dcEntity.dcNr)}
              val dclist = selArtDCEntites.filter { x => x.quantityGap < 0 }.map(_.dcno)
              var dclevelgap = HashMap[Int, Float]()
              var bbdQty = alreadyDistWithBBD
              
              val filteredExchangeList = exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) }
              val stocOrdList= filteredExchangeList.flatMap(_.artStockOrds).filter(ele => dclist.contains(ele.dcNr)) 
              var reqOrdList = stocOrdList.sortBy(_.delDate)
              var praticipatedARt: StockAssignExchangeArtEntity =null
              exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) } foreach(ele=>{
                val alreadyPraticipatedINBBDArt = qtyAllocatedArtMap.contains((ele.avg, ele.dcEntity.dcNr))
                if (alreadyPraticipatedINBBDArt) {
                  praticipatedARt = qtyAllocatedArtMap.get((ele.avg, ele.dcEntity.dcNr)).get
                  log.info("Already praticipated in BBD artlist process so removing already allocated stock in avaliable stock of the article :avalibale stokc-->" + ele.availableStock + "praticipatedARt.allocatedStock -->" + praticipatedARt.allocatedStock)
                  
                  ele.availableStock = ele.availableStock - praticipatedARt.allocatedStock
                  log.info("article : "+ele.art_no+"available stock :"+ele.availableStock+"participated allocatedStock :"+praticipatedARt.allocatedStock)
                }
              })
              
              reqOrdList.foreach(elem=>{
                log.info("stockrder remaining qunatity"+elem.remStock())
               var remQty=0f
               val exchangeArtListInfo = exchangeArtList.filter(_.avg==elem.avg)
              //exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) } sortBy (_.availableStock) foreach (ele => {
               if(elem.remStock()>0){
               exchangeArtListInfo.foreach(ele=>{
                 log.info("article : "+ele.art_no+"allocatated stock :"+ele.allocatedStock)
                val alreadyPraticipatedINBBDArt = qtyAllocatedArtMap.contains((ele.avg, ele.dcEntity.dcNr))
                var distQtyallocated = 0f
                if(alreadyPraticipatedINBBDArt){
                 if(bbdQty>=elem.remStock()){
                   bbdQty=bbdQty-elem.remStock()
                 }
                 else if(bbdQty<elem.remStock()){
                   remQty=elem.remStock() -bbdQty
                   bbdQty=0
                 }
                } else remQty = elem.remStock()
                if(remQty!=0){
                if (ele.availableStock > 0) {
                  var canExcahnge = false
                  var gap = selArtDCEntites.filter { x => x.dcno == ele.dcEntity.dcNr }.map(_.quantityGap.unary_-).head
                 gap = gap - alreadyDistWithBBD

                  /*ufm 871 changes  dc gap already allocated is removing from the dc gap*/
                  var alreadyAllocatedDcGap = 0f

                  if (dclevelgap.contains(ele.dcEntity.dcNr)) alreadyAllocatedDcGap = dclevelgap.get(ele.dcEntity.dcNr).get
                  gap = gap - alreadyAllocatedDcGap
                  

                  if ((gap >= ele.availableStock || gap < ele.availableStock) && gap != 0 && remainingGap > 0 && gap >= remQty) {
                    remainingGap = remainingGap - remQty
                    ele.availableStock = ele.availableStock - remQty
                    ele.allocatedStock = ele.allocatedStock+ remQty
                    distQtyallocated = remQty
                    ele.canExcahnge = true
                      } else if (gap < ele.availableStock && gap != 0 && remainingGap > 0 && gap <= remQty) {
                        ele.availableStock = ele.availableStock - gap
                        ele.allocatedStock = ele.allocatedStock + gap
                        remainingGap = remainingGap - gap
                        distQtyallocated = gap
                        ele.canExcahnge = true
                      }
                      // ele.canExcahnge = canExcahnge
                      if (!dclevelgap.contains(ele.dcEntity.dcNr)) { dclevelgap += (ele.dcEntity.dcNr -> ele.allocatedStock) }
                      else {
                        val dcGap = dclevelgap.get(ele.dcEntity.dcNr).get
                        dclevelgap.+=(ele.dcEntity.dcNr -> (dcGap + distQtyallocated))
                      }

                    }
                  }
                })
              }
            })
              exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) } foreach(ele=>{
               log.info("Article : "+ele.art_no+" allocated stock before: "+ele.allocatedStock+"participated allocatedstock before : "+praticipatedARt.allocatedStock )
              val alreadyPraticipatedINBBDArt = qtyAllocatedArtMap.contains((ele.avg, ele.dcEntity.dcNr))  
              val roundeTarQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(ele.allocatedStock, ele.dcmoq, ele.dcMoqFactor, selExArtEnt.reqPerc)
                  ele.allocatedStock =roundeTarQty
                  if(alreadyPraticipatedINBBDArt && ele.canExcahnge) praticipatedARt.allocatedStock = praticipatedARt.allocatedStock + ele.allocatedStock
                  else if(ele.canExcahnge) qtyAllocatedArtMap.+=((ele.avg, ele.dcEntity.dcNr) -> ele)
                  log.info("art_number"+ele.art_no+"allocated stock : "+ele.allocatedStock+"participated allocatedstock : "+praticipatedARt.allocatedStock )
              }) 
            }
      
      
      qtyAllocatedArtMap.values.foreach(ele => {
        if (ele.canExcahnge) {
          val artNo = ele.art_no.toString()
          val exNTSAArt = ListBuffer().++=(artDcStGlue.getArtDcStList(mainPage.getSelFilterEntity(), null, artNo,true,true).values)
          if (exNTSAArt.filter(_.avg == ele.avg).size == 0) noTidArt += ele
          val exSAArticles = ListBuffer().++=(artDcStGlue.getExchangeArtDcStList(noTidArt.toList, filterEnty,true,true).values)
          val finalList = (exNTSAArt).++=(exSAArticles)
           val targetList = if(RootAppConstants.ART_NO==artExSearchTyp._2) finalList.filter{x =>(selExArtEnt.bundleNo==x.bundleNo &&selExArtEnt.bundleNo==ele.gebi_nr)}
           else finalList
           if(targetList.isEmpty &&ele.allocatedStock>0 )remainingGap=remainingGap + ele.allocatedStock
            targetList.foreach(saArticle => {
              if (ele.avg == saArticle.avg) {
                saArticle.dcEntities.foreach(saDc => {
                  if (saDc.dcno == ele.dcEntity.dcNr) {
                  var remQty = saDc.getDCRemStock(saDc.orderList.toList)
                  remQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(remQty, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
       
                  if(remQty==0 || (remQty < ele.allocatedStock)) showErrorMsg(getKeyVal("stockDeficit") + "For Article AVG:" + saArticle.avg, target)
                  
                    //var tarQty = balQty + ele.allocatedStock here we are not adding bal qty of any thing is missing 
                  var tarQty = ele.allocatedStock
                    if (remQty >= tarQty) {
                      saDc.exDCAllocate_=(tarQty)
                      balQty = 0f 
                    } else if (remQty < tarQty) {
                       log.info("before remaining qty before rounding  " +ele.avg + " is " + remQty)
                       /*val adjustedRemQty = if(ele.reqPerc >0) UFMUtils.roundQtyToMoqBasedonPerc(remQty, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
                       else calcRoutine.getCeiled2MOQ(remQty, ele.dcmoq, ele.dcMoqFactor)
                      */
                      val adjustedRemQty = calcRoutine.getCeiled2MOQ(remQty, ele.dcmoq, ele.dcMoqFactor)
                      log.info("after remaining qty before rounding" +ele.avg + " is " + adjustedRemQty)
     
                      saDc.exDCAllocate_=(adjustedRemQty)
                      balQty = tarQty - adjustedRemQty
                    }
                  }
                })
              }
            })
          targetList.foreach(ele => {
            var blnExDCAllocate = false
            ele.dcEntities.foreach(deEle => {
              if (deEle.exDCAllocate > 0) blnExDCAllocate = true
            })
            if (blnExDCAllocate) liSAArt.append(ele)
          })
        } // end of if condition
      }) 
     liSAArt.toList.foreach(ele => ele.evaluateCalcFields())
     if(liSAArt.size>0)
       {
       addExchangeArticles(liSAArt, target,isFromBBD=true,boxCal=boxCal, isArtExchange =true)
       excahngeBBDList.++=:(exchangeArtList)
       }
      
     else log.info("No articles found to exchange for selected article: "+selExArtEnt.avg)
    } 
    else if(autoSGNoRes!="0"){
      filterEnty.artNo=selExArtEnt.artNo.toString()
      val targetArtList = artExchangeGlue.getExchangeArticles(filterEnty, autoArtNoRes, "", "", autoSGNoRes, "", true)
      val selArtDCEntites = selExArtEnt.dcEntities
      val exchangeArtList = targetArtList.filterNot(e => (e.avg == selExArtEnt.avg)).filter { lbart => lbart.availableStock > 0.00  }
     // articleSearchPanel.
      exchangeArtDCValidate(exchangeArtList, selArtDCEntites)
      //articleSearchPanel.
      exchangeArtDCStoreValidate(exchangeArtList, selArtDCEntites)
      var remainingGap = selExArtEnt.quantityGap.unary_-
      var balQty = 0f
      //exchangeArtList.foreach { e=>println(e.avg+" :: "+e.dcEntity.dcNr)}
      val dclist=selArtDCEntites.filter { x => x.quantityGap<0 }.map(_.dcno)
      var dclevelgap = HashMap[Int, Float]()
      //exchangeArtList.filter { x=>dclist. contains(x.dcEntity.dcNr) }.foreach { e=>println(e.avg+"--"+e.dcEntity.dcNr)
      var reqOrdList = exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) }.flatMap(_.artStockOrds).sortBy(_.delDate)
      log.info("stockorders size"+reqOrdList.size)
      log.info("stockorders"+reqOrdList)
      
      //exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) }sortBy ( _.availableStock ) foreach(ele => {
      reqOrdList.foreach(elem=>{
      log.info("stockrder remaining qunatity"+elem.remStock())
      val exchangeArtListInfo = exchangeArtList.filter(_.avg==elem.avg)
      if(elem.remStock()>0){
      exchangeArtListInfo.foreach(ele=>{
       
       var gap = selArtDCEntites.filter { x => x.dcno==ele.dcEntity.dcNr }.map(_.quantityGap.unary_-).head
        
        /*ufm 871 changes  dc gap already allocated is removing from the dc gap*/
        var alreadyAllocatedDcGap = 0f
        var distQtyallocated = 0f
       if(dclevelgap.contains(ele.dcEntity.dcNr)) alreadyAllocatedDcGap = dclevelgap.get(ele.dcEntity.dcNr).get
        gap = gap - alreadyAllocatedDcGap
       log.info("Article : "+ele.art_no+" allocated stock before: "+ele.allocatedStock+"gap : "+gap)
       if ((gap >= ele.availableStock || gap < ele.availableStock) && gap != 0  && remainingGap > 0 && gap >= elem.remStock()) {
          ele.availableStock=ele.availableStock - elem.remStock()
          remainingGap = remainingGap - elem.remStock()
          ele.allocatedStock = ele.allocatedStock + elem.remStock()
          distQtyallocated = elem.remStock()
          ele.canExcahnge  = true
        } else if (gap < ele.availableStock && gap != 0 && remainingGap > 0 && gap <= elem.remStock()) {
                  ele.availableStock = ele.availableStock - gap
                  ele.allocatedStock = ele.allocatedStock + gap
                  remainingGap = remainingGap - gap
                  distQtyallocated = gap
                  ele.canExcahnge = true
                }

                if (!dclevelgap.contains(ele.dcEntity.dcNr)) { dclevelgap += (ele.dcEntity.dcNr -> ele.allocatedStock) }
                else {
                  val dcGap = dclevelgap.get(ele.dcEntity.dcNr).get
                  dclevelgap.+=(ele.dcEntity.dcNr -> (dcGap + distQtyallocated))
                }
              })
            }
          })
        
       exchangeArtList.foreach(ele=>{
        if (ele.canExcahnge) {
          val artNo = ele.art_no.toString()
          val exNTSAArt = ListBuffer().++=(artDcStGlue.getArtDcStList(mainPage.getSelFilterEntity(), null, artNo,true).values)
          if (exNTSAArt.filter(_.avg == ele.avg).size == 0) noTidArt += ele
          val exSAArticles = ListBuffer().++=(artDcStGlue.getExchangeArtDcStList(noTidArt.toList, filterEnty,true).values)
          val finalList = (exNTSAArt).++=(exSAArticles)
           val targetList = if(RootAppConstants.ART_NO==artExSearchTyp._2) finalList.filter{x =>(selExArtEnt.bundleNo==x.bundleNo &&selExArtEnt.bundleNo==ele.gebi_nr)}
           else finalList
           if(targetList.isEmpty &&ele.allocatedStock>0 )remainingGap=remainingGap + ele.allocatedStock
            targetList.foreach(saArticle => {
              if (ele.avg == saArticle.avg) {
                saArticle.dcEntities.foreach(saDc => {
                  if (saDc.dcno == ele.dcEntity.dcNr) {
                  val remQty = saDc.getDCRemStock(saDc.orderList.toList)
                  if(remQty==0 || (remQty < ele.allocatedStock)) showErrorMsg(getKeyVal("stockDeficit") + "For Article AVG:" + saArticle.avg, target)
                  
                    var tarQty = balQty + ele.allocatedStock
                    if (remQty >= tarQty) {
                    val roundeTarQty = UFMUtils.roundQtyToMoqBasedonPerc(tarQty, saDc.moq, saDc.orderFactor, selExArtEnt.reqPerc)
                      saDc.exDCAllocate_=(roundeTarQty)
                        if (!dclevelgap.contains(ele.dcEntity.dcNr)) { dclevelgap += (ele.dcEntity.dcNr -> roundeTarQty ) }
                        else {
                          val dcGap = dclevelgap.get(ele.dcEntity.dcNr).get
                          dclevelgap.+=(ele.dcEntity.dcNr -> (dcGap+roundeTarQty))
                        }
                      balQty = 0f
                    } else if (remQty < tarQty) {
                      val roundedRemQty = UFMUtils.roundQtyToMoqBasedonPerc(remQty, saDc.moq, saDc.orderFactor, saArticle.reqPerc)                   
                      saDc.exDCAllocate_=(roundedRemQty)
                      if (!dclevelgap.contains(ele.dcEntity.dcNr)) { dclevelgap += (ele.dcEntity.dcNr -> roundedRemQty ) }
                        else {
                          val dcGap = dclevelgap.get(ele.dcEntity.dcNr).get
                          dclevelgap.+=(ele.dcEntity.dcNr -> (dcGap+roundedRemQty))
                        }
                      balQty = tarQty - remQty
                    }
                  }
                })
              }
            })
          targetList.foreach(ele => {
            var blnExDCAllocate = false
            ele.dcEntities.foreach(deEle => {
              if (deEle.exDCAllocate > 0) blnExDCAllocate = true
            })
            if (blnExDCAllocate) liSAArt.append(ele)
          })
        } // end of if condition
      })
      
      
     liSAArt.toList.foreach(ele => ele.evaluateCalcFields())
     if(liSAArt.size>0)addExchangeArticles(liSAArt, target,boxCal=boxCal, isArtExchange =true)	//ufm-1011
     else log.info("No articles found to exchange for selected article: "+selExArtEnt.avg)
    }
    }
    })
  
    log.info("doArtExchForAll process is  ended.")
  }// end of doArtExchForAll

  def doKeyDist(target: AjaxRequestTarget) {
    log.info("Article level key distribution is  started.")
    val artListWithQtyGap = (stockAssignArtList._masterList).filter(x => x.dcEntities.filter(_.quantityGap > 0).size > 0)

    artListWithQtyGap.foreach { ele =>
      stockAssignArtList.doKeyDistribution(ele)
      stockAssignArtList.printCalEntity(ele)
      ele.evaluateCalcFields()
    }
    val iskey = stockAssignArtList._masterList.flatMap { x => x.dcEntities.filter { x => x.quantityGap > 0 } }.size > 0
    btnPanel.setArtDcKeyDist(iskey, target)
    setArtDcSaveBtnStatus(true, target)

//    stockAssignArtList.selectedArticle = stockAssignArtList._masterList.isDefinedAt(stockAssignArtList.artListDataView.getCurrentPage().toInt * stockAssignArtList.pageSize) match {
//      case true  => stockAssignArtList._masterList.apply(stockAssignArtList.artListDataView.getCurrentPage().toInt * stockAssignArtList.pageSize)
//      case false => log.error("Could not get the next page article"); null
//    }

    target.add(buttonPanel)
    target.add(stockAssignArtList.mainwmc)
    target.add(artDcBlock)
    target.add(storeBlock)
    stockAssignArtList.currArtIndex = stockAssignArtList._masterList.indexOf(stockAssignArtList.selectedArticle)
    stockAssignArtList.currArtOnPaginatorIndex = stockAssignArtList.currArtIndex +1
    target.appendJavaScript("$('input[tabindex=" + stockAssignArtList.currArtOnPaginatorIndex + "]').select();")
  }
  
  /**
   * To respond on button panel ArtDC view add article button
   */
  def doAddArticle(target: AjaxRequestTarget) {
    log.debug("Article And DC view add article is clicked")
    launchAddArticleDialog(target)
  }

  /**
   * To add the new articles to the existing list of articles in art/dc panel.
   */
  def addNewArticles(newArticles: ListBuffer[StockAssignArticleEntity], target: AjaxRequestTarget) = {
    newArticles.foreach(_.setChangeType(StateChangeType.ADD))
    /* To set the save button enable status */

    setArtDcSaveBtnStatus(true, target)

    stockAssignArtList.addNewArticles(newArticles, target)
  }

  
  /**
   * To add the excahgne articles to the existing list of articles in art/dc panel.
   */
  def addExchangeArticles(newArticles: ListBuffer[StockAssignArticleEntity], target: AjaxRequestTarget, isFromBBD:Boolean = false, boxCal:Boolean = false, isArtExchange:Boolean=false) = {
    //newArticles.foreach(_.setChangeType(StateChangeType.ADD))
    
    /* To set the save button enable status */
    setArtDcSaveBtnStatus(true, target)

    stockAssignArtList.addExcahngeArticles(newArticles, target,isFromBBD, boxCal,isArtExchange=isArtExchange)
  }
  
  
  
  
  
  /**
   * To respond on button panel ArtDC view export button
   */
  def doExport(target: AjaxRequestTarget) {
    var expStatus = false
    try {
      if(stockAssignArtList.isNegStockExist ){
        showErrorMsg("Can not export due to discrepancies in the remaining stock, please do refresh", target)
      } else if(pushthrough)
      {
        removeMsg(target)
        var filterEty = getSelFilterEntity
        var stocOrdersForProj =ListBuffer[Long]()
        val preOrderOperations = new PreOrderOperations()
        val masterList = stockAssignArtList._masterList.filter(_.wishQty>0)
      //  stAssExpGlue.addArtSuppForPushThrough(masterList)
        val result = preOrderOperations.InsertIntoTransitionTableSTASPUSH(masterList, filterEty, filterEty.loggedInUserID)
        stocOrdersForProj.++=(result._2)
        if(stocOrdersForProj.size >0) stAssExpGlue.updateGREForStocOrds(stocOrdersForProj.distinct) //For duplicate values removed
        
      //  if(stocOrdersForProj.size >0) stAssExpGlue.callSupplierCommForStocOrders(filterEty.puar, stocOrdersForProj, RootAppConstants.SEND_ORDER_MODE,session,filterEty.loggedInUserID,target, filterEty.delDayDc.get, this)
      
        log.info("Start: STAS Export clicked"); val startTime = getLogTime
      /* Call the export here, if export check is passed, otherwise show the message to the user to crrect it */
           
        if (!filterEty.cutOffTime.equalsIgnoreCase("1+2")) {
          val ibcCheckedList = stAssExpGlue.getIntrDayEntities4STAS(filterEty)
          val finalArtList = ibcCheckedList.filter(ele => ele.IBC_KZ)
          finalArtList.groupBy { ele => (ele.ordDate, ele.delDate, ele.projArtId, ele.dcNo) }.foreach { ele =>
            stAssExpGlue.deallow_unexp_stk_ibc(ele._2.head.ordDate, ele._2.head.delDate, ele._2.head.projArtId, ele._2.head.dcNo)
          }
          val remArticles = ibcCheckedList.filter { ele => (!ele.IBC_KZ) }

          var artLiOfNegRemStock = stAssExpChkGlue.doExportPreChecks(
            filterEty.projektID, filterEty.orderDay, getDate(filterEty.deliveryDaySID), filterEty.cutOffTime.toInt, filterEty.selDC)

          if (artLiOfNegRemStock.length <= 0 && (!remArticles.isEmpty)) {
            expStatus = stAssExpGlue.doExport(getSelFilterEntity)
            /* Introduced as part of single dc export option, start */
            reloadDcExpMap(filterEty); doHistoryDataCheck(filterEty.orderDay, filterEty.deliveryDaySID, filterEty.cutOffTime, filterEty.projektID)
            /* Introduced as part of single dc export option, end */

            doArtDCRefresh(target)

            /* If the assigned qty is zero, if user does the export, the process will be done but not records are exported, as there are no 
           * qty > 0 records exists in ZB_BKZ_VERTEILUNG, QC_21184 fix */
            expStatus = stAssExpGlue.chkExpStatus(filterEty.orderDay, filterEty.deliveryDaySID, filterEty.cutOffTime, filterEty.projektID, filterEty.selDC)

            /* If export is done, show the message */
            if (expStatus) showInfo("stockAssignExportDone", target)
            else showError("stockAssignExportFailed", target)
          } else {
            val masterArtDcStList = doInitialize(getArticleDCStoreList(true).values.toList)
            stockAssignArtList.doRefresh(target, masterArtDcStList)
            /*if(remArticles.isEmpty){
              val resMsg = "No article quantity >0 to export"
            showErrorMsg(resMsg, target)
            }*/
            if (!remArticles.isEmpty) {
              val resMsg = (getKeyVal("exportPreCheckMessage") + getNRSMsg(artLiOfNegRemStock.groupBy(_.avg).keysIterator))
              showErrorMsg(resMsg, target)
            }
            //doCallCalcRoutineForNRSArticles(artLiOfNegRemStock.groupBy(_.avg), target)        	
          } //end of negRemStockArtLi               
        } //end of cut-off time check.
      log.info("End: STAS Export clicked" + getLogDuration(startTime))
        
      }else{    
      log.info("Start: STAS Export clicked"); val startTime = getLogTime
      /* Call the export here, if export check is passed, otherwise show the message to the user to crrect it */
      removeMsg(target)
      var filterEty = getSelFilterEntity
        if (!filterEty.cutOffTime.equalsIgnoreCase("1+2")) {
          val ibcCheckedList = stAssExpGlue.getIntrDayEntities4STAS(filterEty)
          val finalArtList = ibcCheckedList.filter(ele => ele.IBC_KZ)
          finalArtList.groupBy { ele => (ele.ordDate, ele.delDate, ele.projArtId, ele.dcNo) }.foreach { ele =>
            stAssExpGlue.deallow_unexp_stk_ibc(ele._2.head.ordDate, ele._2.head.delDate, ele._2.head.projArtId, ele._2.head.dcNo)
          }
          val remArticles = ibcCheckedList.filter { ele => (!ele.IBC_KZ) }

          var artLiOfNegRemStock = stAssExpChkGlue.doExportPreChecks(
            filterEty.projektID, filterEty.orderDay, getDate(filterEty.deliveryDaySID), filterEty.cutOffTime.toInt, filterEty.selDC)

          if (artLiOfNegRemStock.length <= 0 && (!remArticles.isEmpty)) {
            expStatus = stAssExpGlue.doExport(getSelFilterEntity)
            /* Introduced as part of single dc export option, start */
            reloadDcExpMap(filterEty); doHistoryDataCheck(filterEty.orderDay, filterEty.deliveryDaySID, filterEty.cutOffTime, filterEty.projektID)
            /* Introduced as part of single dc export option, end */

            doArtDCRefresh(target)

            /* If the assigned qty is zero, if user does the export, the process will be done but not records are exported, as there are no 
           * qty > 0 records exists in ZB_BKZ_VERTEILUNG, QC_21184 fix */
            expStatus = stAssExpGlue.chkExpStatus(filterEty.orderDay, filterEty.deliveryDaySID, filterEty.cutOffTime, filterEty.projektID, filterEty.selDC)

            /* If export is done, show the message */
            if (expStatus) showInfo("stockAssignExportDone", target)
            else showError("stockAssignExportFailed", target)
          } else {
            val masterArtDcStList = doInitialize(getArticleDCStoreList(true).values.toList)
            stockAssignArtList.doRefresh(target, masterArtDcStList)
            /*if(remArticles.isEmpty){
              val resMsg = "No article quantity >0 to export"
            showErrorMsg(resMsg, target)
            }*/
            if (!remArticles.isEmpty) {
              val resMsg = (getKeyVal("exportPreCheckMessage") + getNRSMsg(artLiOfNegRemStock.groupBy(_.avg).keysIterator))
              showErrorMsg(resMsg, target)
            }
            //doCallCalcRoutineForNRSArticles(artLiOfNegRemStock.groupBy(_.avg), target)        	
          } //end of negRemStockArtLi               
        } //end of cut-off time check.
      log.info("End: STAS Export clicked" + getLogDuration(startTime))
      }
    } catch {
      case e: Exception => {
        log.error("Stock Distribution Export failed, reason:" ,e)
        showError("stockDistributionExportFailed", target)
      }
    } finally {
      log.info("Stock distribution export status:" + expStatus)
    }
  } //end of doExport

  /**
   * To get the negitive remaining stock article msg.
   */
  def getNRSMsg(iterAvg: Iterator[ArtVarGeb]): String = {
    var result = ""
    var nrsArticles = new ListBuffer[Int](); iterAvg.foreach(avg => nrsArticles.append(avg.artNo));
    result = nrsArticles.mkString(",")
    result
  } //end of getNRSMsg

  //  /**
  //   * To run call the calculation routine for the article and dc combination  
  //   */
  //  def doCallCalcRoutineForNRSArticles(artNRSMap:Map[ArtVarGeb, ListBuffer[ExportPreCheck]], target: AjaxRequestTarget):Unit = {
  //  	var artNRSlb = ListBuffer[ArtVarGeb]()
  //  	var artNRSlbManualCorrection = ListBuffer[ArtVarGeb]()
  //  	
  //  	if(isAllNRSArticlesOpened(artNRSMap.keysIterator)) {  	
  //	  	artNRSMap.foreach(eleNRS => {	
  //	    	val artNRSAvb = eleNRS._1
  //	      val lbEPC     = eleNRS._2
  //	      
  //	      artNRSlb.append(artNRSAvb)
  //	      
  //	      var dcGrp     = lbEPC.groupBy(_.dc)        
  //	      dcGrp.foreach(dcEle => {
  //	      	val dcNo = dcEle._1
  //	      	val remQty = doRunCalcRoutineForNRSArticle(artNRSAvb, dcNo)
  //	      	if(!remQty.isNaN()  && remQty < 0) {
  //	      		if(!artNRSlbManualCorrection.contains(artNRSAvb)) artNRSlbManualCorrection.append(artNRSAvb)
  //	      	}      	
  //	      })            
  //	    })
  //	    
  //	    if(artNRSlb.size > 0) {	    	
  //	    	log.error("AutoCorrected Articles:" + artNRSlb.diff(artNRSlbManualCorrection))
  //	    	log.error("ManualCorrection required Articles:" + artNRSlbManualCorrection)  
  //	    	
  //	    	val autoCorrArt = artNRSlb.diff(artNRSlbManualCorrection)    	
  //	    	var autoCorrArtNosLb = new ListBuffer[Int](); autoCorrArt.foreach(avg => autoCorrArtNosLb.append(avg.artNo));    	
  //	    	var manualCorrArtNosLb = new ListBuffer[Int](); artNRSlbManualCorrection.foreach(avg => manualCorrArtNosLb.append(avg.artNo))
  //	    	
  //	    	showMsg(getKeyVal("exportPreCheckMessage"), target, msgTypeError)
  //	    	val strMsgAutoCorr = getKeyVal("autoCorrectedArticles") + autoCorrArtNosLb.mkString(",")
  //	    	val strMsgManCorr  = getKeyVal("manualCorrectionrequiredArticles") + manualCorrArtNosLb.mkString(",")
  //	    	
  //	    	log.debug("Msg for Auto Correction:" + strMsgAutoCorr)
  //	    	log.debug("Msg for Manual Correction:" + strMsgManCorr)
  //	    	
  //	    	/* Check for calculation done for NRS articles or not */
  //	    	if(autoCorrArt.size > 0 || artNRSlbManualCorrection.size > 0) {
  //	    		stockAssignArtList.doRefresh(target, stockAssignArtList._masterList.toList)
  //	    	}//end of calc check.
  //	    	
  //	    	if(autoCorrArt.size > 0) showMsg(strMsgAutoCorr, target, msgTypeError)
  //	    	if(artNRSlbManualCorrection.size > 0) showMsg(strMsgManCorr, target, msgTypeError)    	
  //	    	    	
  //	    	if(autoCorrArt.size > 0 || artNRSlbManualCorrection.size > 0) setArtDcSaveBtnStatus(true, target)    	
  //	    } else {
  //	    	log.info(" ******************  No auto or manual correction is required ******************* ")
  //	    }//end of NRS art list check.	  	
  //  	} else {    		
  //  		var allNRSArts = new ListBuffer[Int](); artNRSMap.keysIterator.foreach(avg => allNRSArts.append(avg.artNo));
  //  		if(allNRSArts.size > 0) {
  //  			showMsg(getKeyVal("exportPreCheckMessage"), target, msgTypeError)
  //  			showMsg((getKeyVal("openNRSCorrectionrequiredArticles") + allNRSArts.mkString(",")), target, msgTypeError)
  //  		}//end of size check
  //  	}//end of NRS articles opened check.  	
  //  }//end of doCallCalcRoutineForNRSArticles
  //  
  //  /**
  //   * To check whether all NRS articles are opened or not.
  //   */
  //  def isAllNRSArticlesOpened(nrsArt:Iterator[ArtVarGeb]): Boolean = {
  //  	var isOpend = true  	
  //  	nrsArt.foreach(nrsAVG => {
  //  		if(stockAssignArtList._masterList.filter(art => art._artNo == nrsAVG.artNo && 
  //  				art._varNo == nrsAVG.varNo && art._bundleNo == nrsAVG.gebNo).size <= 0) isOpend = false 
  //  	})
  //  	
  //  	log.info("isAllNRSArticlesOpened check status:" + isOpend)
  //  	
  //  	isOpend
  //  }//end of isAllNRSArticlesOpened
  //  
  //  /** 
  //   * To run the calculation routine 
  //   */
  //  def doRunCalcRoutineForNRSArticle(avb: ArtVarGeb, dc: Int):Float = {
  //  	var remQty:Float = Float.NaN 
  //  	var artNRSlb = stockAssignArtList._masterList.filter(ele => (ele._artNo == avb.artNo && ele.varNo == avb.varNo && ele.bundleNo == avb.gebNo))
  //  	if(artNRSlb.size > 0) {
  //  		var artNRS = artNRSlb(0) 
  //  		
  //  		/* Get the current index of the article and run the calculation 
  //  		 * and re-insert in the main list */
  //  		val currIndex = stockAssignArtList._masterList.indexOf(artNRS)
  //  		
  //  		val calcEnty = artNRS.doRunCalcRoutineForNRS(artNRS.STORE, calcRoutine, dc)  		  		
  //  		if(calcEnty != None) remQty = calcEnty.get.distEntity.head.remQty
  //  		
  //  		/* Re-insert the calculated article entity to the main list with change type UPDATE */
  //  		artNRS.setChangeType(StateChangeType.UPDATE)
  //  		stockAssignArtList._masterList(currIndex) = artNRS  		
  //  	}//end of size check.  	
  //  	
  //  	remQty	
  //  }//end of clacRoutine 

  /**
   * To respond on button panel ArtDC view refresh button
   */
  def doArtDCRefresh(target: AjaxRequestTarget) {
    log.info("Start: STAS refresh"); val startTime = getLogTime
    /* Get the new list based on selected criteria and initialize the list for disply*/
    masterArtDcStList = doInitialize(getArticleDCStoreList(true).values.toList)
    var isRecalcStatus = (masterArtDcStList.filter(_.quantityGap < 0).size > 0 ||
      stockAssignArtList.mixedArtList(masterArtDcStList.to[ListBuffer])
    .filter(_.isNegativeRemStockExist).size > 0)
    isRecalcStatus = if(pushthrough) false else if(isHistoryData) false else isRecalcStatus    
    stockAssignArtList.doRefresh(target, masterArtDcStList)
    stockAssignArtList.isNegStockExist = false
    setArtDcSaveBtnStatus(false, target)
    setStocOrdReqBtnStatus(false, target)
    val exportButtonCheck = if(!isHistoryData){
      if(ws_Export && pushthrough) false else true
    } else false  
    setExportBtnStatus(exportButtonCheck, target)
    setAddArticleBtnStatus(if(pushthrough) false else if(isHistoryData) false else true, target)
    btnPanel.setArtDcRecalc(isRecalcStatus, target)
    val iskey =masterArtDcStList.flatMap { x => x.dcEntities.filter { x => x.quantityGap>0 } }.size>0
    btnPanel.setArtDcKeyDist((iskey && (if(pushthrough) false else if(isHistoryData) false else true)), target)
    val isArtExchange = (masterArtDcStList.filter(ele => ele.wishQty > 0 && !ele.getChangeType().toString().equalsIgnoreCase("ADD")).size > 0
    && !isHistoryData && masterArtDcStList.filter(_.quantityGapForDisplay() < 0).size > 0 && (autoArtNo==false) && (pushthrough==false))
    btnPanel.setArtExchangeForAll(isArtExchange, target)
    removeMsg(target) /* to remove the msgs in feedback panel if any */
    RootApp.clearDelOrdList
    excahngeBBDList.clear()
    log.info("End: STAS refresh"  + getLogDuration(startTime))
  } //end of art dc refresh

  /**
   * To respond on button panel Store view save button
   */
  def doSaveStore(target: AjaxRequestTarget): Boolean = {
    log.debug("Store view save is clicked")
    var saveSuccessful = true
    try {
      var currIndexArticle = stockAssignArtList.getCurrentIndexArticle
       var lb = artDcStGlue.getCuttOffTimes(getSelFilterEntity.puar)
      var result = true //artDcStGlue.getRefreshArticleData(currIndexArticle.STORE, getSelFilterEntity(), currIndexArticle) //-ve gi manoj
//IM21975306 - negative pending GI issue
      if (getSelFilterEntity.cutOffTime.toInt == 1 && validateCutoffTime(lb(1), getSelFilterEntity.orderDay) && !result){
        showErrorMsg("Discrepancies in the remaining stock for the article " + currIndexArticle.avg + ", please do refresh", target)
        saveSuccessful=false;saveSuccessful
      }
      else {
      
      var ordMsgList = validate.isArtHasDelOrds(stockAssignArtList._masterList,currIndexArticle)
      if (!ordMsgList.isEmpty) ordMsgList.foreach(f => showInfoMsg(f, target))
      /* doSyncOperation, with current navigation/visible article */
      else {

          if (currIndexArticle != null) {
            var param = new ListBuffer[StockAssignArticleEntity]()
            param.append(currIndexArticle)
            /*UFM-565 autoexport leads to wrong exported qty*/
            val stEntites = param.flatMap(ele => ele.dcEntities.flatMap { ele => ele.stEntities })
             
            stEntites.foreach(ele => {
              log.info("is store qtys really changed" + ele.isStoreQtychanged +"ele.quantityGap"+ele.quantityGap)
              if (mainPage.isAutoExpAllowed && ele.quantityGap != 0 && ele.isStoreQtychanged ) ele.fixed_=(true)
              else if (mainPage.isAutoExpAllowed && ele.quantityGap == 0) ele.fixed_=(false)
            })

            (mainPage.isAutoExpAllowed && stEntites.filter(_.fixed).size > 0) match {
              case true  => stEntites.foreach(ele => ele.fixed_=(true))
              case false =>
            }

            if (artDcStGlue.doSync(param, getSelFilterEntity())) {
              /* To reset the change type to NONE, for parent and its chailds */
              currIndexArticle.doResetChangeType
            }
          }
      }
      saveSuccessful
      }
    } catch {
      case e: Exception => {
        saveSuccessful = false
        log.error("Selected Article sync operation with DB is failed, reason:" ,e)
        showErrorMsg(getKeyVal("saveArticleFailed"), target)
        saveSuccessful
      }
    } //end of try	
  } //end of doSaveStore

  /**
   * To respond on button panel Store view calculate button
   */
  def doCalculate(target: AjaxRequestTarget, showStoreView: Boolean) {
    log.debug("Store view calculate is started")
    /* Store assigned value is changed, call the calc routine, on store level */
    val tourlist= RootApp.getSplitAndexcludeToursList(getSelFilterEntity.puar)
    val tourmap = if(tourlist(0))RootApp.getStoreTourList(getSelFilterEntity.puar).filter(p=>(p._2.productIterator.toList).count { x => x==1 }>0) else null
    
    var currIndexArticle = stockAssignArtList.getCurrentIndexArticle
    var outSts =List[Int]()
    if(tourlist(0)) {
      if(currIndexArticle!=null){
       val stls= currIndexArticle.dcEntities.flatMap(_.stEntities)
      stls.foreach { st =>
       tourmap.get(st.hier_lfd).map(f => {
      val con:Boolean= if(st.wishQty>0) true 
        else { 
          if(f._1==1 && !tourlist(1)) true
        else if(f._2==1 && !tourlist(2)) true
        else if(f._3==1 && !tourlist(3)) true
        else if(f._4==1 && !tourlist(4)) true else false
        }
        if(!con) outSts=outSts :+ st.sid
      })
      }
      }
    }
    val msg = if(outSts.size>0)"The stores "+outSts.mkString(",")+" will not get push quantities, because all the split tours are excluded in puar level."    else ""
      
    if (currIndexArticle != null) {
        var isDecimal=false
        val dcEntity = currIndexArticle.dcEntities.head
        var dcMoq = currIndexArticle.dcEntities.head.moq
          if(dcMoq% 1 != 0){
            isDecimal=true
          }
          else{
            isDecimal=false
          }
      val boxArtCalCheck = if(isDecimal ==true && currIndexArticle.boxDisplay && dcEntity.orderFactor == false && currIndexArticle.kgPiece == 1)true else false
      val zeroMoqCheck = if(RootApp.sqsBoxCap(mainPage.getSelFilterEntity().puar.toInt).equalsIgnoreCase("1")&&currIndexArticle.dcEntities.head.moq == 0f && currIndexArticle.kgPiece == 1) true else false
     
      val calcEnty = currIndexArticle.doRunCalcRoutine(currIndexArticle.STORE, calcRoutine,reqPerc=currIndexArticle.reqPerc, isAutoExpAllowed = isAutoExpAllowed,tourlist=tourlist,tourmap=tourmap,isBoxArtCalCheck=boxArtCalCheck,isZeroMoq= zeroMoqCheck)

      if (showStoreView) {
          currIndexArticle.dcEntities.map(ele=> ele.remQty_=(ele.getDCRemStock(ele.orderList.toList)) )
          currIndexArticle._remQty = currIndexArticle.dcEntities.foldLeft(0f)(_+_.remQty)
        stockAssignArtList.launchStorePanel(target, currIndexArticle)
        //	      if (calcEnty != None && calcEnty.get.remQty < 0) {      
         val lstNegDCs = calcEnty.get.distEntity.filter(_.remQty<0)
         
        // val lstNegDCs = calcEnty.get.distEntity.filter(ele=>remQtyCheck(ele.moq,ele.moqFlag,currIndexArticle.reqPerc,ele.remQty))
         
         //val maxAllowedNegitavieQty = UFMUtils.maxAllowedQtyBasedOnPerc(currIndexArticle.moq, currIndexArticle.ordFactor, currIndexArticle.reqPerc)
         
        if (calcEnty != None && lstNegDCs.size > 0) {
          
          lstNegDCs.foreach(dc => {
            val erroMsg = getKeyVal("dc") + " " + dc.dcNr + " " + getKeyVal("remQty") + dc.remQty + " "+ getKeyVal("assignedQtyExceedsTheRemainingQty")
            showErrorMsg(erroMsg, target)
          })

        } else {
          setCalcBtnStatus(false, target);
          removeMsg(target)
        }
      } //end of store view check.
    } //end of null check.
    if(msg.nonEmpty)showInfoMsg(msg,target)
    log.debug("Store view calculate is ended")
  } //end of doCalculate  

  
  def remQtyCheck(moq:Float,moqFlag:Boolean,reqPerc:Float,remQty:Float):Boolean={
    
    val maxAllowedNegitavieQty = UFMUtils.maxAllowedQtyBasedOnPerc(moq, moqFlag, reqPerc)
    (remQty <= 0 && scala.math.abs(remQty) > maxAllowedNegitavieQty ) 
  }
  def validateCutoffTime(cutofftime: String, ordday: Date): Boolean = {
    var blnResult = false
    var cdl = -1

    val dateFormat = DateUtil.dateFormat
    val timeFormat = new SimpleDateFormat("HH:mm")
    val dateTimewithSesFormat = new SimpleDateFormat("dd.MM.yyyy HH:mm:ss")

    if (DateUtil.isSameDay(ordday, DateUtil.getDate(dateFormat.format(DateUtil.getCurrentDate())))) {

      if ((cutofftime != null) && (!cutofftime.equals(""))) {
        cdl = cutofftime.replace(":", "").toInt
        val currTime = (DateUtil.getLocalDateTime(dateTimewithSesFormat.format(new Date()), timeFormat).replace(":", "")).toInt
        log.debug(" currTime:" + currTime + " cutofftime:" + cdl)
        if (currTime > cdl) {
          blnResult = true
        }
      }
    } else { blnResult = true }
    blnResult
  }
  
  /**
   * To respond on button panel Store view back to article button
   */
  def doBackToArt(target: AjaxRequestTarget) {
    log.debug("Store view back to article is clicked")
    showArtDCView(target)
  }

  /**
   * To respond on button panel Store view refresh button
   */
  def doStoreRefresh(target: AjaxRequestTarget) {
    log.debug("Store view refresh is clicked")
    log.info(s"${RootAppConstants.TRANS_BEGIN} doStoreRefresh process started.")
    /* Get the current selected indexed article */
    var currIndexArticle = stockAssignArtList.getCurrentIndexArticle
    /* To check whether the selected article */
    if (currIndexArticle != null) {
      log.debug(" Refreshed article no and tid:" + currIndexArticle.avg + ", " + currIndexArticle.tid)
      currIndexArticle.stocOrdReq_=(false)
      /* Get the only selected entity from DB, to refresh the store view */
      var saArtDcStDBEnty = doInitialize(getArticleDCStoreList(true,currIndexArticle).values.toList)
      log.debug("saArtDcStDBEnty" + saArtDcStDBEnty.size + " " + saArtDcStDBEnty.get(0))
      stockAssignArtList.doStoreRefresh(target, saArtDcStDBEnty)
      /* Set the button panel statuses accordingly */
      setStoreSaveBtnStatus(false, target)
      setCalcBtnStatus(false, target)
    } //end of selected entity null check.
    removeMsg(target) /* to remove the msgs in feedback panel if any */
    log.info(s"${RootAppConstants.TRANS_BEGIN} doStoreRefresh process ended.")
  } //end of doStoreRefresh

  /**
   * Method to view the Article, DC info
   */
  def showArtDCView(target: AjaxRequestTarget) = {
    this.isArtDCBlockVisible = true
    this.isStoreBlockVisible = false

    val currSelArt = stockAssignArtList.selectedArticle
    stockAssignArtList.selectedArticle_=(currSelArt)
    stockAssignArtList.currArtIndex_=(stockAssignArtList._masterList.indexOf(currSelArt))

    target.add(artDcBlock)
    stockAssignArtList.populateChildRecords(target, currSelArt)
    target.add(storeBlock)

    // for focussing 
    target.appendJavaScript("var txtfield=$('input.[tabIndex=" + (stockAssignArtList.currArtOnPaginatorIndex) + "]');$(txtfield).select();")

    setBtnVisibility(true, target)

    /* To set the article dc save button status, like in back to article button click 
     * if the article list is changed by adding new article or update the existing articles 
     * then the save button has to be enabled */
    if (stockAssignArtList.selectedArticle != null) {
      setArtDcSaveBtnStatus(stockAssignArtList.isArtListChanged, target)
    }
     val iskey =stockAssignArtList._masterList.filter { x => x.dcEntities.filter { x => x.quantityGap>0 }.size>0 }.size>0
     btnPanel.setArtDcKeyDist(iskey, target)
  } //end of changeToMainView

  /**
   * Method to view the store info
   */
  def showStoreView(target: AjaxRequestTarget) = {
    this.isArtDCBlockVisible = false
    this.isStoreBlockVisible = true
    target.add(artDcBlock)
    target.add(storeBlock)
    setBtnVisibility(false, target)
  } //end of changeToMainView

  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.info("entering onInitialize()")
    super.onInitialize()
    this add artDcBlock
    this add storeBlock
    //this add directStoreLnkWmc
    log.info("leaving onInitialize()")
    if(tranEnd !="" && tranEnd!=null){
    log.info(s"${tranEnd} STAS submitparameters: " + pageParameters)
    pageParameters.remove("tranBegin", RootAppConstants.TRANS_BEGIN)
    } else log.info(s"${ RootAppConstants.TRANS_BEGIN} STAS submitparameters: " + pageParameters)
  } //end of onInitialize	

  /**
   * To save the entire article data including DC and Store
   */
  def doSaveArticle(target: AjaxRequestTarget, isFromStasToStoc: Boolean = false):Boolean = {
    var result = false
    try {
      /* Delete the existing msg if any, and for newly added article does not have orders show information msg. */
      removeMsg(target)
      var sbValidate = validate.isValidArticleList(stockAssignArtList._masterList)
      if (sbValidate.length() > 0) showInfoMsg(sbValidate.toString(), target)

      var ordMsgList = validate.isArtHasDelOrds(stockAssignArtList._masterList,null)
      if (!ordMsgList.isEmpty) ordMsgList.foreach(f => showInfoMsg(f, target))
      else {
        
        
      /* Check for calculation, whether it is done or not */
      var sbIsCalcDone = validate.isCalcDone(stockAssignArtList._masterList)
      val checkList= stockAssignArtList._masterList.filter(ele=>ele.isIBCChanged)
      
      
     
     val user=getLoggedInUserID
     if(!checkList.isEmpty){       
      val noOfRecords= artDcStGlue.updateIBC(checkList,user)     
       log.debug("number of records updated for IBC flag : " + noOfRecords)      
     }
        if (sbIsCalcDone.length() == 0) {
            /*UFM-565 autoexport leads to wrong exported qty*/
           val stEntites = stockAssignArtList._masterList.flatMap(ele => ele.dcEntities.flatMap { ele => ele.stEntities })
            stEntites.foreach(ele => {
              if (mainPage.isAutoExpAllowed && ele.quantityGap != 0 && ele.isStoreQtychanged) ele.fixed_=(true)
              else if (mainPage.isAutoExpAllowed && ele.quantityGap == 0) ele.fixed_=(false)
            })
            (mainPage.isAutoExpAllowed && stEntites.filter(_.fixed).size > 0) match {
              case true  => stEntites.foreach(ele => ele.fixed_=(true))
              case false =>
            }

       	if (artDcStGlue.doSync(stockAssignArtList._masterList, getSelFilterEntity())) {
                       
            /* Here BBD dist qty will updated if art exchange done from BBD art list*/ 
            if(excahngeBBDList.size >0 ){
              artDcStGlue.updateBBDDistQty(excahngeBBDList,user)
              excahngeBBDList.clear()
            }

            //val ststus=stAssExpGlue.deallow_unexp_stk_ibc(getSelFilterEntity.orderDay)

            if (!isFromStasToStoc) doArtDCRefresh(target)

            /* To set the save button status */
            setArtDcSaveBtnStatus(false, target)
            result = true
          }
        } else {
        showErrorMsg(sbIsCalcDone.toString(), target)
      }
      }
    } catch {
      case e: Exception => {
        log.error("Articles sync operation with DB is failed, reason:" ,e)
        showError("saveArticleFailed", target)
      }
    }
    result
  } //end of doSaveArticle
  
  
  def getTwoDicimal1(value: Float) = {
    //(Math.floor(value * 10) / 10).toFloat;
       round(value*100).toFloat / 100
  }
  
  /**
   * UFM-285 allow recalc for all active items in one step
   * To perform the fair share logic.
   */
  def doFairshare4ButtonPanel(artList: ListBuffer[StockAssignArticleEntity], target: AjaxRequestTarget): Unit = {
    var filterEty = getSelFilterEntity
    
    //To get all stock orders and update stock details
    val stockOrdList = stAssArtGlue.getStockOrderDetails(artList, filterEty)
    StockDetailsUpdate.updateStockDetails(stockOrdList, artList, filterEty)
 
  
    //Perfrom calculation routine
    artList.foreach(artikel => {
      val assQty = artikel.assQty
      artikel.assQty = 0
      performCalc4ButtonPanel(artikel, calcRoutine)
      var qtyTobeRemoved = 0f
      artikel.dcEntities.foreach(dcEnty => {
        /*UFM-342 Misbehaving Recalc all button in the STAS screen*/
        val remQty = dcEnty.assQty + (dcEnty.orderList.filter(_.remStock() > 0).foldLeft(0f)(_+_.remStock()))
        val wishQty = dcEnty.wishQty
        dcEnty.orderList.foreach(ele =>  if(ele.remStock() < (-dcEnty.moq)) ele.isSelected = false)
        qtyTobeRemoved = qtyTobeRemoved + (if (remQty >= wishQty) 0 else wishQty - remQty)
      })
      artikel.assQty = if (artikel.wishQty > assQty) artikel.wishQty - qtyTobeRemoved else assQty
      artikel.isFromRecalc = true
      artikel.dcEntities.map(ele => ele.wishQty = getTwoDicimal1(ele.wishQty))
      performCalc4ButtonPanel(artikel, calcRoutine)
      artikel.isFromRecalc = false
      artikel.isNegativeRemStockExist = artikel.dcEntities
      .filter(eleDC => eleDC.orderList.filter(_.remStock() < (-eleDC.moq)).size > 0).size  > 0
    }) // end of foreach block
    //Refresh the artDcBlock & storeBlock
    val isRecalcStatus = (masterArtDcStList.filter(_.quantityGap < 0).size > 0 ||
      stockAssignArtList.mixedArtList(masterArtDcStList.to[ListBuffer]).filter(_.isNegativeRemStockExist).size > 0)
    buttonPanel.setArtDcRecalc(isRecalcStatus, target)
    stockAssignArtList.selectedArticle.isNegativeRemStockExist =  stockAssignArtList.selectedArticle.dcEntities
    .filter(eleDC => eleDC.orderList.filter(_.remStock() < (-eleDC.moq)).size > 0).size  > 0
    setArtDcSaveBtnStatus(true, target)
    target.add(buttonPanel)
    target.add(stockAssignArtList.mainwmc)
    target.add(artDcBlock)
    target.add(storeBlock)
  }// end of doFairshare4ButtonPanel
  
  /**To perform calculation routine for the seletced article */
  def performCalc4ButtonPanel(selectedArticle: StockAssignArticleEntity, calcRoutine: CalcRoutine): Unit = {
    log.debug("Calc routine begin")
    var zeroMoqCheck = if(RootApp.sqsBoxCap(mainPage.getSelFilterEntity().puar.toInt).equalsIgnoreCase("1")&&selectedArticle.dcEntities.head.moq == 0f && selectedArticle.kgPiece == 1) true else false
    /* Article assigned value is changed, call the calc routine, on article level */
    selectedArticle.doRunCalcRoutine(selectedArticle.ARTICLE, calcRoutine, -1,reqPerc=selectedArticle.reqPerc,isZeroMoq = zeroMoqCheck)
    log.debug("Calc routine ends")
    /* To set the calculation fields, based on the newly modified wish and assigned stock */
    selectedArticle.evaluateCalcFields
  }


  /**
   * To get the selected article, in artcle panel.
   */
  def getSelectedArticle(): StockAssignArticleEntity = {
    stockAssignArtList.selectedArticle
  }

  /**
   * To get the current index article entity, this current index is managed by the
   * navigation buttons in store panel.
   */
  def getCurrentIndexArticle(): StockAssignArticleEntity = {
    stockAssignArtList.getCurrentIndexArticle
  }

  /* Create a modal window component and add it to the Panel */
  var addArtModal = new ModalWindow("AddArticleModalWindow")
  this add (addArtModal)
  val modalpanel = new StockAssignAddArticle(addArtModal: ModalWindow, addArtModal.getContentId, this)
  addArtModal.setContent(modalpanel)
  addArtModal.setInitialWidth(1000)
  addArtModal.setInitialHeight(700)

  addArtModal.setTitle(getKeyVal("addArticleTitle"))
  addArtModal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
    def onClose(target: AjaxRequestTarget) = {}
  })

  /** To show Stock details panel */
  def launchAddArticleDialog(target: AjaxRequestTarget) {
    /* To load the list of articles from the data base */
    modalpanel.getEntityData()
    /* Show the dialog */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    addArtModal.show(target)
  } //end of launchAddArticleDialog

  /**
   * To know whether the logged in user capable of read and write operations or only read or no access
   * In no access case we should not give the menu item itself.
   */
  def getStkAssUserRole() = {
    var lbUsrRoles: ListBuffer[Int] = new ListBuffer()
    var usrRole = UserRole.READ
    try {
      val optUsrEnty = getSession().asInstanceOf[RootSession].userRoles
      optUsrEnty.foreach(ue => lbUsrRoles.append(ue.funcID))
      if (lbUsrRoles.contains(UserRole.ADMIN) || lbUsrRoles.contains(UserRole.SC) || lbUsrRoles.contains(UserRole.CM)) {
        usrRole = UserRole.FULLACCESS
      } else if (lbUsrRoles.contains(UserRole.READ)) {
        usrRole = UserRole.READ
      } else if (lbUsrRoles.contains(UserRole.STORE) || lbUsrRoles.contains(UserRole.STORE2)) {
        usrRole = UserRole.NOACCESS
      }
    } catch {
      case e: Throwable => log.error("getStkAssUserRole operation is failed:" ,e)
    } finally { log.info("getStkAssUserRole status:" + usrRole) }

    usrRole
  } //end of isAdminUser
  /** Only when user has a role related to READWRITE, it will not treat is as history */
  def isHistoryMode = if (stkAssUserRoule.equals(UserRole.FULLACCESS)) false else true

  /* To enable/disable the art dc save button */
  def setArtDcSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {
    btnPanel.setArtDcSaveBtnStatus(isSaveReq, target)
  }

  /* To enable/disable the store save button */
  def setStoreSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {
    btnPanel.setStoreSaveBtnStatus(isSaveReq, target)
  } //end of setSaveEnabled

  def setStoreRefreshBtnStatus(isArtEx: Boolean, target: AjaxRequestTarget) = {
    btnPanel.setStoreRefreshBtnStatus(isArtEx, target)
  }
    
  /* To enable/disable the calc button */
  def setCalcBtnStatus(isCalcReq: Boolean, target: AjaxRequestTarget) = {
    btnPanel.setCalcBtnStatus(isCalcReq, target)
  }

  /* To set the add article button status enable/disable */
  def setAddArticleBtnStatus(isAddArtReq: Boolean, target: AjaxRequestTarget) = {
    btnPanel.setAddArticleBtnStatus(isAddArtReq, target)
  } //end of setSaveEnabled)

  /* To enable/disable the export button, currently we are not using this as it is handled in 
   * setArtDcSaveBtnStatus method of StockAssignButtonPanel class. */
  def setExportBtnStatus(isExportReq: Boolean, target: AjaxRequestTarget) = {
    btnPanel.setExportBtnStatus(isExportReq, target)
  } //end of setSaveEnabled

  /* To enable/disable the save button */
  def setBtnVisibility(isArtDCView: Boolean, target: AjaxRequestTarget) = {
    btnPanel.setBtnVisibility(isArtDCView, target)
  }

  /* To enable/disable the store save button */
  def setStocOrdReqBtnStatus(isStocOrdReq: Boolean, target: AjaxRequestTarget) = {
    btnPanel.setStocOrdReqBtnStatus(isStocOrdReq, target)
  } //end of setSaveEnabled 

  /* To know whether the store is modified or not */
  def isStoreModified: Boolean = btnPanel.isStoreModified

  /* To know whether the modified store is calculated after modified */
  def isStoreCalcDone: Boolean = btnPanel.isStoreCalcDone
  
  /**
   * To get stock order map, which will be sent as a parameter to stock order, to know
   * the articles and dcs and the quantity that needs to be placed.
   */
  def getStockOrdMap(): HashMap[ArtVarGeb, ListBuffer[(Int, Float)]] = {
    val result = HashMap[ArtVarGeb, ListBuffer[(Int, Float)]]()
    stockAssignArtList._masterList.filter(_.stocOrdReq).foreach(art => {
      art.dcEntities.foreach(dc => {
        if (result.keys.toList.contains(art.avg)) {
          var lb = result.get(art.avg).get
          if(art.boxDisplay && art.kgPiece ==1 && dc.orderFactor){
            log.info(" first session map insert inside box " + art.avg +  "article stock " + dc.getStockOrdQty  )
          lb.append((dc.dcno, (dc.getStockOrdQty/dc.moq))); result.put(art.avg, lb)
          }else{
           log.info("first session map insert " + art.avg +  "article stock " + dc.getStockOrdQty  )
           lb.append((dc.dcno, dc.getStockOrdQty)); result.put(art.avg, lb) 
          }
        } else {
          if(art.boxDisplay && art.kgPiece ==1 && dc.orderFactor){
            log.info("session map insert inside box " + art.avg +  "article stock " + dc.getStockOrdQty  )
          result.put(art.avg, ListBuffer((dc.dcno, dc.getStockOrdQty/dc.moq)))
          } else 
            {
            log.info("session map insert " + art.avg +  "article stock " + dc.getStockOrdQty  )
            result.put(art.avg, ListBuffer((dc.dcno, dc.getStockOrdQty)))
            }
        }
      })
    })
    result
  }//end of getStockOrdMap
  
  
  
  def prepareNavigationString( navigationArticles: ListBuffer[StockAssignArticleEntity]):String={
   
    
  val resultStr  =navigationArticles.map(
    
        ele=>ele.avg.artNo+":"+ele.avg.varNo+":"+ele.avg.gebNo+"&"+ele.dcEntities.map(_.dcno).mkString(":")
    ).mkString(",")
    
    resultStr
  }
    
 /* Exchange Article dialogue */
  val mainPage = this
  var modalform= new Form("modalform"){}
  var modal = new MSModalWindow("modalsearch")
  //var artSearch = new StockAssignmentExchangeArtSearchModel(modal.getContentId(), modal, mainPage,getSelFilterEntity)
  modal.setInitialWidth(850)
  modal.setInitialHeight(600)
  //modal.setContent(artSearch)
   
  modalform add modal
  mainPage.add(modalform)
  
  var osmodal = new MSModalWindow("modalos")
  mainPage.add(osmodal)
   
  /**
   * Show stock order screen.
   */
  def doShowStockOrder(target: AjaxRequestTarget) {
    log.debug(" stock order from STAS clicked  ")
    var filterEtity = getSelFilterEntity
    var pageParams: PageParameters = new PageParameters
    val hmStockOrdMap = getStockOrdMap    
    
    val session = getSession().asInstanceOf[RootSession]
    
    /* To set the selected DCs  */
   
    (filterEtity.selDC != null && filterEtity.selDC.trim.nonEmpty) match {
      case true => {
        pageParams.set("paramDcList", filterEtity.selDC.trim)
        pageParams.set("paramDC", filterEtity.selDC.trim)
      } 
      case _    => {        
        /* pageParams.set("paramDcList", dcDBList.mkString(","))
        pageParams.set("paramDC", dcDBList.mkString(",")) */        
        pageParams.set("paramDcList", hmStockOrdMap.values.toList.map(_.map(_._1)).flatten.distinct.sorted.mkString(","))
        pageParams.set("paramDC", hmStockOrdMap.values.toList.map(_.map(_._1)).flatten.distinct.sorted.mkString(","))
      }
    }//end of dc check.
    
    pageParams.set("paramPUAR", filterEtity.puar)
    
    val delDayDC = filterEtity.delDayDc match {
      case Some(x) => {
        /* QC_24151 fix, if it is history date take the current date as del day dc */
        if(isHistoryDate(x)) RootApp.dateFormat.format(getShiftedDay(new Date(), 0)) 
        else RootApp.dateFormat.format(x) 
      }
      case _  => getDCDelDate(filterEtity.deliveryDaySID)
    }    
    pageParams.set("paramDelDayFrom",  delDayDC)
    pageParams.set("paramDelDayUntil", delDayDC)
    
    pageParams.set("paramProjectId", filterEtity.projektID)
    pageParams.set("paramSupplierNr", "")
    pageParams.set("paramSupplierName", "")
    pageParams.set("paramAssortment", filterEtity.assrtName)

    pageParams.set("paramSgNr", "")
    
     hmStockOrdMap.nonEmpty match {
      case true => {
        session.capture.put("isFromSTASParamArtNr", hmStockOrdMap.keys.map(_.artNo) mkString(","))
      } 
      case _ => session.capture.put("isFromSTASParamArtNr", "")
    } 
    
    
    
    pageParams.set("paramArtDesc", "")
    pageParams.set("paramRemstkcriteria", "")
    pageParams.set("paramRemstkcriteria", "")

    pageParams.set("paramCheckAll", "")
    pageParams.set("paramMon", true)
    pageParams.set("paramTue", true)
    pageParams.set("paramWed", true)
    pageParams.set("paramThu", true)
    pageParams.set("paramFri", true)
    pageParams.set("paramSat", true)
    pageParams.set("paramSun", true)
    
    /* set country code  */
    pageParams.set("paramCountry", country)

    /* The Order day is set to current date */
    val paramOrderDay = dateFormat format new Date(System.currentTimeMillis())
    pageParams.set("paramOrderDay", paramOrderDay)    
    
    pageParams.set("isFromfilter", "true")
    session.capture.put("paramArtDCGapQtyMap", hmStockOrdMap)
    pageParams.set("paramIsFromSTAS", true)
    val stockSubsysLst=  stockAssignArtList._masterList.filter{ele => ele.stocOrdReq == true}
    val StcokSubsysNumbers=  stockSubsysLst.map { ele => ele.subSysNo}.mkString(",")
    session.capture.put("isFromSTASParamSubsysNr", StcokSubsysNumbers)
    
    /**
     * set the flag to return to stock assignment if required
     */
    session.hasUserNavigatedToStockOrderFromStockAssignment=true
    pageParams.set("hasUserNavigatedToStockOrderFromStockAssignment",true)
    pageParams.set("paramHistSaleInfo",false)
    /* Open the stock order screen */
    mainPage.setResponsePage(classOf[StockOrderScreen], pageParams)
    
    /* @tobedone
     * 1. Selected dc list has to be assigned.
     * 2. Assortment name has to be set
     * 3. Article list has to be sent
     * 4. Artilce gap qty has to be sent
     */
  }//end of doShowStockOrder
  
  
    def showVKPMScreen(target: AjaxRequestTarget) = {
    log.debug("VKPMScreen from STGScreen")
    
    
     var navigationArticles=stockAssignArtList._masterList.filter(ele=>ele.stocOrdReq)
      
      if(navigationArticles.filter(_.avg.equals(getSelectedArticle.avg)).size>0){
        
      }
      else{
        navigationArticles.+=(getSelectedArticle())
      }
    
    var totalDcList=navigationArticles.map(_.dcEntities.map(_.dcno)).flatten.distinct    
    
   val naviMap= prepareNavigationString(navigationArticles)

    var filterEtity = getSelFilterEntity
    var submitPageParams = new PageParameters()
    val selectedArticle = getSelectedArticle()
    submitPageParams.set("isSTASFilter", true)
    submitPageParams.set("isFromFilter", false)
    submitPageParams.set("paramPUAR", filterEtity.puar)
    submitPageParams.set("paramProName", filterEtity.assrtName)
    submitPageParams.set("pid", filterEtity.projektID)
    submitPageParams.set("pageNo",stockAssignArtList.artListDataView.getCurrentPage )
    if (totalDcList.size> 0) {
          val dcNr = totalDcList.mkString(",")
          submitPageParams.set("paramDC",dcNr)
        } else submitPageParams.set("paramDC", dcDBList.mkString(","))

        if (totalDcList.size> 0) {
          submitPageParams.set("paramDcList",totalDcList.mkString(","))
        } else submitPageParams.set("paramDcList", "")
        
        

    submitPageParams.set("paramstoreGroups", "")
    submitPageParams.set("paramstoreGroupId", 0)
    submitPageParams.set("paramartNos", if (navigationArticles.size == 0) "" else navigationArticles.map(_.artNo).distinct.mkString(","))
    // submitPageParams.set("paramartDesc", if (selectedArticle.desc== null) "" else selectedArticle.desc) 
     submitPageParams.set("paramVarNos", if (navigationArticles.size == 0) "" else navigationArticles.map(_.varNo).distinct.mkString(","))
      submitPageParams.set("paramGebiNos", if (navigationArticles.size == 0) "" else navigationArticles.map(_.bundleNo).distinct.mkString(","))
    /* Open the VKPMScreen screen */
      submitPageParams.set("paramNaviMap", if (naviMap == null) "" else naviMap)
    /* Open the VKPMScreen screen */
    setResponsePage(classOf[VKPMScreen], pageParameters.mergeWith(submitPageParams))

  }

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
    
  
  /**setting sales info and open stock info to store entites*/
  def setSalesOpenStockInfo(storeList: ListBuffer[StockAssignStoreEntity], selArtEnty: StockAssignArticleEntity) {
    var salesInfoMap = ListBuffer[StoreUFOInfoEntity]()
    storeList.foreach { stEntity =>
      {

        /**setting sales info to store entity*/
        val stSalesList = salesOpenStockList._1.filter(ele => ele.avg == selArtEnty.avg && ele.storeHierLfd == stEntity.hier_lfd)
        if (!stSalesList.isEmpty) {
          stEntity.standardSales = stSalesList.head.standardSales
          stEntity.promoSales = stSalesList.head.promoSales
          stEntity.storeStock_=(stSalesList.head.storeStock)
        }

        /**setting open stock info to store entity*/
        val stOpenOrdList = salesOpenStockList._2.filter(ele => ele.avg == selArtEnty.avg && ele.storeHierLfd == stEntity.hier_lfd)
        if (!stOpenOrdList.isEmpty) {
          stEntity.openOrdersToday_=(stOpenOrdList.filter(_.deliveryDate == DateUtil.today).foldLeft(0f)(_ + _.OrdQty))
          stEntity.openOrdersFuture_=(stOpenOrdList.filter(ele => DateUtil.isFutureDate(ele.deliveryDate)).foldLeft(0f)(_ + _.OrdQty))
        }
        
         storePromoSet.groupBy(_._1).get(selArtEnty.avg) match {
          case Some(x) =>
            storePromoList.clear(); x.foreach(ele => storePromoList += ele._2)
          case None    => //
        }

      }
    }
  }
  
  /**
   * Get Decimal function
   */
  def getOneDicimal(value: Float) = {
    import scala.math._
    round(value * 10000).toFloat / 10000
  } // end of getOneDicimal   
  
  
   
  /**
   * Exchange article search modal window
   */
  def openModalSearch(component: Component, target: AjaxRequestTarget) {
    target.focusComponent(component)
    /*
     * The Reason for:
     * 		target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  }

   def onAbortSearch = (target: AjaxRequestTarget) => {
    log.debug("...called onAbort")
    target.add(getPage())
    modal.close(target)
  } 
  
}//end of class.