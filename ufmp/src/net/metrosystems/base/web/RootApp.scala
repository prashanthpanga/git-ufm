package net.metrosystems.base.web

import org.apache.wicket.authorization.strategies.page.SimplePageAuthorizationStrategy
import org.apache.wicket.protocol.http.WebApplication
import org.apache.wicket.request.Request
import org.apache.wicket.request.Response
import org.apache.wicket.Session
import net.metrosystems.base.web.login.LoginPage
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.welcome.Welcome
import javax.naming.InitialContext
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import javax.naming.Context
import java.io.File
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.ufm.common.errorpage.RequestCycleHandler
import org.apache.wicket.settings.IExceptionSettings
import net.metrosystems.ufm.common.errorpage.AccessDeniedError
import org.apache.wicket.markup.html.pages.InternalErrorPage
import net.metrosystems.ufm.common.errorpage.PageExpiredError
import net.metrosystems.ufm.common.errorpage.ErrorPage404
import net.metrosystems.ufm.common.masterdata.ProxyMD
import java.text.SimpleDateFormat
import java.util.Locale
import org.apache.wicket.IConverterLocator
import org.apache.wicket.ConverterLocator
import net.metrosystems.base.web.converter.BigDecimalConverter
import net.metrosystems.base.web.converter.JBigDecimalConverter
import net.metrosystems.base.web.converter.JFloatConverter
import net.metrosystems.base.web.converter.FloatConverter
import net.metrosystems.base.web.converter.MSIntegerConverter
import scala.concurrent.duration.DurationInt
import akka.actor.ActorSystem
import akka.actor.Props
import net.metrosystems.ufm.storequantities.entity.EKVKPriceGuard
import net.metrosystems.ufm.orderimport.process.OIProcessGuard
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOFlatEntity
import org.apache.wicket.authroles.authentication.AuthenticatedWebApplication
import net.metrosystems.base.web.ufmlogin.UFMLoginPage
import org.apache.wicket.spring.injection.annot.SpringComponentInjector
import org.apache.wicket.application.IComponentInstantiationListener
import org.apache.wicket.request.resource.JavaScriptResourceReference
import net.metrosystems.base.web.session.UserPrefColSelEntity
import com.fasterxml.jackson.databind.ObjectMapper
import net.metrosystems.base.web.session.RootSessionGlue
import scala.collection.JavaConversions._
import net.metrosystems.ufm.autoexport.ExportActor
import net.metrosystems.ufm.storequantities.SellOutExportActor
import scala.concurrent.duration.Duration
import java.util.concurrent.TimeUnit
import scala.concurrent._
import org.apache.wicket.protocol.http.servlet.ServletWebRequest
import net.metrosystems.ufm.autoexport.StartAutoExp
import net.metrosystems.ufm.storequantities.StartSellOut
import akka.actor.Cancellable
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.vkpricemaintenance.VKPMResponseActor
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.sendmessage.actor.ReceiveMessageActor
import net.metrosystems.ufm.sendmessage.actor.StartMesgActor
import net.metrosystems.base.web.behavior.LoggingRequestCycleListener
import net.metrosystems.ufm.common.webservice.vto.VTOOrderFlatEnty
import net.metrosystems.ufm.common.webservice.OBU.OBUWishExportActor
import net.metrosystems.ufm.common.webservice.OBU.StartExpService
import net.metrosystems.ufm.common.webservice.OBU.StartSalesUpdateService
import net.metrosystems.ufm.common.webservice.OBU.StartFinalAllocationQtyUpdate

object RootApp {
  // Look up a data source
  lazy val datasource = {
    val ctx = new InitialContext();
    var ctxDS: javax.sql.DataSource = null
    try {
      //apache data source connection  
      val envContext = ctx.lookup("java:/comp/env").asInstanceOf[Context]
      ctxDS = envContext.lookup("jdbc/UCP_UFM").asInstanceOf[javax.sql.DataSource]
    } catch {
      //oc4j data source connection
      case _: Throwable => try {
        ctxDS = ctx.lookup("jboss/datasources/UFMOD_DS").asInstanceOf[javax.sql.DataSource]
      } catch {
        case e: Exception => println("Error Creating data source : ", e)
        case _: Throwable => println("Unkonwn Error on datasource creation")
      }
    }
    ctxDS
  }
  val system = ActorSystem("UFMPlus")
  //Used for Store Quantities Akka Actor Starting point
  val priceGuard = RootApp.system.actorOf(Props[EKVKPriceGuard], "PriceGuard")

  //Used for Store Order Quantities Import Akka Actor Starting point
  val oiGuard = RootApp.system.actorOf(Props[OIProcessGuard], "OrderImportGuard")

  /*
 *  PROCESS FOR AUTO EXPORT OF BBXD  
*/

  val glue = new RootAppGlue()

  def moqPercmap(assortments: List[AssortmentEntity]) = glue.getMOQPercentage(assortments)
 def sqsMap(assortments: List[AssortmentEntity]) = glue.getSQSMap(assortments)
  def moqPercmap4AutoExport = glue.getMOQPercentage4AutoExport()
  def sqsFutureDays = glue.getSQSFutureOrderDays()
  def dcHolidayFlagMap(dcNos:String)=glue.getDCHolidayMap(dcNos)
  //var cancellable: Cancellable = _ 
  // !!!!!!!!!Attention use only this format through out the application!!!!!!
  val dateFormat = new SimpleDateFormat("dd.MM.yyyy")
  // Using this date/time format for job control can
  val dateTimeFormat = new SimpleDateFormat("dd.MM.yyyy HH:mm")

  val isLocal = if (File.separator.equals("/")) false else true
  // read not multiple times
  // val glue = new RootAppGlue()
  val defaultLocale = Option(glue.defaultLocale).getOrElse("en_EN")
  val exceptionLang = Option(glue.exceptionLangList).getOrElse("")
  private val (locLanguage: String, locCountry: String) = Option(glue.defaultLocaleNumber).getOrElse(defaultLocale).replace("_", "").splitAt(2)
  val getDBLocale4Number = new Locale(locLanguage, locCountry)
  val proxyMD = new ProxyMD()
  //proxyMD.start()
  val context = WebApplication.get().getServletContext().getServletContextName()
  /* Jboss : commented out
  val iASFileDir = glue.iASFileDir
  val oraclePath = iASFileDir.substring(0, iASFileDir.lastIndexOf("/")) 
  
  val oracleLogPath = "/oracle/log/ias1013" */
  //Jboss-setting
  val jbossLogPath = RootAppConstants.JBOSS_LOGPATH_BASEDIR
  val jbossPath = RootAppConstants.JBOSS_PATH

  val maxConnections = 40
  /* Jboss : commented out
  {
    var default = ""
    val path = isLocal match {  
      case true => scala.util.Properties.envOrElse("OC4J_HOME", "V:") + File.separator + "config" + File.separator
      case false => oraclePath + File.separator + context + File.separator + RootAppConstants.IAS_CONFIG + File.separator
    }
    log.info("Data Source Path : " + path)
    try {
      val dataSourcefile = new File(path, "data-sources.xml")
      (scala.xml.XML.loadFile(dataSourcefile) \\ "connection-pool").foreach(cp => {
        if ((cp \ "@name").text == RootAppConstants.DS_CP_NAME) default = (cp \ "@max-connections").text
      })
    } catch {
      case e: Exception => { default = RootAppConstants.MAX_CONNECTIONS.toString() }
    }
    default
  }
  log.info("Max Connections : " + maxConnections) */
  var pVersion = ""
  log.info("Context : " + context)
  val Array(country, sl, version) = if (context.contains("/")) context.split("/").tail else Array("de", "mcc", "v1")
  log.info("Container Path : " + WebApplication.get().getServletContext().getRealPath("."))
  val dbName = glue.dbName
  log.info("DB Info => " + dbName)
  //val bbxdLeadTime = glue.bbxdLeadTime
  val isSunLeadTimeCorr = if (glue.sunLeadTimeCorr.trim().equalsIgnoreCase("1")) true else false
  val vl_id = glue.vlID
  val vl_HierLfd = glue.vlHierLfd
  val vl = glue.vl
  val zeroOrders = glue.zeroOrders
  val isProcureCode = glue.isProcureCode
  val isBlockArtReq = (glue.getBlockArticle == "J")
  // This is used in Store Order Transfer.
  val timeZone = glue.timeZone
  val articleOnline = glue.considerArticleOnline
  val isCBExportAllow = glue.isCBExportAllow
  val maxProjectSize = glue.maxProjectSize
  val tempDir = glue.tempDir
  val isTestMailAdd = glue.isTestMailAdd
  val isTestFaxNum = glue.isTestFaxNum
  val isFaxDomain = glue.isFaxDomain
  val isTestFaxUser = glue.isTestFaxUser
  val autoExpStasFromMailID = glue.isAutoExportStasFromMail
  val isMailSmtpHost = glue.isMailSmtpHost
  val isMailConsiderSmtpHost=glue.isMailConsiderSmtpHost
  val isMailSmtpPort=glue.isMailSmtpPort
  val isMailSmtpUserID=glue.isMailSmtpUserID
  val isMailSmtpPassword=glue.isMailSmtpPassword
  val isMailSmtpAuthPwdEncryptKey=glue.isMailSmtpAuthPwdEncryptKey
  val isMailSmtpAuthPwdEncryptIV=glue.isMailSmtpAuthPwdEncryptIV
  val isEdiAllow = glue.isEdiAllow
  val isDIST_GLN_STEERING = glue.IsDIST_GLN_STEERING
  val isDIST_GLN_DEFAULT = glue.IsDIST_GLN_DEFAULT
  val isEdiDsdAllow = glue.isEdiDsdAllow
  val companyAdrSl = glue.companyAdrSl
  val prmExpOMBBXD = glue.prmExpOMBBXD
  val prmExpOMSO = glue.prmExpOMSO
  val prmExpOMSD = glue.prmExpOMSD
  val hierLfdVon = glue.hierLfdVon
  val localTmpDir = glue.localTmpDir
  val ftpSerEdiDir = glue.ftpSerEdiDir
  val ftpSerEdiRootDir = glue.ftpSerEdiRootDir
  val ediSendSecure = glue.ediSendSecure
  val ftpUser = glue.ftpUser
  val ftpSerEdiUrl = glue.ftpSerEdiUrl
  val ftpPwdEdi = glue.ftpPwdEdi
  val ilnStore = glue.ilnStore
  val ftpSerSecurePath = glue.ftpSerSecurePath
  val baseOrdNum = glue.baseOrdNum
  val isOMDelDayAtMDLSAllow = glue.isOMDelDayAtMDLSAllow
  val printArtDescInLocalAndEng = glue.printArtDescInLocalAndEng
  val isSASynchronizedMode = glue.isSASynchronizedMode
  val eaninfo = glue.Buyingeans
  val hideDsdPrice = glue.isHideDsdPrice
  val isSupressPrice = glue.supressPrice
  val considerZeroGapBBD = glue.isconsiderZeroGapBBD
  val considerMovieIdam = glue.isMovieIdam
  val isSTASTypeCheck = glue.isSTASType
  def bbxdLeadTime = glue.bbxdLeadTime
  def isSaturdayDeliveryDay = glue.isSaturdayDeliveryDay
  def isSundayDeliveryDay = glue.isSundayDeliveryDay
  def considerOnlyGRE(puar: Int) = (glue.onlyGREStock(puar) == "1")
  def getArtExchangeSearchTyp(puar: Int) = glue.getArtikelExchangeSearchTyp(puar)
  def considerMDLSPrice(puar: Int) = (glue.isMDLSPrice(puar) == "1")
  def updateUfmPrice(puar: Int) = (glue.isupdateUfmPrice(puar))
  def sqsBoxCap(puar: Int) = (glue.issqsBoxCap(puar))
  def sortFullTextCheck(puar: Int) = (glue.issortFullTextCheck(puar))
  def getDistStList(puar: Int) = glue.getDistributedStoreList(puar)
  def shrinkageStocCheck(puar: Int) = (glue.isshrinkageStocCheck(puar))
  def shrinkagePriceCheck(puar: Int) = (glue.isshrinkagePriceCheck(puar))
  def getShrinkage(artNr:Int,varNr:Int,gebiNr:Int,puar:Int,hierLfd:Int) = (glue.getShrinkagevalues(artNr,varNr,gebiNr,puar,hierLfd))
  def getMonthlysalesHistory(artNr:Int,varNr:Int,gebiNr:Int,puar:Int,hierLfd:Int) = (glue.getMonthlysalesHistoryvalues(artNr,varNr,gebiNr,puar,hierLfd))
  def getDatesMonthlysalesHistory = (glue.getDatesMonthlysalesHistoryvalues())
  def MultiSupplierData(puar: Int , projectId:Int ) = (glue.MultiSupplierDataStoc(puar , projectId))
  def considerDistributionKey(puar: Int) = (glue.isDistributionKey(puar) == "1")
  val userAssortmentsFileupload = glue.getUserAssortmentmentsFileupload()
  val holidayList = glue.getHolidaysList()
  def nrOfMovieActors = glue.movieActors.toInt
  // parameters related to VTO
  val ftpSerVtoUrl = glue.ftpSerVtoUrl
  val ftpVtoUser = glue.ftpVtoUser
  val ftpSerVtoDir = glue.ftpSerVtoDir
  val ftpSerVtoRootDir = glue.ftpSerVtoRootDir
  val vtoSendSecure = glue.vtoSendSecure
  val environment = if (glue.dbName.size > 0) glue.dbName.last.toString else "D"
  val timerStatus = glue.timerStatus
  val appServerTimeZone = glue.appServerTimeZone
  val expBoxes = glue.expBoxes
  val databaseTimeZone = glue.databaseTimeZone
  val specialText = glue.getSpecialText
  val specialTextEng = glue.getSpecialTextEng
  val countryBasedOnDB = glue.countryBasedOnDB
  val considerMRP = (glue.considerMRP == "J")
  val isEDINewStructureReq = (glue.isEDINewStructureReq == "J")
  val userRole = glue.User_Role
  val obu_WS_WISH_EXP = glue.obu_WS_WISH_EXP
  //comsorder for sorting merchandise group number
  def comsOrderBy = glue.comsOrderBy.toInt
  val isUFOAttributesReq = (glue.considerUFOAttributes == "J")
  def autoExportSTASHandleParam = glue.autoExportSTASHandleParam.toInt
  val getEnv4VKPM = environment match {
    case "I" => "PP" + (if(country.equalsIgnoreCase("cz") || country.equalsIgnoreCase("sk") ){2} else if (version.size > 1) version.drop(1) else 1)
    case "P" => "PROD"
    case "Q" => "IT" + (if (version.size > 1) version.drop(1) else 1)
    case "D" => "EW" + (if (version.size > 1) version.drop(1) else 1)
    case _   => ""
  }
   def getOBUServiceUrl(obuEXP: String , serviceName:String): String = {
    var ObuServiceUrl = ""
    if (!obuEXP.equalsIgnoreCase("N")) {
      val countryMCC = obuEXP.split("_")
      val Country = countryMCC(0).toLowerCase()
      val MCC = countryMCC(1).toLowerCase()
      ObuServiceUrl = environment match {
         case "D" => { RootAppConstants.OBCUrl_DEV + "es/mcc"+ "/v1/obu/obuservice/"+serviceName }
        case "Q" => { RootAppConstants.OBCUrl_QA + Country + "/" + MCC + "/v1/obu/obuservice/"+serviceName}
        case "I" => { RootAppConstants.OBCUrl_PP + Country + "/" + MCC + "/v1/obu/obuservice/"+serviceName}
        case "P" => { RootAppConstants.OBCUrl_P + Country + "/" + MCC + "/v1/obu/obuservice/"+serviceName }
        case _   => { RootAppConstants.OBCUrl_PP + Country + "/" + MCC + "/v1/obu/obuservice/" + serviceName }
       
      }
    }
    ObuServiceUrl
  }
  
  val getIdamUrl = environment match{
    case "I" => (RootAppConstants.IDAM_Endpoint_PP,RootAppConstants.IDAM_AUTH_PP)
    case "P" => (RootAppConstants.IDAM_Endpoint_P,RootAppConstants.IDAM_AUTH_P)
    case _   => (RootAppConstants.IDAM_Endpoint_PP,RootAppConstants.IDAM_AUTH_PP)
  }
  
  val getIdamMovieUrl = environment match{
    case "I" => (RootAppConstants.IDAM_Endpoint_Movie_PP,RootAppConstants.IDAM_AUTH_Movie_PP)
    case "P" => (RootAppConstants.IDAM_Endpoint_Movie_P,RootAppConstants.IDAM_AUTH_Movie_P)
    case _   => (RootAppConstants.IDAM_Endpoint_Movie_PP,RootAppConstants.IDAM_AUTH_Movie_PP)
  }

  val PRICE_REQUEST_CLIPBOARD = glue.PRICE_REQUEST_CLIPBOARD
  val PRICE_RESPONSE_CLIPBOARD = glue.PRICE_RESPONSE_CLIPBOARD
  var isAutoExpStarted = false
  val tradingOfficeType = glue.TradingOfficeTypeParam
  val ediQtyInPiece = glue.ediQtyInPiece
  def considerNewEDI = glue.considerEDISuppNew == "J"
  val priceDevPercBuyers = glue.priceDevPercBuyers
  val priceDevPercDSD = glue.priceDevPercDSD
  val movieURL = glue.movieURL
  val movieNewURL = glue.movieNewURL
  val considerSalesPricewebserviceReq = glue.considerPriceRequestClipBoard == "J"
  def considerMovieService = glue.considerMovieReq == "J"
  def considerMadoSales = glue.considerMadoSalesReq == "J"
  def considerMadoStatusFlag=glue.considerMadoStatusFlagReq == 1
  val prefEDILang = glue.prefEDILang
  val bubpCheck=glue.bubpCheck == "J"
  val isMultiplePDF= glue.isMultilplePDF == "J"
  val Type4DisplayCvalue=glue.Type4DisplayCvalue == "OFF" 
  val displayCValue=glue.Type4DisplayCvalue
  val isMultipleDaysNR = glue.multipleDaysNR == "J"
  def getStoreTourList(puar: Int) = glue.getStoreTourList(puar)
  def getSplitAndexcludeToursList(puar:Int)= glue.getSplitAndexcludeToursList(puar)
  /**Update the project status ,its one time activity in a single day*/
  glue.getUpdateProjectStatus()

  /**
   * Response clip board URL construction
   *  Sample URL: https://clipboards.service-phalanx.metrosystems.net/odin_mmsResponse_UfmChangeSalesPrice_FR_MCC_PP1
   */

  val getResponseURL = PRICE_RESPONSE_CLIPBOARD + "_" + country.toUpperCase() + "_" + "MCC" + "_" + getEnv4VKPM.toUpperCase()

  log.info("movie url: " + movieURL + "getResponseURL------>" + getResponseURL + "geRequestUrl-->" + PRICE_REQUEST_CLIPBOARD)

  //call get user message count for initial count of messages
  val messageCount = glue.getNotificationMesgCount
  var notificationMesgStCountMap = messageCount._1
  var notificationMesgPuarCountMap = messageCount._2

  val scheduler = RootApp.system.scheduler
  val startdelayMillis = glue.startdelayMillis // 10 sec
  val intervalDurationMillis = glue.intervalDurationTime // 5 mins
  var isAutoExpStartedInContainer = false
  val intervalDurationForPrice = 30000
  val intervalDurationForMessages = 120000// 2 mins
  lazy val isMovieEnable = RootApp.considerMovieService
  lazy val isMadoEnable = RootApp.considerMadoSales
  lazy val isMadoStatusFlag=RootApp.considerMadoStatusFlag

  val exportActor = RootApp.system.actorOf(Props[ExportActor])
  val notificationMesgActor = RootApp.system.actorOf(Props[ReceiveMessageActor])
  val OBCWishExpActor = RootApp.system.actorOf(Props[OBUWishExportActor])
  val sellOutExportActor = RootApp.system.actorOf(Props[SellOutExportActor])
  //var cancellable: Cancellable = _

  try {
    implicit val ec = RootApp.system.dispatcher
    if (considerSalesPricewebserviceReq == true) {
      val priceExportActor = RootApp.system.actorOf(Props[VKPMResponseActor])
    scheduler.schedule(Duration.create(scala.util.Random.nextInt(900), TimeUnit.SECONDS), Duration.create(intervalDurationForPrice, TimeUnit.MILLISECONDS), priceExportActor, StartAutoExp())
    }
    // scheduler to to call the auto export functionality in the given interval
    scheduler.schedule(Duration.create(scala.util.Random.nextInt(1200), TimeUnit.SECONDS), Duration.create(intervalDurationMillis, TimeUnit.MILLISECONDS), exportActor, StartAutoExp())
    // scheduler to to update the selloutsales with markdown stock in zb_t_markt_Sales the in the given interval
    if(isMovieEnable && isMadoEnable && isMadoStatusFlag){
    scheduler.scheduleOnce(Duration.create(scala.util.Random.nextInt(900), TimeUnit.SECONDS), sellOutExportActor, StartSellOut())
    }
    // scheduler to pull the notification messages from DB in the given interval
   scheduler.schedule(Duration.create(60, TimeUnit.SECONDS), Duration.create(intervalDurationForMessages, TimeUnit.MILLISECONDS), notificationMesgActor, StartMesgActor())
  /*OBU wish export service*/
   scheduler.schedule(Duration.create(60, TimeUnit.SECONDS), Duration.create(intervalDurationMillis, TimeUnit.MILLISECONDS), OBCWishExpActor, StartExpService) 
   scheduler.scheduleOnce(Duration.create(5, TimeUnit.MINUTES), OBCWishExpActor, StartSalesUpdateService)
   //scheduler.schedule(Duration.create(15, TimeUnit.MINUTES), Duration.create(intervalDurationMillis, TimeUnit.MILLISECONDS), OBCWishExpActor, StartFinalAllocationQtyUpdate) 
   val RandomValue =  scala.util.Random.nextInt(30)
   log.info("RandomValueForOBU----------------------------------------->0 "  + RandomValue)
   scheduler.schedule(Duration.create(RandomValue, TimeUnit.MINUTES), Duration.create(intervalDurationMillis, TimeUnit.MILLISECONDS), OBCWishExpActor, StartFinalAllocationQtyUpdate)
  } catch {
    case e: Exception => log.error("Auto export job sheduler is failed")

  }

 

  def canHoldMDLSExp = glue.canHoldMDLSExp
  //def isNewSA = glue.isNewSA
  private val delOrdList = ListBuffer[OMSOFlatEntity]()
  private val delOrdList4WS =  ListBuffer[VTOOrderFlatEnty]()

  def fillDeleteOrdList(ordEnty: OMSOFlatEntity) = delOrdList.+=(ordEnty)
  
  def fillDeleteOrdList4WS(ordEnty: VTOOrderFlatEnty) = delOrdList4WS.+=(ordEnty) 

  def getDeleteOrdList() = delOrdList

  def clearDelOrdList() = delOrdList.clear()

  /* :Enhance store quantity screen by UFO attributes*/
  /** to store the admin preferrred rows in map*/
  val adminPrefRowSelMap = new java.util.HashMap[String, java.util.HashMap[String, Boolean]]()

  // To load  the  admin preferences  from DB to adminPrefRowSelMap 
  setAdminPref()
  /** To save the  admin preferences  in  DB  */
  def setAdminPreferencesInDB(user: String) {
    try {
      if (user != null && user.size > 1 && adminPrefRowSelMap.size > 0) {

        val userObj = new UserPrefColSelEntity(); userObj.setUserName(user); userObj.setUserPrefColSelMap(adminPrefRowSelMap)
        val jsonString = new ObjectMapper().writeValueAsString(userObj)
        new RootSessionGlue().setUserPreferencesInDB(user, jsonString)
      }
    } catch {
      case e: Throwable => {
        log.error("setAdminPreferencesInDB in root session failed for the parms[ user ID:" + user + "]", e)
      }
    }

  }
  /**To get admin preferences  from DB and  set to adminPrefRowSelMap  */
  def setAdminPref() {
    val user = new RootSessionGlue().getUserPreferences(RootAppConstants.UFMADMIN)
    if (user._1 != null && user._1.userName == RootAppConstants.UFMADMIN) {
      adminPrefRowSelMap.clear()
      adminPrefRowSelMap.++=(mapAsScalaMap(user._1.userPrefColSelMap))
    }
  }

  /** To capture and set user preferences in map (for the respective user selected panel )*/
  def captureAndSetAdminPreferenceinMap(wicketId: String, s: Boolean, panel: String) = {
    if (adminPrefRowSelMap.containsKey(panel)) {
      adminPrefRowSelMap.get(panel).put(wicketId, s)
    } else adminPrefRowSelMap.put(panel, { val obj = new java.util.HashMap[String, Boolean](); obj.put(wicketId, s); obj })
  }

  log.debug("BBXD Lead Time Absolute Value: " + bbxdLeadTime)
}

class RootApp extends AuthenticatedWebApplication {

  //def getHomePage = classOf[net.metrosystems.base.web.welcome.Welcome]
  def getHomePage = classOf[net.metrosystems.base.web.ufmlogin.UFMLoginPage]

  /**
   * add new converters here - see the converter to check how special Settings can be applied individually
   */
  override def newConverterLocator(): IConverterLocator = {
    val locator = super.newConverterLocator().asInstanceOf[ConverterLocator];
    locator.set(classOf[BigDecimal], new BigDecimalConverter(2));
    locator.set(classOf[java.math.BigDecimal], new JBigDecimalConverter(2));
    locator.set(classOf[Float], new FloatConverter(2));
    locator.set(classOf[java.lang.Float], new JFloatConverter(2));
    locator.set(classOf[java.lang.Integer], new MSIntegerConverter());
    locator;
  }

  override def newSession(request: Request, response: Response): Session = {
    new RootSession(request)
  }

  // 
  override def init() = {
    val jsSettings = getJavaScriptLibrarySettings()
    val tst = new JavaScriptResourceReference(classOf[RootApp], "jquery-1.7.2.min.js")

    jsSettings.setJQueryReference(tst)
    println("java.home: " + System.getProperty("java.home"))
    
    getRequestCycleListeners().add(new LoggingRequestCycleListener())

    /* --------Error Page Code block started-------------------------           
    getApplicationSettings().setPageExpiredErrorPage(classOf[PageExpiredError]);
    getApplicationSettings().setAccessDeniedPage(classOf[AccessDeniedError]);
    getApplicationSettings().setInternalErrorPage(classOf[InternalErrorPage]);
    
    /* show internal error page rather than default developer page */
    getExceptionSettings().setUnexpectedExceptionDisplay(IExceptionSettings.SHOW_INTERNAL_ERROR_PAGE);
    
    mount(new MountedMapper("error404", classOf[ErrorPage404]))*/
    //The session time out is set as 30 min
    import org.apache.wicket.util.time.Duration
    getRequestCycleSettings().setTimeout(Duration.minutes(30))
    /* To handle runtime exceptions */
    getRequestCycleListeners().add(new RequestCycleHandler())
    /*-----------Error Page Code block ended----------------------*/

    println("java.version: " + System.getProperty("java.version"))
    println("java.vm.version: " + System.getProperty("java.vm.version"))
    RootApp.datasource
    var props = new java.util.Properties()
    props.load(getClass().getResourceAsStream("/conf/version.properties"))
    System.setProperty("project.version", props.getProperty("project.version"))
    RootApp.pVersion = props.getProperty("project.version")
    log.info("Build Version " + props.getProperty("project.version"))
    log.info("Created Date : " + props.getProperty("created.date"))
    /*getSecuritySettings().setAuthorizationStrategy(
      new SimplePageAuthorizationStrategy(classOf[RootWebpage], classOf[LoginPage]) {
        def isAuthorized(): Boolean = {
          //              val res = if (Session.get.asInstanceOf[WSession].user == null) false else true
          //              res
          true
        }
      });*/

    /**
     * MBO - with Wicket 1.5 thaat WiQueryListener is not needed anymore
     */

    super.init()
    val injector: IComponentInstantiationListener = new SpringComponentInjector(this)

    getComponentInstantiationListeners() add injector
    setPageManagerProvider(new NoSerializationPageManagerProvider(this));
  }

  override def getWebSessionClass() = classOf[RootSession]

  override def getSignInPageClass() = classOf[UFMLoginPage]

}