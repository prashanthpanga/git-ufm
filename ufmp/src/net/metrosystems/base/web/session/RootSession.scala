
package net.metrosystems.base.web.session

import java.util.Date
import java.util.Locale
import scala.annotation.serializable
import scala.beans.BeanProperty
import scala.collection.JavaConversions._
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import scala.concurrent._
import scala.concurrent.duration._
import org.apache.wicket.authroles.authentication.AuthenticatedWebSession
import org.apache.wicket.authroles.authorization.strategies.role.Roles
import org.apache.wicket.protocol.http.servlet.ServletWebRequest
import org.apache.wicket.request.Request
import org.apache.wicket.request.cycle.RequestCycle
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.slf4j.MDC
import com.fasterxml.jackson.databind.ObjectMapper
import akka.actor.ActorSystem
import akka.actor.Props
import akka.actor.Scheduler
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.ufmlogin.entity.LogonEntity
import net.metrosystems.base.web.ufmlogin.entity.UFMLoginGlue
import net.metrosystems.base.web.ufmlogin.entity.UFMUserEntity
import net.metrosystems.base.web.ufmlogin.entity.UFMUserEntity
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.common.reports.ReportMsg
import net.metrosystems.ufm.common.reports.ReportProxy
import net.metrosystems.ufm.common.reports.TimerActor
import net.metrosystems.ufm.common.user.UserEntity
import net.metrosystems.ufm.common.user.UserRole
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.storequantities.entity.StoreQtySelectedFilterEntity
import com.google.gson.Gson
import net.metrosystems.ufm.userroleaccess.UserRoleAccessUtil._

import net.metrosystems.ufm.userroleaccess.entity.UserRoleAccessEntity
import net.metrosystems.ufm.userroleaccess.entity.PuarHeadEntity
import net.metrosystems.ufm.stockorder.entity.StkOrdDCDeldayHolidayEntity
import java.util.ArrayList
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
/**
 * @M. Bosten
 * The WSessionGlue is handling all SQL for this class
 */
object RootSession {
  //val dbDateFormat = "dd-MMM-yyyy"
  //!!!!!moved to RootApp
  //val dbDateFormat = "dd.MM.yyyy"
  def getRequest = RequestCycle.get().getRequest()

  //val rspx = ReportProxy()
  
}

/*
 * ***********************************************************************************************
 * Always use RequestCycle.get().getRequest() to obtain the request do not use the request parameter
 * object directly if used the session can not be serialized due to this we will get in proper 
 * application and we can not run the application in multiple windows/tabs.
 * Below are the observations if request parameter object is used
 * 1) working fine if you use in variable initialization 
 * 2) not working if you use inside of method and use methods like toString, but toInteger
 *    working fine 
 * ***********************************************************************************************
 */
@serializable
class RootSession(request: Request) extends AuthenticatedWebSession(request) {
  val glue = new RootSessionGlue()

  val sel_puar = "SEL_PUAR" //order schema selected PUAR
  //val osd_sel_puar  = "OSD_PUAR"      //order schema details selected PUAR
  val sel_assort = "SEL_ASSORTMENT"
  val os_sel_group = "OS_SEL_GROUP" //order schema selected OSGroup
  val os_sel_grp_def = "OS_SEL_GRP_DEF"
  val osd_sel_group = "OSD_SEL_GROUP" //order schema details selected OSGroup
  val osd_sel_grp_def = "OSD_SEL_GRP_DEF"
  val pm_artNrs = "AA_SEL_ART"
  val os_sel_puar = "OS_PUAR" //order schema selected PUAR
  val osd_sel_puar = "OSD_PUAR" //order schema details selected PUAR        
  val sel_assortment = "SEL_ASSORTMENT_OVERVIEW" //for assortment screen 
  val user_pwd = "USER_PASSWORD"// for logged in user password
  val sel_om_filter="SEL_OM_FILTER" //Om filter selection 

  val capture = HashMap[String, Any]()
  val userPrefColSelMap= new java.util.HashMap[String, java.util.HashMap[String, Boolean]]()//Colsel map 
  val userPrefRowSelMap= new java.util.HashMap[String, String]()//Rowsel map
  var userPrefFilterEntity:UserPrefFilterEntity = null
  var userAccessSelEntity:UserAccessSelEntity=null
 // val userAccessSelMap= new java.util.HashMap[String, java.util.HashMap[String, Boolean]]()//Colsel map 
  var userAccessSelMap= new java.util.HashMap[String, java.util.HashMap[String, java.util.List[String]]]()
  //var userAccessMenuList=new java.util.HashMap[String, java.util.HashMap[String, java.util.List[Int]]]()
  var userjsonMap=new java.util.HashMap[String,String]()

  var objfrom= new StockOrderDCDeldayGsonEntity()
  def getDbDate(uDateString: String) = {
    dateFormat.parse(uDateString)
  }
  /* As requested by customer via QC 11068 the date format should be DD.MM.YYYY
   * always in every instance. 
   * QC => "In each screens independently from a country the date format should be  DD.MM.JJJJ"
   * The DateFormat and SimpleDateFormat are returning different formats for the same Locale.
   * If we use DateFromat we get exception unable to parse character 'j' 
   * e.g.
   * getSession().dateFormat.parse(uDate.toString())
   */
  def dateFormat = {
    //DateFormat.getDateInstance(DateFormat.MEDIUM, getLocale()).asInstanceOf[SimpleDateFormat]
    //    new SimpleDateFormat(RootApp.dateFormat)
    RootApp.dateFormat
  }

  val appURL = {
    RootSession.getRequest.asInstanceOf[ServletWebRequest].getContainerRequest().getRequestURL().toString()
  }
  /*
   * This method returns the request parameter value(get or post) as StringValue object
   * Note: do not use the request parameter object to get request parameters instead
   * use RequestCycle.get().getRequest() and this is done in RootSession object class
   */
  
   val hostName = {
    RootSession.getRequest.asInstanceOf[ServletWebRequest].getContainerRequest().getServerName()
  }
   
  def getParameter(paramName: String) = {
    RootSession.getRequest.getRequestParameters().getParameterValue(paramName)
  }

 // val uID = getParameter("userid").toString("")
  //val logonEnty = LogonEntity("", "")
  
  /**
   * authenticates the user by considering the credentials given in ufm login screen
   */
  override def authenticate(usrName: String, pwd: String): Boolean = {
    //clearing logon attributes from session if any
    if (isSignedIn()) {
      signOut()
      invalidate()
      log.debug("automatic logout executed")
    }
    val ufmUsrEnty = RootSession.getRequest.asInstanceOf[ServletWebRequest].getContainerRequest().getAttribute("ufmUserEnty").asInstanceOf[UFMUserEntity]
    (ufmUsrEnty != null) match {
      case true => {
        //User is available,set request attribute to create a new session
        RootSession.getRequest.asInstanceOf[ServletWebRequest].getContainerRequest().setAttribute("userId", ufmUsrEnty.userId)
        log.info(s"${RootAppConstants.TRANS_BEGIN} User " + ufmUsrEnty.userId + " authenticated!")
        (ufmUsrEnty.roles != null) match {
          case true => {
            ufmUsrEnty.roles.foreach(role => log.info("Assigned Role:" + role))
            /*UFMUserVO currentUser = (UFMUserVO) UserSessionBean.getCurrent().getCurrentUser()*/
            //getLoginGlue.unlockPreOrdForUser(con, ufmUsrEnty)
            //logonEnty.pwdHasToChange_=(false)
            (ufmUsrEnty.logonRslt != null && !ufmUsrEnty.logonRslt.trim().equals("")) match {
              case true => {
                ufmUsrEnty.logonRslt match {
                  case RootAppConstants.LOGON_STATUS_EXPIRED | RootAppConstants.LOGON_STATUS_NEW => {
                    //logonEnty.pwdHasToChange_=(true)
                    RootSession.getRequest.asInstanceOf[ServletWebRequest].getContainerRequest().setAttribute("chngPwd", true)
                    true
                  }
                  case RootAppConstants.LOGON_STATUS_WRONGPWD | RootAppConstants.LOGON_STATUS_LOCKED | RootAppConstants.LOGON_STATUS_UNKNOWN => {
                    false
                  }
                  case _ => log.info("Logon_status_ok"); true
                }
              }
              case false => {
                //logonEnty.logonPwd_=("")
                false
              }
            }
          }
          case false => {
            //feedbackMsgs.+=("error_no_roles_assigned")
            //logonEnty.logonName_=("")
            //logonEnty.logonPwd_=("")
            false
          }
        }
      }
      case false => {
        setLogonError
        false
      }
    }
  }

  //it is set to req attribute if present else takes request parameter from url
  val uID = (RootSession.getRequest.asInstanceOf[ServletWebRequest].getContainerRequest().getAttribute("userId") != null) match {
    case true => RootSession.getRequest.asInstanceOf[ServletWebRequest].getContainerRequest().getAttribute("userId").toString()
    case false => getParameter("userid").toString("")
  }

  def userId(): String = {
    if (uID == null || uID.equals(""))
      log.debug("User not yet logged in")
      //throw new Exception("un-authorised access. User not found")
    uID
  }

  // Set the MDC for UFMLogger to get the user in the log file
  // Calling Session.get always tries to create new session in
  // UFMLogger class. So user in MDC is set here.

/*  val initMDC = {
    if (userId == null || userId == "")
      MDC.put("userid", "unknown")
    else
      MDC.put("userid", userId)
  }*/

  //  private var uEKSG = 0
  //  /**
  //   * MBo
  //   * call it with a negative value, that will initiate a request to DB for Users default EKSG
  //   */
  //  def eksg_=(i: Int) {
  //    uEKSG = if (i > 0) {
  //      i
  //    } else {
  //      //get Info from DB ...
  //      glue.getPreferredPuar(userId())
  //    }
  //  }
  //  def eksg() = uEKSG
  //reading of eksg should be initialized once
  val puar = getParameter("eksg")

  /**
   * To get the loggedin user entity, currently which contains the following info.
   *    id - user id (ex: UFMADMIN_DE_CB_EW_112)
   *    role - whether it is CB/DC/READ/ADMIN/CM/BKZ/SC/CMCB/BKZ2
   *    application id - ZB/C21/LM related to logged in user.
   *    function id
   */
  val userRoles: List[UserEntity] = glue.getLoggedInUser(userId())
  //the below to determine whether the logged in user is admin or not        
  val isAdminUser = userRoles.filter(ur => ur.funcID == UserRole.ADMIN).size > 0
	val isCmUser = userRoles.filter(ur => ur.funcID == UserRole.CM).size > 0
  val isStroreUser=userRoles.filter(ur => ur.funcID == UserRole.STORE||ur.funcID == UserRole.STORE2).size > 0
  //returns the assortments based on puar access rights
  val userAssortments = glue.getUserAssortmentments(userId(), userRoles)
  def whiteListPuars = glue.getAllWhiteListPuarsFrmDB()

  def userAssortmentsWthAllStatus = glue.getUserAssortmentmentsWthAllStatus(userId(), userRoles)

  //returns the stores based on users rights
  val userStores = glue.getUserStores(userId(), userRoles)

  //returns the stores and store names based on users rights
  val userStoresInfo = glue.getUserStoresInfo(userId(), userRoles)
  var hasUserNavigatedToStockOrderFromStockAssignment=false;
  var hasUserSentStockOrder=false;
  var hasUserExportedStockFromSupplierCommunication=false;
  var stockAssignmentSearchCriteria:PageParameters= _ ;

 /* To capture the selected stas filter criteria   
  var selStasInfo:Option[StockAssignParamEntity] = {
    (userAssortments.filter(_.assortType == RootAppConstants.STAS).nonEmpty) match {
      case true => {
        val assEntity = userAssortments.filter(_.assortType == RootAppConstants.STAS).head
        Some(StockAssignParamEntity(assEntity.puar, assEntity.projektID, assEntity.assrtName))
      }
      case fase => None
    }
  }*/

  //This method is used to return the PUAR list in the form EksgVo
  //This is used in TOA
  val getAllEksg = {
    glue.getUserPuars(userId(), userRoles)
  }

  //The below will get the allowed or preferred puar if not present it takes the first record of database
  val preferredPuars = glue.getPreferredPuars(userId())

  //Initialize the eksg selected in legacy passed as request parameter
  val userPuar: Int = {
    var usrEksg = 0
    if (puar.toString() == null || puar.toString() == "") {
      if (preferredPuars.size > 0) {
        usrEksg = preferredPuars.head.eksg
      } else {
        if (getAllEksg.size > 0) usrEksg = getAllEksg.head.eksg
      }
    } else usrEksg = puar.toInteger().intValue()
    usrEksg
  }

  /**
   * Gets the puar(with/without assortments) if allPuars param is true
   */
  def getEksg(puarWithoutAssrt:Boolean = false) = {
    puarWithoutAssrt match{
      case true => userPuar
      case false => {
        (userAssortments.filter(assrtEnty => assrtEnty.puar == userPuar).size > 0) match{
          case true => userPuar
          case false => {
            if (userAssortments != null && userAssortments.size > 0)
              userAssortments.head.puar
            else 
              0
  }
      }
    }
  }
  }

   //val userReports = ListBuffer[ReportDescription]()
  val reportProxy = new ReportProxy()
  val rptMsg = ReportMsg()

  /** Initial the scheduler */
  def initializeReportSchedule(): Unit = {
    val actSystem = ActorSystem("system")
    implicit val ec = actSystem.dispatcher
    val actorName = "reportActor" + userId    
    val timerActor = actSystem.actorOf(Props(new TimerActor(reportProxy)), name = actorName)
    actSystem.scheduler.schedule(0 seconds, 30 seconds, timerActor, rptMsg)
  }
  
  // Gives full user name displayed in application
  val userName = {
    
    if (!userId().equals("")) glue.getUserName(userId()) else ""
  }

  /*initialize locale passed as page parameter
  *if the locale is changed in new application then always super.getLocale() is returned.
  *if the locale is changed in old application then the value is taken from page parameters
  */

  val pageParamLocale = {
    val (language: String, country: String) = {
      getParameter("locale").toString(RootApp.defaultLocale).replace("_", "").splitAt(2)
    }
    setLocale(new Locale(language, country))
  }

  override def getLocale = {
    super.getLocale()
    //new Locale("en", "EN") 
  }

  override def setLocale(l: Locale) = {
    log.trace("Locale on setLocale: " + l)
    super.setLocale(l)
  }

  def setLogonError() {
    //feedbackMsgs.+=(getString("logon_error_long"))
    //logonEnty.logonName_=("")
    //logonEnty.logonPwd_=("")
  }
  /*
   *  On communication with DB use this locale
   *  READ form DB ONCE
   */

  //!!!!!!!!Moved to Root App
  //  private val getDBLocale4Number = new Locale(RootApp.glue.defaultLocaleNumber)
  //  def getLocale4Number: Locale = if (getLocale().toString == RootSession.dbDateFormat.toString()) {
  //    getDBLocale4Number
  //  } else {
  //    getLocale
  //  }
  
  /**
   * to get the roles for a user
   */
  override def getRoles() = {
    var userRole: Roles = new Roles()
    if (isSignedIn()) {
      // Fetching roles for the logged in user logic has to be placed here
      userRole.add(UserRole.ADMIN.toString)
    }
    userRole
  }
  
  //override def isSignedIn():Boolean = (userName != null && !userName.trim().equals(""))
  
  /*override def invalidate() {
    super.invalidate()
  }*/ 

  // to set user preferences(for respective user_id and  column selector and Saved Filters) 
  setUserPref() 

  
 /* To Load Default values to DB*/
 userAccessSelMap= loaddefaultDB()
 
  
  def loaddefaultDB(): java.util.HashMap[String, java.util.HashMap[String, java.util.List[String]]]={
    val userid="UFMADMIN"
    var returnDBvalue = new java.util.HashMap[String, java.util.HashMap[String, java.util.List[String]]]()
    try{
    returnDBvalue=glue.loadDefaultUserAccess(userid)
    }catch{
      case ex:Exception=>log.error("unable to load loaddefaultDB",ex)
    }
    returnDBvalue
  }
  def setUserPreferencesInDB {
    try{
    if (userId != null && userId.size > 1 && userPrefColSelMap.size > 0) {
      val userObj = new UserPrefColSelEntity(); userObj.setUserName(userId); userObj.setUserPrefColSelMap(userPrefColSelMap)
      val jsonString = new ObjectMapper().writeValueAsString(userObj)
      glue.setUserPreferencesInDB(userId, jsonString)
    }
    } catch {
      case e: Throwable => {
        log.error("setUserPreferencesInDB in root session failed for the parms[ user ID:" + userId + "]" , e)
      }
        }
  }
  
   def removeUserFilterPreferencesInDB() = {
    if (userPrefFilterEntity != null) {
      val gson = new Gson
      val jsonString = gson.toJson(userPrefFilterEntity)
      glue.setUserPreferencesInDB(userId, jsonString, isFromSavedFil = true)
    }

  }
 
  /*Set the user filter preferences in DB */
  def setUserFilterPreferencesInDB()= {
    try{
    if (userId != null && userId.size > 1 && userPrefFilterEntity != null) {
      val gson=new Gson
      val jsonString=gson.toJson(userPrefFilterEntity)
      glue.setUserPreferencesInDB(userId, jsonString,isFromSavedFil = true)
    }
    } catch {
      case e: Throwable => {
        log.error("setUserFilterPreferencesInDB in root session failed for the parms[ user ID:" + userId + "]" , e)
      }
    }
  } // End of setUserFilterPreferencesInDB
  
  /*Set the userAccess preferences in DB */
  def setUserAccessPreferencesInDB {
    try {
       val gson = new Gson
      val userAccessSelEntity = new UserAccessSelEntity()
      userAccessSelEntity.setUserAccessSelMap(userAccessSelMap)
      val jsonString = gson.toJson(userAccessSelEntity)
      glue.setUserAccessPreferencesInDB("UFMADMIN", jsonString)

    } catch {
      case e: Throwable => {
        log.error("setUserAccessPreferencesInDB in root session failed for the parms[ user ID: ", e)
      }
    }

  }// End of setUserAccessPreferencesInDB
  
 /*Set the user filter preferences and colsel preferences when user login */
  def setUserPref() {
    try {
      val userData = glue.getUserPreferences(userId)
      if (userData._1 != null && userData._1.userName == userId) {
        userPrefColSelMap.clear()
        userPrefColSelMap.++=(mapAsScalaMap(userData._1.userPrefColSelMap))
      }

      if (userData._2 != null && userData._2.userName == userId) {
        userPrefFilterEntity = userData._2
      }
    } catch {
      case e: Exception => log.error("setUserPref is failed")
    }
  }// End of setUserPref
  
  // To capture and set user preferences in map (for the respective user selected panel) 
  def captureAndSetUserPreferenceinMap(c: AjaxLink[String], s: Boolean, panel:Panel)={ 
     if (userPrefColSelMap.containsKey(panel.getClass.getSimpleName)) {
        userPrefColSelMap.get(panel.getClass.getSimpleName).put(c.getId, s)
      } else userPrefColSelMap.put(panel.getClass.getSimpleName, { val obj = new java.util.HashMap[String, Boolean](); obj.put(c.getId, s); obj })
  }
   
  // To capture and set user preferred columns (for the respective user selected panel  and different columns in that panel)
  def setUserPreferedColInPanel(c: AjaxLink[String],id:String, panel:Panel)={
     if(userPrefColSelMap.containsKey(panel.getClass.getSimpleName)) {
       if(userPrefColSelMap.get(panel.getClass.getSimpleName).containsKey(id))  c.setVisible(userPrefColSelMap.get(panel.getClass.getSimpleName).get(id))
     }
  }
   def getLoggedInUserID(): String = {
    var userID = ""
    try {
      userID = userId.trim()
      /* Some of the table column lengths are restricted to 12, so it will not 
       * allow the user id like UFMADMIN_PT_MCC_EW_121, it should be like UFMADMIN_PT */
      if (userID != null && userID.length() > 12) userID = userID.substring(0, 11)
    } catch {
      case e: Throwable => log.error("Unable to fetch logged in user:" ,e)
    } finally {
      log.debug("Logged in user:" + userID)
    } //end of try    

    userID
  } //end of getLoggedInUserID

  def getUserID(): String = {
    var userID = ""
    try {
      userID = userId.trim()
    } catch {
      case e: Throwable => log.error("Unable to fetch logged in user:", e)
    }
    userID
  }
 
  def setUserStockOrderDCDeldayHolidayEntity(stockList:List[StkOrdDCDeldayHolidayEntity])={
     var newArray = new ArrayList[StkOrdDCDeldayHolidayEntity] (stockList)
       val gson= new Gson
        objfrom.setList(newArray)
 log.info(objfrom.list.toString())
  val strst=gson.toJson(objfrom)
  log.info(strst)
  val vt=gson.fromJson(strst,classOf[StockOrderDCDeldayGsonEntity])
  log.info(vt.list.toString())    
  userjsonMap.put(getLoggedInUserID(),strst)   
}
  //To get user specific rows count for respective users  
  def getUserPreferedRowsInDB(panel: String) = {
    var userPreferedRowsInDB: Int = 0
    try {
      if (userId != null && userId.size > 1) {
        val userData = glue.getUserPreferences(userId)
        if (userData._3 != null && userData._3.userName == userId) {
          userPrefRowSelMap.clear()
          userPrefRowSelMap.++=(mapAsScalaMap(userData._3.userPrefRowSelMap))
        }
        if(userPrefRowSelMap.get(panel)!=null)
        userPreferedRowsInDB = userPrefRowSelMap.get(panel).toInt
      }
    } catch {
      case e: Throwable => {
        log.error("getUserPreferedRowsInDB in root session failed for the parms[ user ID:" + userId + "]", e)
      }
    }
    userPreferedRowsInDB
  }
     // To capture and set user preferences rows in map (for the respective user selected panel) 
  def captureAndSetUserPreferenceRowsinMap( panel:String,rowsCount:String)={
     if (userPrefRowSelMap.containsKey(panel)) {
       userPrefRowSelMap.remove(panel)
       userPrefRowSelMap.put(panel, rowsCount)
      } else userPrefRowSelMap.put(panel, rowsCount)
  }
  def setUserPrefRowOnDB {
    try {
      if (userId != null && userId.size > 1 && userPrefRowSelMap.size > 0) {
        val userObj = new UserPrefRowSelEntity(); userObj.setUserName(userId); userObj.setUserPrefRowSelMap(userPrefRowSelMap)
        val jsonString = new ObjectMapper().writeValueAsString(userObj)
        glue.setUserPreferencesRowsOnDB(userId, jsonString)
      }
    } catch {
      case e: Throwable => {
        log.error("setUserPreferencesInDB in root session failed for the parms[ user ID:" + userId + "]", e)
      }
    }
  }
  def convertToObjectStockOrderDCDeldayHolidayEntity()={
    
    
    import scala.collection.JavaConverters._
   
    var StkOrdDCDeldayHolidayList: List[StkOrdDCDeldayHolidayEntity]=null
      val gson= new Gson
    
      
    val list1=gson.fromJson(userjsonMap.get(getLoggedInUserID()),classOf[StockOrderDCDeldayGsonEntity])
   
    if(list1!=null)
    StkOrdDCDeldayHolidayList = list1.getList().asScala.toList
  
   
    
    StkOrdDCDeldayHolidayList
  }
}



 

//class of user Access
@serializable
class UserAccessSelEntity(){
  @BeanProperty var userAccessSelMap=new java.util.HashMap[String, java.util.HashMap[String, java.util.List[String]]]()
}
//class UserPref
    // to create user name and user preferred column selector 
 class UserPrefColSelEntity(){
    @BeanProperty var userName =""
    @BeanProperty var userPrefColSelMap= new java.util.HashMap[String, java.util.HashMap[String, Boolean]]()
   }
    // to create user name and user preferred column selector 
 class UserPrefRowSelEntity(){
    @BeanProperty var userName =""
    @BeanProperty var userPrefRowSelMap= new java.util.HashMap[String, String]()
   }
 // to create user name and user preferred filter preferences from different screens
 
@serializable
 class UserPrefFilterEntity(){
    @BeanProperty var userName =""
    @BeanProperty var sqFilterMap= new  java.util.HashMap[String, StoreQtySelectedFilterEntity]()
    @BeanProperty var omFilterMap = new java.util.HashMap[String, OMFilterEntity]()
   // @BeanProperty var dsdFilterMap= new  java.util.HashMap[String, DSDOrdSelFilterEntity]()
}

@serializable
class StockOrderDCDeldayGsonEntity{
     @BeanProperty  var list=new java.util.ArrayList[StkOrdDCDeldayHolidayEntity]()
    }