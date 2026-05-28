package net.metrosystems.ufm.project

import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.project.entity.ProjectSelFilterEntity
import net.metrosystems.ufm.project.entity.ProjectEntity
import java.util.Date
import scala.collection.mutable.HashMap
import org.apache.wicket.ajax.AjaxRequestTarget
import entity.ProjectEntity
import java.text.SimpleDateFormat
import java.sql.ResultSet
import java.sql.SQLException
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.generalparameter.entity.PurchaseAreaTabGlue
import java.sql.PreparedStatement
import net.metrosystems.base.web.RootAppConstants

@serializable
class ProjectValidation(parent: ProjectScreen) {

  /**
   * To check whether the given filter criteria is valid or not
   */
  def isValidFilterCriteria(fltrEnty: ProjectSelFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if(!fltrEnty._new && !fltrEnty.open && !fltrEnty.inWork && !fltrEnty.inPrep&& !fltrEnty.closed){
       sb = new StringBuffer(parent.getKeyVal("ReqAtLeastOneStatus"))
    }
      sb
  } //end of isValidFilterCriteria
  
  val puarGlue = new PurchaseAreaTabGlue("") 
  
  /**
   * To check whether the given  Adl filter criteria is valid or not
   */
  def isValidAdlFilterCriteria(fltrEnty: ProjectSelFilterEntity, entites: ListBuffer[ProjectEntity]) = {
    if (((!fltrEnty.proName.equals("")) && !parent.getprojectGlue.isExistingProjectName(entites))) {
      parent.showMsg(parent.getKeyVal("adlFilCriteriaNtValid"), "info")
    } else if ((fltrEnty.selDay != null && !parent.getprojectGlue.isExistingSelDate(entites))) parent.showMsg(parent.getKeyVal("adlFilCriteriaNtValid"), "info")
  }
  
  /**
   * To generate messages based on key - value pairs 
   */
  def generateMsg(mesgParams: ListBuffer[HashMap[String, String]], key: String, target: AjaxRequestTarget) {
    var count = 0
    key match {
      case "COMMON_EXPORT_KEY" => mesgParams.foreach(param => {
        if (count < 10) {
          if (param.keySet.contains("msg_Info")) parent.showInfoMsg(parent.getKeyValue("cb_failed", param), target)
          else parent.showInfoMsg(parent.getKeyValue("paramter_message", param), target); count += 1
        }
      })
      case _ => mesgParams.foreach(param => { if (count < 10) { parent.showInfoMsg(parent.getKeyValue(key, param), target); count += 1 } })
    }

  }

  /**
   * Get the status of Project
   * [NEW, OPE, IWO,CLO,IPE,NONE]
   */

  def getCurrentStatus(lbProjectList: ListBuffer[ProjectEntity]): (String, Date) = {
    var mode = "NONE"
    var until: Date = null
    if (!lbProjectList.isEmpty) {
      var status = lbProjectList.head.status
      until = lbProjectList.head.validUntil
      mode = status match {
        case NEW => "NEW"
        case OPEN => "OPE"
        case INWORK => "IWO"
        case CLOSED => "CLO"
        case IN_PREPARATION => "IPE"
        case _ => "NONE"
      }
    }
    (mode, until)
  } //end of getCurrentStatus

  /**
   * To know whether the logged in user capable of read and write operations or only read or no access
   * In no access case we should not give the menu item itself.
   */
  def getProjectUserRole: Int = {
    var lbUsrRoles: ListBuffer[Int] = new ListBuffer()
    var usrRole = UserRole.READ
    try {
      val optUsrEnty = parent.getSession().asInstanceOf[RootSession].userRoles
      optUsrEnty.foreach(ue => lbUsrRoles.append(ue.funcID))
      if (lbUsrRoles.contains(UserRole.ADMIN) || lbUsrRoles.contains(UserRole.SC) || lbUsrRoles.contains(UserRole.CM)) {
        usrRole = UserRole.FULLACCESS
      } else if (lbUsrRoles.contains(UserRole.READ)) {
        usrRole = UserRole.READ
      } else {
        usrRole = UserRole.NOACCESS
      }
    } catch {
      case e: Throwable => log.error("getProjectUserRole operation is failed:" ,e)
    } finally { log.info("getProjectUserRole status:" + usrRole) }

    usrRole
  } //end of getProjectUserRole

  /**
   * To check before save a project ADD/EDIT/Change Period operations
   */
  def checkBeforeSave(modalEnty: ProjectEntity, launch_mode: String, target: AjaxRequestTarget): Boolean = {
    var isSave = true
    val puarPortTimes = checkPuarLevelPortCotTime(modalEnty.puar)
    val puarPort1 = puarPortTimes._1
    val puarPort2 = puarPortTimes._2
    val puarCOT1 = puarPortTimes._3
    val puarCOT2 = puarPortTimes._4
    val port1 = if (modalEnty.portTime1 == null) puarPort1 else modalEnty.portTime1
    val port2 = if (modalEnty.portTime2 == null) puarPort2 else modalEnty.portTime2
    val COT1 = if (modalEnty.assorCOT1 == null) puarCOT1 else modalEnty.assorCOT1
    val COT2 = if (modalEnty.assorCOT2 == null) puarCOT2 else modalEnty.assorCOT2
    if (modalEnty.validUntil == null) {
      modalEnty.validUntil = DateUtil.getDate(DateUtil.MAX_DATE)
    }
    if(modalEnty.projectType==RootAppConstants.PRO_STAS){
      if((modalEnty.moqPercentage==0f)){
        modalEnty.moqPercentage=0f
        isSave =true
      }
      if((modalEnty.moqPercentage<0 )||(modalEnty.moqPercentage.toString().contains("[a-zA-Z]+"))){
        parent.showErrorMsg(parent.getKeyVal("moqRange"), target)
        isSave = false
      }
      
           if(((modalEnty.moqPercentage.toString().length()==1))){
              isSave = true
            }
            else if(modalEnty.moqPercentage.toString().length()==3 && !(modalEnty.moqPercentage.toString().contains('.'))){
            parent.showErrorMsg(parent.getKeyVal("moqRange"), target)
              isSave = false
            }
            else if(modalEnty.moqPercentage.toString().length()==4 && !(modalEnty.moqPercentage.toString().contains('.')) ){
             parent.showErrorMsg(parent.getKeyVal("moqRange"), target)
            isSave = false
            } 
           else if((modalEnty.moqPercentage.toString().indexOf('.'))==3||(modalEnty.moqPercentage.toString().length()>5)){
            parent.showErrorMsg(parent.getKeyVal("moqRange"), target)
              isSave = false
            }   
    }
      else
      {
      isSave=true
      }
     if((modalEnty.sqsBoxesAllowed<0 )||(modalEnty.sqsBoxesAllowed.toString().contains("[a-zA-Z]+"))){
        parent.showErrorMsg(parent.getKeyVal("sqsBoxesAllowedValid"), target)
        isSave = false
      }
     if((modalEnty.sqsMaxSB<0 )||(modalEnty.sqsMaxSB.toString().contains("[a-zA-Z]+"))){
        parent.showErrorMsg(parent.getKeyVal("sqsMaxSBValid"), target)
        isSave = false
      }
     if((modalEnty.sqsMultipleDMS<0 )||(modalEnty.sqsMultipleDMS.toString().contains("[a-zA-Z]+"))){
        parent.showErrorMsg(parent.getKeyVal("sqsMultipleDMSValid"), target)
        isSave = false
      }

    if (modalEnty.proName == null || modalEnty.proName.equals("")) {
      parent.showErrorMsg(parent.getKeyVal("proNameMissing"), target)
      isSave = false
    } else if (modalEnty.puar.equals(0)) {
      parent.showErrorMsg(parent.getKeyVal("puarMustSel"), target);
      isSave = false
    } else if (modalEnty.validFrom == null) {
      parent.showErrorMsg(parent.getKeyVal("validFromMissing"), target); isSave = false
    } else if (modalEnty.validFrom != null && modalEnty.validUntil != null && (modalEnty.validFrom.compareTo(DateUtil.infiniteUtilDate) > 0 || modalEnty.validUntil.compareTo(DateUtil.infiniteUtilDate) > 0)) {
      parent.showErrorMsg(parent.getKeyVal("greaterThenMAX_DATE"), target); isSave = false
    } else if (modalEnty.validFrom != null && modalEnty.validUntil != null && modalEnty.validFrom.compareTo(modalEnty.validUntil) > 0) {
      parent.showErrorMsg(parent.getKeyVal("validUntlMustGreaterThanValidFrm"), target); isSave = false
    } else if (modalEnty.proId == 0 && modalEnty.status == null &&
      (modalEnty.validUntil.compareTo(DateUtil.getCurrentDate()) < 0 || modalEnty.validFrom.compareTo(DateUtil.getCurrentDate()) < 0)) {
      parent.showErrorMsg(parent.getKeyVal("validFromMustGreaterThaSysdate"), target); isSave = false
    } else if (launch_mode == parent.MODE_COPY && modalEnty.oldValidUntil != null && modalEnty.validFrom != null && modalEnty.oldValidUntil.compareTo(modalEnty.validFrom) >= 0) {
      parent.showErrorMsg(parent.getKeyVal("CopyProStartBeforeOldOneEnds"), target); isSave = false
    } else if (isValidTimeUptoMin(modalEnty.assorCOT1).length() > 0) {
      parent.showErrorMsg(parent.getKeyVal("cotmessage"), target); isSave = false
    } else if (isValidTimeUptoMin(modalEnty.assorCOT2).length() > 0) {
      parent.showErrorMsg(parent.getKeyVal("cotmessage"), target); isSave = false

    } else if (isValidTimeUptoMin(modalEnty.portTime1).length() > 0) {
      parent.showErrorMsg(parent.getKeyVal("portmessage"), target); isSave = false
    } else if (isValidTimeUptoMin(modalEnty.portTime2).length() > 0) {
      parent.showErrorMsg(parent.getKeyVal("portmessage"), target); isSave = false

    } else if (COT1 == null) {
      parent.showErrorMsg(parent.getKeyVal("cot1valuemustbedefined"), target); isSave = false
    } else if (COT2 == null) {
      parent.showErrorMsg(parent.getKeyVal("cot2valuemustbedefined"), target); isSave = false
    } else if (COT2 < COT1) {
      parent.showErrorMsg(parent.getKeyVal("cot2shouldbegreaterthancot1"), target)
      isSave = false
    } else if (modalEnty.isAutoExpAllowed) {

      if (port1 == null) {
        parent.showErrorMsg(parent.getKeyVal("port1NotMaintainedOnAssort"), target); isSave = false
      } else if (port2 == null) {
        parent.showErrorMsg(parent.getKeyVal("port2NotMaintainedOnAssort"), target); isSave = false
      }
     val isAutoExportEmailExists= checkIfEmailExists(modalEnty.puar)
     if(!isAutoExportEmailExists)
     {
        parent.showErrorMsg(parent.getKeyVal("EmailIdNotMaintainedOnPuar"), target); isSave = false
     }
      
      if (isSave) {
        //val cotCheckRes = checkPuarLevelPortTimewithCOT(modalEnty.puar, modalEnty.portTime1, modalEnty.portTime2)
        val cotCheckRes = checkPuarLevelPortTimeWithAssortCOT(modalEnty.puar, port1, port2, modalEnty.assorCOT1, modalEnty.assorCOT2)

        val cot1Check = cotCheckRes._1; val cot2Check = cotCheckRes._2
        if (!cot1Check) {
          parent.showErrorMsg(parent.getKeyVal("port1greaterthancot1"), target); isSave = false
        } else if (!cot2Check) {
          parent.showErrorMsg(parent.getKeyVal("port2greaterthancot2"), target); isSave = false
        } else if (port2 <= port1) {
          parent.showErrorMsg(parent.getKeyVal("port2shouldbegreaterthanport1"), target)
          isSave = false
        }
      }
    }

    isSave
  }
  /**
   * To validate the given time by taking the given time string
   */
  def isValidTime(time: String): StringBuffer = {
    log.debug("..........." + time)
    var sb = new StringBuffer()
    val msg = parent.getKeyVal("validTimeFormat")
    
    (time != null && !(time.trim().equals(""))) match {
      case true  => {
        if (!time.contains(":")) {
          sb.append(msg)
        } else {
          val arrStr = time.split(":")
          for (ele <- arrStr) {
            if (ele.length() != 2) { sb.append(msg) }
            else {
              try { ele.toInt } catch { case e: Throwable => { sb.append(msg) } }
            }
          } //end of for
        }

        (sb.length() == 0) match {
          case true => {
            try {
              val arrStr = time.split(":")
              val hrs = arrStr(0).toInt;  val min = arrStr(1).toInt
              if (hrs < 0 || hrs > 23) sb.append(msg)
              else if (min < 0 || min > 59) sb.append(msg)
            } catch { case e: Throwable => { sb.append(msg) } }
          }
          case false => /* Do nothing */
        }//end of length check.
      } 
      case false => /* Do nothing */
    }
    sb
  } //end of isValidTime
  
  /**
   * To validate the given time by taking the given time string - up to HR:MM
   */
  def isValidTimeUptoMin(time: String): StringBuffer = {
    log.debug("..........." + time)
    var sb = new StringBuffer()
    val msg = parent.getKeyVal("validTimeFormat")
    
    (time != null && !(time.trim().equals(""))) match {
      case true  => {
        if (!time.contains(":")) {
          sb.append(msg)
        } else {
          val arrStr = time.split(":")
          // Check condition for HR:MM
          if (arrStr.length>2) {sb.append(msg)}
          for (ele <- arrStr) {
            if (ele.length() != 2) { sb.append(msg) }
            else {
              try { ele.toInt } catch { case e: Throwable => { sb.append(msg) } }
            }
          } //end of for
        }

        (sb.length() == 0) match {
          case true => {
            try {
              val arrStr = time.split(":")
              val hrs = arrStr(0).toInt;  val min = arrStr(1).toInt
              if (hrs < 0 || hrs > 23) sb.append(msg)
              else if (min < 0 || min > 59) sb.append(msg)
            } catch { case e: Throwable => { sb.append(msg) } }
          }
          case false => /* Do nothing */
        }//end of length check.
      } 
      case false => /* Do nothing */
    }
    sb
  } //end of isValidTime
  /**Get checkPuarLevelPortTime by using puar */
  def checkPuarLevelPortCotTime(puar: Int) = {
    val con = RootApp.datasource.getConnection()
    val purLevelPortAndCotTimes = "select a.best_ende_zeit1 as cot1,a.best_ende_zeit2 as cot2,a.port1 as port1,a.port2 as port2,b.eksg as pur from zb_eksg_best_ende_xd  a,zb_eksg_xd  b where a.eksg_xd_id= b.eksg_xd_id and  a.hier_lfd_markt is null and b.eksg=?"
    var pStmt:PreparedStatement = null
    var rs: ResultSet = null
   // var portTimesExisiting = false
    var port1 = ""
    var port2 = ""
    var COT1  = ""
    var COT2  = ""
    try {
      pStmt = con.prepareStatement(purLevelPortAndCotTimes)
      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        port1 = rs.getString("port1")
        port2 = rs.getString("port2")
        COT1  = rs.getString("cot1")
        COT2  = rs.getString("cot2")
       // if (port1 != null && port2 != null) portTimesExisiting = true
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("checkPuarLevelPortCotTime() operation is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("checkPuarLevelPortCotTime() operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    (port1, port2,COT1,COT2)
  } //end of checkPuarLevelPortTime

  /**validation checkPuarLevelPortTimewithCOT by using puar */
  /*def checkPuarLevelPortTimewithCOT(puar: Int, port1: String,port2: String) = {
    var port1Res = true
    var port2Res = true
    val puarList = puarGlue.loadCutOffTimes(puar)
   
        val cot1List = puarList.map(_._cutOffTime1)
        if (port1 != null && cot1List.size > 0 && cot1List.max >= port1) port1Res = false
      
        val cot2List = puarList.map(_._cutOffTime2).filter(_ != None)
        if (port2 != null && cot2List.size > 0 && cot2List.max.head >= port2) port2Res = false
        
    (port1Res,port2Res)
  }//end of checkPuarLevelPortTimewithCOT
    */
  
  /**validation checkPuarLevelPortTimewithAssortCOT by using puar */
  def  checkPuarLevelPortTimeWithAssortCOT(puar: Int,port1:String,port2:String,cot1:String,cot2:String)={
    
    
    var port1Res=true
    var port2Res=true
    
    val puarList = puarGlue.loadCutOffTimes(puar)
    
    val cot1List = puarList.map(_._cutOffTime1)
       val cot2List = puarList.map(_._cutOffTime2).filter(_ != None)
       
      
    if( port1 != null && cot1!=null && cot1>=port1)port1Res = false
   else  if ( cot1 == null && port1 != null && cot1List.size > 0 && cot1List.max >= port1) port1Res = false
    
    if( port2 != null && cot2!=null && cot2>=port2)port2Res=false
    else  if ( cot2 == null && port2 != null && cot2List.size > 0 && cot2List.max.head >= port2) port2Res = false
    
    (port1Res,port2Res)
    
    
  }
  
  def  checkIfEmailExists(puar: Int):Boolean={
    val EmailCheckQuery="select EMAIL_NAME as Email from zb_eksg_xd where eksg=?"
    val con = RootApp.datasource.getConnection()
    var pStmt:PreparedStatement = null
    var rs: ResultSet = null
    var isEmailIdExists=false
    var email=""
    
    try{
      pStmt = con.prepareStatement(EmailCheckQuery)
      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
       while (rs.next()) {
       email=rs.getString("Email")
       }
      
      if((email!=null)&& (!(email.equals("")))){
        isEmailIdExists=true
        
      }
      
      
    }
   catch {
      case sqlE: SQLException => {
        log.error("checkIfEmailExists() operation is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("checkIfEmailExists() operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
    
    
    isEmailIdExists
  }
  
  
}//end class



