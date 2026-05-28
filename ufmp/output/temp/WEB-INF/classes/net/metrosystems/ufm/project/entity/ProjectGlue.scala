package net.metrosystems.ufm.project.entity

import java.sql.CallableStatement
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.text.SimpleDateFormat
import java.util.Date
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.UFMUtils

@serializable
class ProjectGlue(filterEnty: ProjectSelFilterEntity) extends DBGlue[ProjectEntity] {

  log.debug("call Project order Glue")

  def defaultMapping = (rs: ResultSet) => {  val a=ProjectEntity(rs.getString("proName"),
    rs.getInt("puar"),
    rs.getDate("validUntil"),
    rs.getDate("validFrom"),
    rs.getString("status"),
    rs.getLong("proId"),
    rs.getLong("proVl"),
    rs.getBoolean("holiday"),
    rs.getInt("proType"),
    rs.getBoolean("isSplitAllowed"),
    rs.getBoolean("expAllow"),
    rs.getString("portTime1"),
    rs.getString("portTime2"),
    rs.getString("COT1"),
    rs.getString("COT2"),
    rs.getBoolean("isAutoExpAllowed"),
    rs.getBoolean("PUSH_THROUGH"),
    rs.getBoolean("WS_EXPORT"),
    rs.getFloat("moqPercentage"),
    rs.getInt("AUTOEXP_PORT1_STATUS"),
    rs.getInt("AUTOEXP_PORT2_STATUS"))
    a.puarCOT1=rs.getString("puarcot1")
    a.puarCOT2=rs.getString("puarcot2")
    a.puarPortTime1=rs.getString("EKSGPORT1")
    a.puarPortTime2=rs.getString("EKSGPORT2")
    a.sqsBoxesAllowed_=(rs.getFloat("SQSBOXES"))
    a.sqsMultipleDMS_=(rs.getFloat("SQSDMS"))
    a.sqsMaxSB_=(rs.getFloat("SQSSB"))
    a
  }
  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: ProjectEntity) = {}
  def update(entity: ProjectEntity) = {}
  def loadAll = _load("", Nil)

  val vl_id = RootApp.vl_id
  val trimmedUserId = UFMUtils.trim(filterEnty.userID, 12)

  /** This method is used to get all project entity's form DB */
  def getprojectEntities(): ListBuffer[ProjectEntity] = {
    val con = RootApp.datasource.getConnection()
    var projectEntities = ListBuffer[ProjectEntity]()
    var isAdditionalCretiera = false
    try {

      projectEntities = findProjectList()

      /**select projects based on the  project name */
      if (projectEntities.size > 0 && filterEnty.proName != null && !filterEnty.proName.equals("")) {
        isAdditionalCretiera = isExistingProjectName(projectEntities)
      }

      /**select projects based on the  date */
      if (projectEntities.size > 0 && !isAdditionalCretiera && filterEnty.selDay != null && !filterEnty.selDay.equals("")) {
        isExistingSelDate(projectEntities)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getprojectEntities is failed")
        throw sqlE
      }
      case th: Throwable => {
        log.error("getprojectEntities is failed")
        throw th
      }
      case e: Exception => {
        log.error("getprojectEntities is failed")
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
    projectEntities
  } //end of getprojectEntities

  /** This method is used to get all project entity's form DB */
  def findProjectList(): ListBuffer[ProjectEntity] = {
    var result = ListBuffer[ProjectEntity]()
    //preferredPuars
    val qryForProjects = projectQuery + filterEnty.getWhereClause()
    log.debug("findProjectList using status:" + qryForProjects)
    result = result.++=(_load(qryForProjects, Nil))
    if (!result.isEmpty) {
      result.foreach(ele => {
        ele.period_=(DateUtil.formatDate(ele.validFrom) + "-" + DateUtil.formatDate(ele.validUntil))
        ele.projectType_=(findProjectTypeName(ele.proType))
        ele.oldValidUntil_=(ele.validUntil)
      })
    }
    result
  } //end of findProjectList

  /** Insert new project into DB*/
  def newProject(modalEntity: ProjectEntity): (Int, Long) = {
    var result = 0
    var proId = 1l
    val con = RootApp.datasource.getConnection()
    try {
      con.setAutoCommit(false)
      // inserting new project in zb_projekte_xd
      val parentInfo = insertParentRecord(modalEntity, con) //parentInfo contains  result, projectId
      if (parentInfo._1 > 0) {
        // inserting new project in zb_projekte_vl_xd 
        result = insertChildRecord(modalEntity, parentInfo._2, con)
        proId = parentInfo._2
        con.commit()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("insertNewProject  is failed ")
        con.rollback()
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertNewProject  is failed ")
        con.rollback()
        result = -1
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
    (result, proId)
  } //end of insertInProject_XD

  /** Edit the selected project */
  def editProject(modalEntity: ProjectEntity): (Int, ListBuffer[HashMap[String, String]], String) = {
    var result = 0
    var con:Connection = null
    var pstmt: PreparedStatement = null
    val oldValidUntil = DateUtil.toSqlDate(modalEntity.oldValidUntil)
    var msgs = ListBuffer[HashMap[String, String]]()
    var msgKey: String = ""

    try {
      con = RootApp.datasource.getConnection()
      con.setAutoCommit(false)
      if (!DateUtil.isSameDay(modalEntity.validUntil, oldValidUntil)) {
        val isValid = isValidEditPeriodOperation(modalEntity, con)
        if (isValid._1) {
          result = updateProjectIfPeriodChanged(modalEntity, con)
          if (oldValidUntil.before(modalEntity.validUntil) && result > 0) {
            msgs = updateProArtVlAfterChngPeriod(modalEntity, con)
            if (result > 0) updateProArt(modalEntity, con)
          } else if (oldValidUntil.after(modalEntity.validUntil) && result > 0) {
            val info = updateProArtVlBeforeChngPeriod(modalEntity, con)
            msgs = info._1
            if (result > 0 && info._2 != null && !info._2.equals("")) updateProArtByIds(modalEntity, info._2, con)
          }
          msgKey = "COMMON_EXPORT_KEY" //this key is refer to both cb_failed and paramter_message keys in properties file
        } else {
          msgs = (isValid._2); msgKey = isValid._3
        }
      } else result = updateProjectIfPeriodNotChanged(modalEntity, con)

      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("editProject SQL operation is failed")
        result = -1
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("editProject operation is failed")
        result = -1
        con.rollback()
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    (result, msgs, msgKey)
  } //end of editProject

  /** used to Update the project information IfPeriodNotChanged */
  def updateProjectIfPeriodNotChanged(modalEntity: ProjectEntity, con: Connection): Int = {
    var result = 0
     var value=if(modalEntity.isAutoExpAllowed) 1 else 0
    var pstmt: PreparedStatement = null
    val projectType = findProjectTypeId(modalEntity.projectType)
    try {
      pstmt = con.prepareStatement(projectEditIfPeriodNotChangedQuery)
      log.debug(" Proejct projectEditQuery : " + projectEditIfPeriodNotChangedQuery)
      /** updating project details in zb_projekte_xd */
      pstmt.setString(1, modalEntity.proName) // project name
      pstmt.setBoolean(2, modalEntity.holApproval) //holiday approval
      pstmt.setString(3, trimmedUserId) // modified user 
      pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date())) // modified date
      pstmt.setInt(5, projectType) //project type
      pstmt.setBoolean(6, modalEntity.isSplitAllowed)
     pstmt.setString(7, modalEntity.portTime1) // COTTime1
      pstmt.setString(8, modalEntity.portTime2) // COTTime2
      pstmt.setString(9, modalEntity.assorCOT1) // assorCOTTime1
       pstmt.setString(10, modalEntity.assorCOT2) // assorCOTTime1
      
      pstmt.setInt(11,value)   
      pstmt.setFloat(12,modalEntity.moqPercentage)// is auto export
      pstmt.setFloat(13,modalEntity.sqsBoxesAllowed)// is auto export
      pstmt.setFloat(14,modalEntity.sqsMultipleDMS)// is auto export
      pstmt.setFloat(15,modalEntity.sqsMaxSB)// is auto export
      pstmt.setInt(16,modalEntity.AUTOEXP_PORT1_STATUS)
      pstmt.setInt(17,modalEntity.AUTOEXP_PORT2_STATUS)    
      pstmt.setBoolean(18, modalEntity.isPushThroughAlllowed)
      pstmt.setBoolean(19, modalEntity.isWSExport)
      pstmt.setLong(20, modalEntity.proId) // project Id
      
      result = pstmt.executeUpdate()
      log.debug(" Proejct Update successfully done .. for Project Id[ " + modalEntity.proId + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("updateProject() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateProject() operation is failed")
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of updateProject

  /** used to Update the project information if valid until changed */
  def updateProjectIfPeriodChanged(modalEntity: ProjectEntity, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val projectType = findProjectTypeId(modalEntity.projectType)
     var value=if(modalEntity.isAutoExpAllowed) 1 else 0
   
    try {
      pstmt = con.prepareStatement(projectEditIfPeriodChangedQuery)
      log.debug(" Proejct projectEditQuery : " + projectEditIfPeriodChangedQuery)
      /** updating project details in zb_projekte_xd */
      pstmt.setString(1, modalEntity.proName) // project name
      pstmt.setDate(2, DateUtil.toSqlDate(modalEntity.validUntil)) // project end date
      pstmt.setBoolean(3, modalEntity.holApproval) //holiday approval
      pstmt.setString(4, trimmedUserId) // modified user 
      pstmt.setTimestamp(5, DateUtil.utilDateToSqlTimestamp(new Date())) // modified date
      pstmt.setInt(6, projectType) //project type
      pstmt.setBoolean(7, modalEntity.isSplitAllowed) //holiday approval
     pstmt.setString(8, modalEntity.portTime1) // portTime1
      pstmt.setString(9, modalEntity.portTime2) // portTime2
       pstmt.setString(10, modalEntity.assorCOT1) // assorCOTTime1
       pstmt.setString(11, modalEntity.assorCOT2) // assorCOTTime1   
      pstmt.setInt(12,value)     // is auto export
      pstmt.setFloat(13,modalEntity.moqPercentage)
      pstmt.setFloat(14,modalEntity.sqsBoxesAllowed)
      pstmt.setFloat(15,modalEntity.sqsMultipleDMS)
      pstmt.setFloat(16,modalEntity.sqsMaxSB)
      pstmt.setInt(17,modalEntity.AUTOEXP_PORT1_STATUS)
      pstmt.setInt(18,modalEntity.AUTOEXP_PORT2_STATUS)
      pstmt.setBoolean(19, modalEntity.isPushThroughAlllowed)
      pstmt.setBoolean(20, modalEntity.isWSExport)
      pstmt.setLong(21, modalEntity.proId) // project Id

  
      result = pstmt.executeUpdate()
      log.debug(" Project changed period successfully done .. for Project Id[ " + modalEntity.proId + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("updateProject() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateProject() operation is failed")
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of updateProject

  /** this method is called  if valid until is changed In edit operation*/ /*
  def changeProjectPeriod(modalEnty: ProjectEntity, msgs: ListBuffer[HashMap[String, String]], con: Connection): (Int, ListBuffer[HashMap[String, String]], String) = {
    var result = 0
    var msgKey: String = null
    try {
      val isValid = isValidChangePeriodOperation(modalEnty, con)
      if (isValid._1) {
        result = updateProject(modalEnty, con)
        val oldValidUntil = DateUtil.toSqlDate(modalEnty.oldValidUntil)
        if (oldValidUntil.before(modalEnty.validUntil) && result > 0) {
          msgs.++(updateProArtVlAfterChngPeriod(modalEnty, con))
        } else if (oldValidUntil.after(modalEnty.validUntil) && result > 0) {
          msgs.++(updateProArtVlBeforeChngPeriod(modalEnty, con))
        }
        if (result > 0) updateProArt(modalEnty, con)
        msgKey = "COMMON_EXPORT_KEY" //this key is refer to both cb_failed and paramter_message keys in properties file
      } else {
        msgs.++(isValid._2); msgKey = isValid._3
      }
    } catch {
      case sqlE: SQLException => {
        log.error("update ChangeProjectPeriod() SQL operation is failed")
        result = -1
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("update ChangeProjectPeriod() operation is failed")
        result = -1
        con.rollback()
        throw e
      }
    } finally {
      */
  /** do finally operations */ /*
      if (con != null) con.close()
    } //end of try
    (result, msgs, msgKey)
  } //end of changeProjectPeriod
*/
  /** Delete the selected project */
  def deleteProject(projectId: Long): Int = {
    var result = 0
    val con = RootApp.datasource.getConnection()
    var pstmProArtVl: PreparedStatement = null
    var pstmtProArt: PreparedStatement = null
    var pstmtProVl: PreparedStatement = null
    var pstmtPro: PreparedStatement = null
    try {
      pstmProArtVl = con.prepareStatement(delProjectArtVl) //ZB_PROJEKT_ART_VL_XD
      pstmProArtVl.setLong(1, projectId)

      con.setAutoCommit(false)
      var res = pstmProArtVl.executeUpdate()
      if (res > 0) {
        pstmtProArt = con.prepareStatement(delProjectArt) //ZB_PROJEKTARTIKEL_XD
        pstmtProArt.setLong(1, projectId)
        res = pstmtProArt.executeUpdate()
      }
      if (res >= 0) {
        pstmtProVl = con.prepareStatement(delProjectVl) //ZB_PROJEKTE_VL_XD
        pstmtProVl.setLong(1, projectId)
        res = pstmtProVl.executeUpdate()
        if (res > 0) {
          pstmtPro = con.prepareStatement(delProject) //ZB_PROJEKTE_XD
          pstmtPro.setLong(1, projectId)
          res = pstmtPro.executeUpdate()
          result = 1
          con.commit()
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("deleteProject() SQL operation is failed ")
        con.rollback()
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("deleteProject() operation is failed ")
        con.rollback()
        result = -1
        throw e
      }
    } finally {
      if (pstmProArtVl != null) pstmProArtVl.close()
      if (pstmtProArt != null) pstmtProArt.close()
      if (pstmtProVl != null) pstmtProVl.close()
      if (pstmtPro != null) pstmtPro.close()
      if (con != null) con.close()
    }
    result
  }

  /**
   * Performs CopyProject functionality
   */
  def copyProject(modalEntity: ProjectEntity): (String, ListBuffer[HashMap[String, String]], String, Long) = {
    var stmt: CallableStatement = null
    val con = RootApp.datasource.getConnection()
    /** Get the In Memory Article Information */
    try {
      con.setAutoCommit(false)
      stmt = con.prepareCall("{? = call ZB200K00.kopiere_projekt(?,?,?,?,?,?,?,?,?,?,?)}")
      log.debug(" copyProject: procedure  {? = call ZB200K00.kopiere_projekt(?,?,?,?,?,?,?,?,?,?,?)} ")
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.DECIMAL) // Return value
      //set Input parameters
      stmt.setLong(2, modalEntity.proId) // projectId
      stmt.setString(3, filterEnty.userID) // userName
      stmt.setString(4, modalEntity.proName) // projectName
      stmt.setDate(5, DateUtil.toSqlDate(modalEntity.validFrom)) // validFrom
      stmt.setDate(6, DateUtil.toSqlDate(modalEntity.validUntil)) // validUntil
      stmt.setBoolean(7, modalEntity.holApproval) // holApproval
      stmt.setInt(8, modalEntity.proType) // projectType
      stmt.setString(9, vl_id.toString()) // salessLineId
      stmt.registerOutParameter(10, java.sql.Types.VARCHAR) // errormsg
      stmt.registerOutParameter(11, java.sql.Types.NUMERIC) // returned ProjectId
      stmt.setBoolean(12,modalEntity.isSplitAllowed) 
      // Execute the procedure call
      stmt.execute()
      val msg = stmt.getString(10)
      val newProjectId = stmt.getLong(11)
      val assignedArticleList = findArticlesInAssingnedProject(con, newProjectId, modalEntity)
      con.commit()

      (msg, assignedArticleList._1, assignedArticleList._2, newProjectId)
    } catch {
      case sqlE: SQLException => {
        log.error("copyProject() operation is failed")
        con.rollback()
        throw sqlE
      }
      case e: Exception => {
        log.error("copyProject() operation is failed")
        con.rollback()
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    } //end of finally
  } //end of copyProject

  /** Insert new project record into zb_projekte_xd */
  def insertParentRecord(modalEntity: ProjectEntity, con: Connection): (Int, Long) = {
    var result = 0
    var proId: Long = 0
    var pstmt: PreparedStatement = null
    try {
      //get project_XD sequence Id
      proId = getProject_Id(con)
      val puarId = getEksgId(modalEntity.puar, con)
      val projectType = findProjectTypeId(modalEntity.projectType)
      log.debug(" parentQuery:" + insertPro_XD_Query)

      pstmt = con.prepareStatement(insertPro_XD_Query)
      pstmt.setLong(1, proId) //proId
      pstmt.setString(2, modalEntity.proName) //proName
      pstmt.setString(3, RootAppConstants.IN_PREPARATION) //status
      pstmt.setDate(4, DateUtil.toSqlDate(modalEntity.validFrom)) //valid from
      pstmt.setDate(5, DateUtil.toSqlDate(modalEntity.validUntil)) //valid to
      pstmt.setString(6, UFMUtils.trim(filterEnty.userID, 30)) //responsible CB
      pstmt.setBoolean(7, modalEntity.holApproval) //holApproval
      pstmt.setInt(8, puarId) //eksg_xd_id
      pstmt.setString(9, trimmedUserId) //created person
      pstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date())) //creation date
      pstmt.setString(11, trimmedUserId) //modified user
      pstmt.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date
      pstmt.setInt(13, projectType) //pro Type
      pstmt.setBoolean(14, modalEntity.isSplitAllowed) //pro Type
       pstmt.setString(15,modalEntity.portTime1)
      pstmt.setString(16,modalEntity.portTime2)
      pstmt.setString(17,modalEntity.assorCOT1)
      pstmt.setString(18,modalEntity.assorCOT2)     
      pstmt.setBoolean(19, modalEntity.isAutoExpAllowed)
      pstmt.setFloat(20,modalEntity.moqPercentage)
      pstmt.setFloat(21,modalEntity.sqsBoxesAllowed)
      pstmt.setFloat(22,modalEntity.sqsMultipleDMS)
      pstmt.setFloat(23,modalEntity.sqsMaxSB)
      pstmt.setInt(24,modalEntity.AUTOEXP_PORT1_STATUS)
      pstmt.setInt(25,modalEntity.AUTOEXP_PORT2_STATUS)
      pstmt.setBoolean(26, modalEntity.isPushThroughAlllowed)
      pstmt.setBoolean(27, modalEntity.isWSExport)
      /** To execute the query to insert a record*/
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("insertParentRecord  is failed ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertParentRecord  is failed ")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    (result, proId)
  } //end of insertInProject_XD

  /** Insert new project record into zb_projekte_vl_xd */
  def insertChildRecord(modalEntity: ProjectEntity, proId: Long, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      //get projekt_vl_id sequence id
      val projekt_vl_id = getProject_vl_Id(con)
      log.debug(" childQuery:" + insertPro_VL_XD_Query)

      pstmt = con.prepareStatement(insertPro_VL_XD_Query)
      pstmt.setLong(1, projekt_vl_id) //proId
      pstmt.setLong(2, proId) //proName
      pstmt.setInt(3, vl_id) //eksg_xd_id
      pstmt.setString(4, trimmedUserId) //created person
      pstmt.setTimestamp(5, DateUtil.utilDateToSqlTimestamp(new Date())) //creation date
      pstmt.setString(6, trimmedUserId) //modified user
      pstmt.setTimestamp(7, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date
      /** To execute the query to insert a record*/
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("inserChildtRecord  is failed ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertChildRecord  is failed ")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } //end of insertChildRecord

  /** before edit a project it validates some validation checks*/
  def isValidEditPeriodOperation(modalEnty: ProjectEntity, con: Connection): (Boolean, ListBuffer[HashMap[String, String]], String) = {
    val newValidUntil = DateUtil.toSqlDate(modalEnty.validUntil) //selected validuntill value
    var msgs = ListBuffer[HashMap[String, String]]() //Gives the messages input values
    var desParam = true //Based on this param next call is need to execute or no 
    var msgKey: String = null //This key refer the  properties file key.

    if (newValidUntil != null && newValidUntil.after(modalEnty.oldValidUntil)) {
      val info = checkProjectForOrderScheme(modalEnty, con) //check given project have valid order scheme
      if (!info._1) {
        if (!info._2.isEmpty) { msgs = info._2; desParam = false; msgKey = "extend_Pro_Not_Psble_OS_Missing_4_Art" }
      }
    }
    if (desParam) {
      val startCheckDate = DateUtil.getShiftedDay(modalEnty.oldValidUntil, 1)
      val info = checkExtendedProArtsForOtherPro(modalEnty, startCheckDate, con)
      if (!info._1) {
        if (!info._2.isEmpty) { msgs = info._2; desParam = false; msgKey = "extend_Pro_Not_Psble_Art_In_other_Pro" }
      }
    }
    if (desParam) {
      val info = findOrdDayOpenPreOrderForPro(modalEnty, con)
      if (!info._1) {
        if (!info._2.isEmpty) { msgs = info._2; desParam = false; msgKey = "preorderexists" }
      }
    }
    (desParam, msgs, msgKey)
  }

  /** To check all  articles in the project have valid order schema for new project period*/
  def checkProjectForOrderScheme(modalEntity: ProjectEntity, con: Connection): (Boolean, ListBuffer[HashMap[String, String]]) = {
    var isOSAvailable = true
    var articlInfo = ListBuffer[String]()
    val messages = ListBuffer[HashMap[String, String]]()
    var artWthNoOS = new String()

    var proValidFrom: Date = null
    //Check on gaps between order schemes within the project time
    var preOSValidTo: Date = null
    var counter = 0
    val proValidUntil = modalEntity.validUntil

    if (modalEntity.validFrom.before(DateUtil.getCurrentDate())) proValidFrom = DateUtil.getCurrentDate() else proValidFrom = modalEntity.validFrom
    try {
      articlInfo = checkProIfOSExist(modalEntity, proValidFrom, con)
    } catch {
      case sqlE: SQLException => {
        log.error("checkProjectForOrderScheme() operation is failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("checkProjectForOrderScheme() operation is failed:" ,e)
        throw e
      }
    }
    if (!articlInfo.isEmpty) {
      articlInfo.foreach(ele => {
        val art = ele.split(",")
        val artNr = art(0).toLong
        //        val bndleNr = art(1).toInt
        //        val varNr = art(2).toInt
        val osValidFrom = DateUtil.dbDateFormat.parse(art(3))
        val osValidTo = DateUtil.dbDateFormat.parse(art(4))

        //Check begin of new period
        if (counter == 0 && osValidFrom.after(proValidFrom)) {
          artWthNoOS += (artNr + ",")
          // messages.+=(HashMap("artNr" -> (artNr + ""), "varNr" -> (varNr + ""), "bndleNr" -> (bndleNr + ""), "validFrom" -> (DateUtil.dateFormat.format(proValidFrom) + ""), "validUntil" -> (DateUtil.dateFormat.format(osValidFrom) + "")))
          //messages.+=("" + artNr + "," + varNr + "," + bndleNr + "," + DateUtil.dateFormat.format(proValidFrom) + "," + DateUtil.dateFormat.format(osValidFrom))
          isOSAvailable = false
        }
        // if previous scheme order exists and there is a gap between the preceding and the current order Scheme
        if (preOSValidTo != null && !DateUtil.isGapless(preOSValidTo, osValidFrom)) {
          if (!proValidFrom.after(preOSValidTo)) {
            if (proValidUntil.after(preOSValidTo) && (proValidUntil.after(osValidFrom) || DateUtil.isSameDay(proValidUntil, osValidFrom))) {
              artWthNoOS += (artNr + ",")
              //messages.+=(HashMap("artNr" -> (artNr + ""), "varNr" -> (varNr + ""), "bndleNr" -> (bndleNr + ""), "validFrom" -> (DateUtil.dateFormat.format(preOSValidTo) + ""), "validUntil" -> (DateUtil.dateFormat.format(proValidUntil) + "")))
              // messages.+=("" + artNr + "," + varNr + "," + bndleNr + "," + DateUtil.dateFormat.format(preOSValidTo) + "," + DateUtil.dateFormat.format(osValidFrom))
              isOSAvailable = false
            } else if (proValidUntil.after(preOSValidTo) && proValidUntil.before(osValidFrom)) {
              artWthNoOS += (artNr + ",")
              //messages.+=(HashMap("artNr" -> (artNr + ""), "varNr" -> (varNr + ""), "bndleNr" -> (bndleNr + ""), "validFrom" -> (DateUtil.dateFormat.format(preOSValidTo) + ""), "validUntil" -> (DateUtil.dateFormat.format(proValidUntil) + "")))
              //messages.+=("" + artNr + "," + varNr + "," + bndleNr + "," + DateUtil.dateFormat.format(preOSValidTo) + "," + DateUtil.dateFormat.format(proValidUntil))
              isOSAvailable = false
            }
          } else if (proValidFrom.after(preOSValidTo)) {
            if (proValidFrom.before(osValidFrom) && (proValidUntil.after(osValidFrom) || DateUtil.isSameDay(proValidUntil, osValidFrom))) {
              artWthNoOS += (artNr + ",")
              // messages.+=(HashMap("artNr" -> (artNr + ""), "varNr" -> (varNr + ""), "bndleNr" -> (bndleNr + ""), "validFrom" -> (DateUtil.dateFormat.format(proValidFrom) + ""), "validUntil" -> (DateUtil.dateFormat.format(proValidUntil) + "")))
              //messages.+=("" + artNr + "," + varNr + "," + bndleNr + "," + DateUtil.dateFormat.format(proValidFrom) + "," + DateUtil.dateFormat.format(osValidFrom))
              isOSAvailable = false
            } else if (proValidUntil.before(osValidFrom)) {
              artWthNoOS += (artNr + ",")
              // messages.+=(HashMap("artNr" -> (artNr + ""), "varNr" -> (varNr + ""), "bndleNr" -> (bndleNr + ""), "validFrom" -> (DateUtil.dateFormat.format(proValidFrom) + ""), "validUntil" -> (DateUtil.dateFormat.format(proValidUntil) + "")))
              //messages.+=("" + artNr + "," + varNr + "," + bndleNr + "," + DateUtil.dateFormat.format(proValidFrom) + "," + DateUtil.dateFormat.format(proValidUntil))
              isOSAvailable = false
            }
          }
        } //end of if
        //Check end of project
        if (counter == articlInfo.size - 1 && osValidTo.before(proValidUntil)) {
          artWthNoOS += (artNr + ",")
          //messages.+=(HashMap("artNr" -> (artNr + ""), "varNr" -> (varNr + ""), "bndleNr" -> (bndleNr + ""), "validFrom" -> (DateUtil.dateFormat.format(osValidTo) + ""), "validUntil" -> (DateUtil.dateFormat.format(proValidUntil) + "")))
          //messages.+=("" + artNr + "," + varNr + "," + bndleNr + "," + DateUtil.dateFormat.format(osValidTo) + "," + DateUtil.dateFormat.format(proValidUntil))
          isOSAvailable = false
        }
        preOSValidTo = osValidTo
        counter += 1
      }) //no order scheme was found
    } else {
      try {
        articlInfo = checkProIfOSNotExist(modalEntity, con)
      } catch {
        case sqlE: SQLException => {
          log.error("checkProjectForOrderScheme()  failed" ,sqlE)
        }
        case e: Exception => {
          log.error("checkProjectForOrderScheme() operation is failed:" ,e)
        }
      }
      if (!articlInfo.isEmpty) {
        articlInfo.foreach(ele => {
          val art = ele.split(",") //artNr,varNr,bundle Nr
          artWthNoOS += (art(0) + ",")
          // messages.+=(HashMap("artNr" -> (art(0)), "varNr" -> (art(1)), "bndleNr" -> (art(2)), "validFrom" -> (DateUtil.dateFormat.format(proValidFrom)), "validUntil" -> (DateUtil.dateFormat.format(proValidUntil) + "")))
          //messages.+=("" + art(0).toInt + "," + art(1).toInt + "," + art(2).toInt + "," + DateUtil.dateFormat.format(proValidFrom) + "," + DateUtil.dateFormat.format(proValidUntil))
          isOSAvailable = false
        })
      }
    } //End of Else
    if (!artWthNoOS.equals("") && artWthNoOS.size > 0) { messages.+=(HashMap("artNr" -> artWthNoOS.dropRight(1), "sl" -> RootApp.vl.toString())) }
    (isOSAvailable, messages)
  }
  /** To check all  articles in the project have valid order schema for new project period*/
  def checkProIfOSExist(modalEntity: ProjectEntity, proValidFrom: Date, con: Connection) = {
    var articlInfo = ListBuffer[String]()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      pstmt = con.prepareStatement(checkProIfOSExistQry)
      log.debug("checkProIfOSExist called with Query ..." + checkProIfOSExistQry)
      pstmt.setLong(1, modalEntity.proId) //proId
      pstmt.setDate(2, DateUtil.toSqlDate(proValidFrom)) //valid from
      pstmt.setDate(3, DateUtil.toSqlDate(modalEntity.validUntil)) // valid until
      pstmt.setDate(4, DateUtil.toSqlDate(proValidFrom)) //valid from
      pstmt.setDate(5, DateUtil.toSqlDate(modalEntity.validUntil)) // valid until
      rs = pstmt.executeQuery()
      while (rs.next()) {
        articlInfo.+=(rs.getInt("art_nr") + "," + rs.getInt("gebi_nr") + "," + rs.getInt("var") + "," + rs.getDate("gueltig_ab") + "," + rs.getDate("gueltig_bis"))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("checkProIfOSExist()  failed ")
        throw sqlE
      }
      case e: Exception => {
        log.error("checkProIfOSExist() operation is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of finally
    articlInfo
  } // end of checkProIfOSExist

  def checkProIfOSNotExist(modalEntity: ProjectEntity, con: Connection) = {
    var articlInfo = ListBuffer[String]()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug("checkProIfOSNotExist called with Query ..." + checkProIfOSNotExistQry)
      pstmt = con.prepareStatement(checkProIfOSNotExistQry)
      pstmt.setLong(1, modalEntity.proId) //proId
      rs = pstmt.executeQuery()
      while (rs.next()) {
        articlInfo.+=(rs.getInt("art_nr") + "," + rs.getInt("gebi_nr") + "," + rs.getInt("var"))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("checkProIfOSNotExist()  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("checkProIfOSNotExist() operation is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of finally
    articlInfo
  } //end of checkProIfOSNotExist

  /** Gets the article information after changing assortment period*/
  def checkExtendedProArtsForOtherPro(modalEnty: ProjectEntity, startDateCheck: Date, con: Connection): (Boolean, ListBuffer[HashMap[String, String]]) = {
    var pstmt: PreparedStatement = null
    val messages = ListBuffer[HashMap[String, String]]()
    var desparam = true
    var rs: ResultSet = null
    try {
      pstmt = con.prepareStatement(proArt4OtherPro)
      log.debug(" UpdQuery of project period=> " + proArt4OtherPro)
      pstmt.setLong(1, modalEnty.proId)
      pstmt.setDate(2, DateUtil.toSqlDate(startDateCheck))
      pstmt.setDate(3, DateUtil.toSqlDate(modalEnty.validUntil))
      pstmt.setDate(4, DateUtil.toSqlDate(startDateCheck))
      pstmt.setDate(5, DateUtil.toSqlDate(modalEnty.validUntil))
      rs = pstmt.executeQuery()
      while (rs.next()) {
        desparam = false
        messages.+=(HashMap("artNr" -> (rs.getLong("art_nr") + ""), "varNr" -> (rs.getInt("var") + ""), "bndleNr" -> (rs.getInt("gebi_nr") + ""), "proName" -> (rs.getString("projekt_name") + ""), "validFrom" -> (DateUtil.dateFormat.format(rs.getDate("gueltig_ab")) + ""), "validUntil" -> (DateUtil.dateFormat.format(rs.getDate("gueltig_bis")) + "")))
      }
      log.debug("check Extended Project Articles For Other Project of Project Id[ " + modalEnty.proId + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("update checkExtendedProArtsForOtherPro() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("update checkExtendedProArtsForOtherPro() operation is failed:" ,e)
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of try
    (desparam, messages)
  } //end of checkExtendedProArtsForOtherPro

  /** To check any Open pre orders exist or Not for selected project*/
  def findOrdDayOpenPreOrderForPro(modalEnty: ProjectEntity, con: Connection): (Boolean, ListBuffer[HashMap[String, String]]) = {
    val messages = ListBuffer[HashMap[String, String]]()
    var desparam = true
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      pstmt = con.prepareStatement(openPreOrd4Pro)
      log.debug(" find order day of an open pre order of a project=> " + openPreOrd4Pro)
      pstmt.setLong(1, modalEnty.proId)
      pstmt.setDate(2, DateUtil.toSqlDate(modalEnty.validUntil)) // new period
      rs = pstmt.executeQuery()
      while (rs.next()) {
        if (rs.getDate("dat") != null) {
          desparam = false; messages.+=(HashMap("date" -> (rs.getDate("dat") + "")))
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("update findOrdDayOpenPreOrderForPro() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("update findOrdDayOpenPreOrderForPro() operation is failed")
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of try
    (desparam, messages)
  } // end of findOrdDayOpenPreOrderForPro

  /**
   * updateProArtVl if project period is increased original period
   */
  def updateProArtVlAfterChngPeriod(modalEnty: ProjectEntity, con: Connection): ListBuffer[HashMap[String, String]] = {
    var result = 0
    var pstmt: PreparedStatement = null
    var msges: ListBuffer[HashMap[String, String]] = null
    try {
      pstmt = con.prepareStatement(afterChngPeriodQry)
      log.debug(" updateProArtVlAfterChngPeriod of project period=> " + afterChngPeriodQry)
      pstmt.setDate(1, DateUtil.toSqlDate(modalEnty.validUntil))
      pstmt.setDate(2, DateUtil.toSqlDate(modalEnty.validUntil))
      pstmt.setDate(3, DateUtil.toSqlDate(modalEnty.oldValidUntil))
      pstmt.setLong(4, modalEnty.proId)
      pstmt.setDate(5, DateUtil.toSqlDate(modalEnty.validUntil))
      pstmt.setDate(6, DateUtil.toSqlDate(modalEnty.oldValidUntil))
      result = pstmt.executeUpdate()
      if (RootApp.isCBExportAllow.equalsIgnoreCase("J")) msges = exportToCB(modalEnty.proId, false, con)
    } catch {
      case sqlE: SQLException => {
        log.error("updateProArtVlAfterChngPeriod() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateProArtVlAfterChngPeriod() operation is failed")
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
    msges
  } //end of updateProArtVlAfterChngPeriod

  /**
   * updateProArtVl if project period is reduced original period
   */
  def updateProArtVlBeforeChngPeriod(modalEnty: ProjectEntity, con: Connection): (ListBuffer[HashMap[String, String]], String) = {
    var pstmt: PreparedStatement = null
    var pstmt2: PreparedStatement = null
    var msges: ListBuffer[HashMap[String, String]] = null
    var paSt = new StringBuffer()
    try {

      pstmt = con.prepareStatement(beforeChngPeriodQry)
      log.debug(" updateProArtVlBeforeChngPeriod of project period=> " + beforeChngPeriodQry)
      val validUntil = DateUtil.toSqlDate(modalEnty.validUntil)
      /** updating period  in zb_projekt_art_vl_xd */
      pstmt.setDate(1, validUntil)
      pstmt.setDate(2, validUntil)
      pstmt.setLong(3, modalEnty.proId)
      pstmt.setDate(4, validUntil)
      pstmt.executeUpdate()

      // getting valid Project Article SL list and project article valid from and until 
      val paslList = getProArtSlInfo(modalEnty, con)
      pstmt2 = con.prepareStatement(insertProArt_VL_XD_Query)
      log.debug(" childQuery:" + insertProArt_VL_XD_Query)

      paslList.foreach(ele => {
        val projektArt_vl_id = getSeqId4ProjectArtSL(con)
        pstmt2.setLong(1, projektArt_vl_id) //projectart_vl_xd_id_seqid
        pstmt2.setDate(2, DateUtil.toSqlDate(DateUtil.getShiftedDay(modalEnty.validUntil, 1))) //valid from
        pstmt2.setDate(3, DateUtil.toSqlDate(modalEnty.oldValidUntil)) //valid to
        pstmt2.setInt(4, RootAppConstants.EXPORT_STATE_DELETED) //export kz
        pstmt2.setLong(5, ele.proArtId) //project article id
        pstmt2.setLong(6, ele.proSlId) //project sales line id
        pstmt2.setString(7, trimmedUserId) //created person
        pstmt2.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date())) //creation date
        pstmt2.setString(9, trimmedUserId) //modified user
        pstmt2.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date
        /** To execute the query to insert a record*/
        pstmt2.addBatch()
      })
      if (!paslList.isEmpty) {

        pstmt2.executeBatch()

        /*TRUNC(proArt.gueltig_bis) != TRUNC(schnage)
              AND (
                (TRUNC(proArt.gueltig_ab) >= TRUNC(SYSDATE))  -- upgrade all articles in the future (e.g. newly added ones)
                  OR (TRUNC(SYSDATE) BETWEEN TRUNC(proArt.gueltig_ab) AND TRUNC(proArt.gueltig_bis) AND TRUNC(SYSDATE) != TRUNC(proArt.gueltig_bis))  -- upgrade currently valid ones but they shall not end today (possible deleted ones!)         
                  OR (TRUNC(SYSDATE) BETWEEN TRUNC(proArt.gueltig_ab) AND TRUNC(proArt.gueltig_bis) AND TRUNC(proArt.gueltig_bis) = TRUNC(?))  -- upgrade currently valid ones which end today but only if project ends also on the same day (then those articles shall be upgraded!)         
                ) */
        /**above query is converted to below logic some  connection flush issues*/

        paslList.filter(ele => {
          ele.validTo != validUntil &&
            ((ele.validFrom.compareTo(DateUtil.toSqlDate()) >= 0) ||
              (((ele.validFrom.compareTo(DateUtil.toSqlDate()) >= 0 && ele.validFrom.compareTo(DateUtil.toSqlDate()) <= 0) || //Start recording matching
                (ele.validFrom.compareTo(DateUtil.toSqlDate()) < 0 && ele.validTo.compareTo(DateUtil.toSqlDate()) > 0) || //between records matching
                (ele.validTo.compareTo(DateUtil.toSqlDate()) >= 0 && ele.validTo.compareTo(DateUtil.toSqlDate()) <= 0)) && //End record matching
                (ele.validTo != DateUtil.toSqlDate() || ele.validTo == modalEnty.oldValidUntil)))
        }).foreach(ele => paSt.append(ele.proArtId + ","))

        if (!paSt.equals("")) paSt = paSt.deleteCharAt(paSt.lastIndexOf(","))

      if (RootApp.isCBExportAllow.equalsIgnoreCase("J")) msges = exportToCB(modalEnty.proId, true, con)
      }

    } catch {
      case sqlE: SQLException => {
        log.error("update updateProject() SQL operation is failed:")
        throw sqlE
      }
      case e: Throwable => {
        log.error("update updateProject() operation is failed")
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if (pstmt2 != null) pstmt2.close()
    } //end of try
    (msges, paSt.toString())
  } //end of updateProArtVlBeforeChngPeriod

  /** This method is used to get project article Sl information */
  def getProArtSlInfo(modalEnty: ProjectEntity, con: Connection): ListBuffer[TempProjectInfoEntity] = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    val paslList = ListBuffer[TempProjectInfoEntity]()
    try {
      val pstmt = con.prepareStatement(getProArtSlInfoQuery)
      log.debug(" updateProArtVlAfterChngPeriod of project period=> " + getProArtSlInfoQuery)
      pstmt.setDate(1, DateUtil.toSqlDate(modalEnty.validUntil))
      pstmt.setLong(2, modalEnty.proId)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        paslList.+=(TempProjectInfoEntity(rs.getLong("proArtSlId"), rs.getLong("proArtId"), rs.getLong("proSlID"), rs.getDate("validFrom"), rs.getDate("validTo")))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("update updateProject() SQL operation is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("update updateProject() operation is failed")
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of try
    paslList
  } // end of getProArtSlInfo

  def updateProArt(modalEnty: ProjectEntity, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(updateProArt)
    try {
      log.debug(" UpdQuery of project Art period=> " + updateProArt)
      /** updating period  in zb_projektartikel_xd */
      pstmt.setDate(1, DateUtil.toSqlDate(modalEnty.validUntil)) // new period
      pstmt.setDate(2, DateUtil.toSqlDate(modalEnty.validUntil)) // new period
      pstmt.setDate(3, DateUtil.toSqlDate(modalEnty.oldValidUntil))
      pstmt.setLong(4, modalEnty.proId)
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("updateProArt() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateProArt() operation is failed")
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of updateProArt

  def updateProArtByIds(modalEnty: ProjectEntity, proArtIds: String, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(updateProArtsByIds(proArtIds))
    try {
      log.debug(" UpdQuery of project Art in change period=> " + updateProArtsByIds(proArtIds))
      /** updating period  in zb_projektartikel_xd */
      pstmt.setDate(1, DateUtil.toSqlDate(modalEnty.validUntil)) // new period
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("updateProArt() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateProArt() operation is failed")
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of updateProArtByIds

  /**To get new Sequence Id to insert new record in ProjectArtSl table */
  def getSeqId4ProjectArtSL(con: Connection): Long = {
    val pStmt = con.prepareStatement("SELECT HBR_SEQ01.NEXTVAL as projectArtSL_id FROM dual")
    var rs: ResultSet = null
    var projectArtSL_id = 0
    try {
      log.debug("getSeqId4ProjectArtSL() : SELECT HBR_SEQ01.NEXTVAL as projectArtSL_id FROM dual")
      rs = pStmt.executeQuery()
      while (rs.next()) {
        projectArtSL_id = rs.getInt("projectArtSL_id")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getSeqId4ProjectArtSL()  failed:" ,sqlE)
      }
      case e: Exception => {
        log.error("getSeqId4ProjectArtSL()  failed:" ,e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    projectArtSL_id
  } //end of getSeqId4ProjectArtSL

  /** to Called when change period operation is done based on CB_EPORT_ALLOW value in c02_parameter table*/
  def exportToCB(projectId: Long, takeEndDate: Boolean, con: Connection): ListBuffer[HashMap[String, String]] = {
    var pstmt: PreparedStatement = null
    var startDate: Date = null
    var endDate: Date = null
    var rs: ResultSet = null
    var msges: ListBuffer[HashMap[String, String]] = null
    try {
      val pstmt = con.prepareStatement(getProbyId)
      log.debug(" exportToCB => " + getProbyId)
      pstmt.setLong(1, projectId)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        startDate = rs.getDate("validFrom")
        endDate = rs.getDate("validUntil")
      }
      // val today = DateUtil.getCutOffDate()
      if (!DateUtil.isFutureDate(startDate)) {
        startDate = DateUtil.getNextDayDate()
      }
      if (takeEndDate)
        msges = exportProject(projectId, endDate, RootAppConstants.SC_BLOCKINGCODE, con)
      else
        msges = exportProject(projectId, startDate, RootAppConstants.SC_BLOCKINGCODE, con)
    } catch {
      case e: Exception => {
        log.error("Export to CB Opertion Failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    }
    msges
  }
  /** To Called when change period operation is done based on CB_EPORT_ALLOW value in c02_parameter table*/
  def exportProject(projectID: Long, startDate: Date, steeringCode: Long, con: Connection): ListBuffer[HashMap[String, String]] = {
    // The export state
    // At the moment the function for the blocking code could only set the TRUE for export
    // Maybe we have another state for termination of projects
    var poSessionId: BigDecimal = null
    var stmtSetUser: CallableStatement = null
    var stmtSession: CallableStatement = null
    var pstmt: PreparedStatement = null
    var pstmt4NoSession: PreparedStatement = null
    var msges = ListBuffer[HashMap[String, String]]()
    var resSet: ResultSet = null

    try {
      // DEFECT 1048 by HKa, 10.02.2009 
      stmtSetUser = con.prepareCall("{call C21K99.Set_User_Id(?)}")
      stmtSetUser.setString(1, filterEnty.userID)
      stmtSetUser.execute()
      stmtSession = con.prepareCall("{? = call zb300k01.verarbeite_sort_list(?,?,?,?,?,?)}")
      // project id
      stmtSession.setBigDecimal(2, new java.math.BigDecimal(projectID))
      // blocking code
      stmtSession.setBigDecimal(3, new java.math.BigDecimal(steeringCode))
      // begin of project, or date in future
      stmtSession.setDate(4, new java.sql.Date(startDate.getTime()))
      // Result
      stmtSession.registerOutParameter(1, java.sql.Types.DECIMAL)
      // Session ID
      stmtSession.registerOutParameter(5, java.sql.Types.DECIMAL)
      // Error code
      stmtSession.registerOutParameter(6, java.sql.Types.DECIMAL)
      // Error message
      stmtSession.registerOutParameter(7, java.sql.Types.VARCHAR)
      stmtSession.execute()

      val res = stmtSession.getBigDecimal(1)
      poSessionId = stmtSession.getBigDecimal(5)
      val p2 = stmtSession.getBigDecimal(6)
      val p3 = stmtSession.getString(7)
    } catch {
      case e: Exception => {
        log.error("Getting Sessiond Id call failed in Exprot to CB Operation ")
        throw e
      }
    } finally {
      if (stmtSession != null) stmtSession.close()
      if (stmtSetUser != null) stmtSetUser.close()
    }

    try {
      //Query should be called by default!
      // The package also updates the export column in the table zb_project_art_vl_xd to exported
      if (poSessionId != null) {
        pstmt = con.prepareStatement(warsql)
        log.debug(" exportProject Query => " + warsql + " with Session Id " + poSessionId)
        pstmt.setBigDecimal(1, new java.math.BigDecimal(poSessionId.toString()))
        pstmt.setBigDecimal(2, new java.math.BigDecimal(poSessionId.toString()))
        resSet = pstmt.executeQuery()
      } else {
        //result.("No session id was returned ")
        pstmt4NoSession = con.prepareStatement(warsql)
        log.debug(" exportProject Query with out Session Id=> " + warsql)
        pstmt4NoSession.setBigDecimal(1, null)
        pstmt4NoSession.setBigDecimal(2, null)
        resSet = pstmt4NoSession.executeQuery()
        //if messages are returned by package, the message have to be displayed for user
        msges.+=(HashMap("msg_Info" -> ("")))
      }
      //if messages are returned by package, the message have to be displayed for user
      while (resSet.next()) {
        msges.+=(HashMap("param_Msg" -> (resSet.getString("MELDUNG") + "")))
      }
    } catch {
      case e: Exception => {
        log.error("Export Project operation Failed ")
        throw e
      }
    } finally {
      if (pstmt4NoSession != null) pstmt4NoSession.close()
      if (pstmt != null) pstmt.close()
      if (resSet != null) resSet.close()
    }
    msges
  }
  /** To get Project article Sl information based on project Id*/ /*
  def getProArtSl(modalEnty: ProjectEntity, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    var pstmt4Insert: PreparedStatement = null
    var rs: ResultSet = null
    try {
      pstmt = con.prepareStatement(proArtSl)
      log.debug(" getProArtSl of project period=> " + proArtSl)
      pstmt.setLong(1, modalEnty.proId)
      rs = pstmt.executeQuery()
      while (rs.next) {
        pstmt = con.prepareStatement("insert query need to write")
        //Take the date form rs and project Entity
        //Refer 1068 line in project pojo
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getProArtSl() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("getProArtSl() operation is failed")
        result = -1
        throw e
      }
    } finally {
      */
  /** do finally operations */ /*
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of try
    result
  } //end of   
*/

  def findNextSequenceNumberToPassParamList(con: Connection): Long = {
    val pStmt = con.prepareStatement("SELECT HBV_SEQ01.NEXTVAL as id FROM dual")
    var rs: ResultSet = null
    var id = 0
    try {
      log.debug("findNextSequenceNumberToPassParameterList() : SELECT HBV_SEQ01.NEXTVAL as id FROM dual")
      rs = pStmt.executeQuery()
      while (rs.next()) {
        id = rs.getInt("id")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("findNextSequenceNumberToPassParameterList()  failed:" ,sqlE)
      }
      case e: Exception => {
        log.error("findNextSequenceNumberToPassParameterList()  failed:" ,e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    id
  } //end of findNextSequenceNumberToPassParameterList

  /** to get new Sequence Id for insert a new record in project table  */
  def getProject_Id(con: Connection): Long = {
    val pStmt = con.prepareStatement("SELECT haa_seq01.NEXTVAL as project_id FROM dual")
    var rs: ResultSet = null
    var project_id = 0
    try {
      log.debug("getProject_Id() : SELECT haa_seq01.NEXTVAL as project_id FROM dual")
      rs = pStmt.executeQuery()
      while (rs.next()) {
        project_id = rs.getInt("project_id")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getProject_Id()  failed:" ,sqlE)
      }
      case e: Exception => {
        log.error("getProject_Id()  failed:" ,e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    project_id
  } //end of getProject_Id

  /** to get new Sequence Id for insert a new record in project SL table  */
  def getProject_vl_Id(con: Connection): Int = {
    val pStmt = con.prepareStatement("SELECT hay_seq01.NEXTVAL as project_vl_id FROM dual")
    var rs: ResultSet = null
    var project_vl_id = 0
    try {
      log.debug("getProject_vl_Id() : SELECT hay_seq01.NEXTVAL as project_vl_id FROM dual")
      rs = pStmt.executeQuery()
      while (rs.next()) {
        project_vl_id = rs.getInt("project_vl_id")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getProject_vl_Id()  failed:" ,sqlE)
      }
      case e: Exception => {
        log.error("getProject_vl_Id()  failed:" ,e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    project_vl_id
  } //end of getProject_vl_Id

  /**Get EksgId by using puar */
  def getEksgId(puar: Int, con: Connection): Int = {
    val pStmt = con.prepareStatement("select eksg_xd_id from zb_eksg_xd where eksg = ?")
    var rs: ResultSet = null
    var eksgId = 0
    try {
      log.debug("getEksgId() : select eksg_xd_id from zb_eksg_xd where eksg =?")

      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        eksgId = rs.getInt("eksg_xd_id")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getEksgId() operation is  failed:" ,sqlE)
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:" ,e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    eksgId
  } //end of getEksgId

  /**
   * Performs CopyProject1 functionality
   */
  def checkOrderSchemeForProjectCopy(modalEntity: ProjectEntity): (String, ListBuffer[HashMap[String, String]], String) = {
    var stmt: CallableStatement = null
    val con = RootApp.datasource.getConnection()
    /** Get the In Memory Article Information */
    try {
      con.setAutoCommit(false)
      val seqNumber = findNextSequenceNumberToPassParamList(con)

      stmt = con.prepareCall("{? = call ZB200K01.best_sch_fuer_kopie(?,?,?,?,?,?)}")
      log.debug(" checkOrderSchemeForProjectCopy: procedure  {? = call ZB200K01.best_sch_fuer_kopie(?,?,?,?,?,?)} ")
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.DECIMAL) // Return value
      //set Input parameters
      stmt.setLong(2, modalEntity.proId) // projectId
      stmt.setDate(3, DateUtil.toSqlDate(modalEntity.validFrom)) // validFrom
      stmt.setDate(4, DateUtil.toSqlDate(modalEntity.validUntil)) // validUntil
      stmt.setLong(5, getEksgId(modalEntity.puar, con)) // eksgId
      stmt.setLong(6, seqNumber) // seqNumber
      stmt.registerOutParameter(7, java.sql.Types.VARCHAR) // po_errm
      // Execute the procedure call 
      stmt.execute()
      val msg = stmt.getString(7)
      val res = Integer.valueOf(stmt.getInt(1))
      val ordSchemaArticleList = findTemporaryParameter(con, seqNumber)
      deleteTemporaryParameter(con, seqNumber)
      con.commit()
      (msg, ordSchemaArticleList._1, ordSchemaArticleList._2)
    } catch {
      case sqlE: SQLException => {
        log.error("checkOrderSchemeForProjectCopy() operation isfailed")
        throw sqlE
      }
      case e: Exception => {
        log.error("checkOrderSchemeForProjectCopy() operation is failed")
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    } //end of finally
  } //end of checkOrderSchemeForProjectCopy

  /**Get findTemporaryParameter by using seqNumber */
  def findTemporaryParameter(con: Connection, seqNumber: Long): (ListBuffer[HashMap[String, String]], String) = {
    val pStmt = con.prepareStatement(findParameterQuery)
    var rs: ResultSet = null
    val tempList = ListBuffer[HashMap[String, String]]()
    val msgkey = "OrdSchemeChkLstWhileCopy"
    var artWthNoOS = new String()
    try {
      log.debug("findTemporaryParameter() :" + findParameterQuery)
      pStmt.setLong(1, seqNumber)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        artWthNoOS += (rs.getInt("INT_PARAM_1").toString() + ",")
      } //end of while
      if (!artWthNoOS.equals("") && artWthNoOS.size > 0) { tempList.+=(HashMap("artNr" -> artWthNoOS.dropRight(1), "sl" -> RootApp.vl.toString())) }
    } catch {
      case sqlE: SQLException => {
        log.error("findTemporaryParameter() operation is  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("findTemporaryParameter() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    (tempList, msgkey)
  } //end of findTemporaryParameter

  /**Get findArticlesInAssingnedProject by using seqNumber */
  def findArticlesInAssingnedProject(con: Connection, newProjectId: Long, modalEntity: ProjectEntity): (ListBuffer[HashMap[String, String]], String) = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val tempList = ListBuffer[HashMap[String, String]]()
    val msgkey = "AssignedArticlesChkLstWhileCopy"
    try {
      val queryString = findAssignedArticlesQuery + filterEnty.getOuterClause(newProjectId) + findAssignedArticlesInnerQuery + filterEnty.getInnerClause(modalEntity, newProjectId)
      log.debug("findArticlesInAssingnedProject() :" + queryString)

      pStmt = con.prepareStatement(queryString.toString())
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val params = HashMap("artNr" -> rs.getInt("art_nr").toString(), "ProjName" -> rs.getString("projekt_name").toString())
        tempList.+=(params)
      } //end of while   
    } catch {
      case sqlE: SQLException => {
        log.error("findTemporaryParameter() operation is  failed:")
        throw sqlE
      }
      case e: Exception => {
        log.error("findTemporaryParameter() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    (tempList, msgkey)
  } //end of findArticlesInAssingnedProject

  /**Get deleteTemporaryParameter by using seqNumber */
  def deleteTemporaryParameter(con: Connection, seqNumber: Long) = {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement("delete from ZB_T_TEMP_PARAMETER t where t.PARAMETER_ID = ?")
      log.debug("deleteTemporaryParameter() : delete from ZB_T_TEMP_PARAMETER t where t.PARAMETER_ID = ")
      pStmt.setLong(1, seqNumber)
      pStmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("deleteTemporaryParameter() operation is  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("deleteTemporaryParameter() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } //end of deleteTemporaryParameter

  /**
   * Performs UpdateProject Status functionality
   */
  def getUpdateStatus() = {
    var stmt: CallableStatement = null
    val con = RootApp.datasource.getConnection()
    /** Get the Project Status Information */
    try {
      con.setAutoCommit(false)
      log.debug("Start updateStatus ...")
      stmt = con.prepareCall("{call ZB200K00.projekt_status()}")
      log.debug("UpdateStatus: procedure {call ZB200K00.projekt_status()}")
      // Execute the procedure call
      stmt.execute()
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("UpdateStatus() operation isfailed")
        con.rollback()
        throw sqlE
      }
      case e: Exception => {
        log.error("UpdateStatus() operation is failed")
        con.rollback()
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    } //end of finally
  } //end of getUpdateStatus

  /**
   * To find project type in String value
   */
  def findProjectTypeName(proType: Int): String = {
    val st = proType match {
      case 0 => RootAppConstants.PRO_BBXD
      case 1 => RootAppConstants.PRO_BBXDAUTO
      case 2 => RootAppConstants.PRO_STAS
      
      //18.1.000 DSD via buyers Demand NEW ASSORTMENT TYPE's
       case 3 => RootAppConstants.PRO_BBXDDSD
      case 4 => RootAppConstants.PRO_DSD
      case _ => "No Matching type"
    }
    st
  }

  /**
   * To find project type in String value
   */
  def findProjectTypeId(proType: String): Int = {
    val st = proType match {
      case RootAppConstants.PRO_BBXD => 0
      case RootAppConstants.PRO_BBXDAUTO => 1
      case RootAppConstants.PRO_STAS => 2
      
      //18.1.000 DSD via buyers Demand NEW ASSORTMENT TYPE's
      case RootAppConstants.PRO_BBXDDSD => 3
      case RootAppConstants.PRO_DSD => 4
      case _ => -1
    }
    st
  }

  /** Get the project based on project Name, search from Entities */
  def isExistingProjectName(entities: ListBuffer[ProjectEntity]): Boolean = {
    /** Apply article description filter, on master list */
    val proName = filterEnty.proName
    var isNameFound = false
    if (proName != null && proName.trim() != "") {
      var optSelEnty: Option[ProjectEntity] = None
      /** Wild card search */
      if (proName.trim().startsWith("%") && proName.trim().endsWith("%")) {
        val resnameCriteria = proName.replaceAll("%", "")
        optSelEnty = entities.filter(_.proName.trim().toLowerCase.contains(resnameCriteria.trim().toLowerCase)).headOption
      } else if (proName.trim().startsWith("%")) {
        val resnameCriteria = proName.replaceAll("%", "")
        optSelEnty = entities.filter(_.proName.trim().toLowerCase.endsWith(resnameCriteria.trim().toLowerCase)).headOption
      } else if (proName.trim().endsWith("%")) {
        val resnameCriteria = proName.replaceAll("%", "")
        optSelEnty = entities.filter(_.proName.trim().toLowerCase.startsWith(resnameCriteria.trim().toLowerCase)).headOption
      } else {
        optSelEnty = entities.filter(_.proName.trim.toLowerCase.contains(proName.trim().toLowerCase)).headOption
      } // end of else 
      optSelEnty match { case Some(x) => { optSelEnty.get.isSelectedRow_=(true); isNameFound = true }; case _ => /* Nothing to do */ }
    } // end of "proName" null check
    isNameFound
  } //end of isExistingProjectName

  /** Selected the project based on selDay, search from Entities */
  def isExistingSelDate(entities: ListBuffer[ProjectEntity]) = {
    val selDay = DateUtil.toSqlDate(filterEnty.selDay)
    var isDateFound = false
    if (selDay != null) {
      val optSelEnty = entities.filter(ele => ele.validFrom.compareTo(selDay) == 0 || ele.validUntil.compareTo(selDay) == 0).headOption
      optSelEnty match { case Some(x) => { optSelEnty.get.isSelectedRow_=(true); isDateFound = true } case _ => /* Nothing to do */ }
    }
    isDateFound
  } //end of isExistingSelDate

  /** Change the status in zb_t_export_steuerung_xd */
  def exportProject(projectId: Long): Int = {
    var result = 1
    val con = RootApp.datasource.getConnection()
    var pstm: PreparedStatement = null
    try {
      
      log.info("exportProject query in Project screen" + updateStatusInSteerungXdQry)
      pstm = con.prepareStatement(updateStatusInSteerungXdQry)
      pstm.setInt(1, RootAppConstants.EXPORTCONTROL_STATUS_PREPARED)
      pstm.setString(2, trimmedUserId) //modified user
      pstm.setLong(3, projectId)
      pstm.setInt(4, RootAppConstants.EXPORTCONTROL_STATUS_WAITING)

      pstm.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("exportProject() SQL operation is failed ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("exportProject() operation is failed ")
        result = -1
        throw e
      }
    } finally {
      if (pstm != null) pstm.close()
      if (con != null) con.close()
    }
    result
  }
 def checkIsExportAllowed(flag:Boolean,proId:Long){
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    try {
      var value=if(flag) 1 else 0
      pstmt = con.prepareStatement("update zb_projekte_xd set is_auto_exp_allowed=? where projekt_xd_id=?") 
      pstmt.setInt(1,value)
      pstmt.setLong(2,proId)
          pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("exportProject() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("exportProject() operation is failed ")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
  
  }
  
    def cot1IsExportAllowed(cot:String,proId:Long){
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement("update zb_projekte_xd set PORT1=? where projekt_xd_id=?") 
      pstmt.setString(1,cot)
      pstmt.setLong(2,proId)
      pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("exportProject() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("exportProject() operation is failed ")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
  
  }
    
   // 
   def cot2IsExportAllowed(cot:String,proId:Long){
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement("update zb_projekte_xd set PORT2=? where projekt_xd_id=?") 
      pstmt.setString(1,cot)
      pstmt.setLong(2,proId)
          pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("exportProject() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("exportProject() operation is failed ")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
  
  }

  /**
   * Query tO get Parameter List
   */
  val findParameterQuery = """
           select distinct    
           t.INT_PARAM_1, 
           t.INT_PARAM_2, 
           t.INT_PARAM_3, 
           t.INT_PARAM_4, 
           t.DAT_PARAM_1, 
           t.DAT_PARAM_2, 
           t.VARCHAR_PARAM_1, 
           t.DAT_PARAM_3 
           from ZB_T_TEMP_PARAMETER t 
           where t.PARAMETER_ID = ? 
           group by 
           ( t.INT_PARAM_1, 
           t.INT_PARAM_2, 
           t.INT_PARAM_3, 
           t.INT_PARAM_4, 
           t.DAT_PARAM_1, 
           t.DAT_PARAM_2,t.DAT_PARAM_3, 
           t.VARCHAR_PARAM_1)
             """

  /**
   * Query to get already assigned Articles in another project
   */
  val findAssignedArticlesQuery = """
          SELECT hab.art_nr, hab.var, hab.gebi_nr, p2.projekt_name 
                  FROM zb_projektartikel_xd hab, ma_ww_dat maj, zb_projekte_xd p2 
                  where hab.art_nr = maj.art_nr  
                  AND p2.projekt_xd_id = hab.projekt_xd_id
            """
  /**
   * Query to get already assigned Articles in another project
   */
  val findAssignedArticlesInnerQuery = """
           AND (hab.art_nr, hab.var, hab.gebi_nr)   
                  in (SELECT pa.art_nr, pa.var, pa.gebi_nr 
                  FROM  zb_projektartikel_xd pa,zb_projekte_xd p
            where p.projekt_xd_id = pa.projekt_xd_id
            """
  /**
   * Query tO edit project details
   */
  val projectEditIfPeriodChangedQuery = """ 
            update zb_projekte_xd set projekt_name   = ?
                          , zeitr_bis      = ?
                          , kz_feiertag_pruefung        = ?
                          , aend_pers_nr              = ?
                          , letz_aend_dat         = ?
                          , kz_sortiment_typ          = ?  
                                                , is_split_allowed          = ? 
                                                  
                          ,PORT1              =?
                          , PORT2            =?
                          ,COT1 =?
                          ,COT2 =?
                          
                          ,is_auto_exp_allowed         =?
                          ,moqPercentage =?
                          ,SQSBOXES     =?
                          ,SQSDMS       =?
                          ,SQSSB        =?
                          ,AUTOEXP_PORT1_STATUS =?
                          ,AUTOEXP_PORT2_STATUS=?
                          ,PUSH_THROUGH=?
                          ,WS_EXPORT=?
            where  1          = 1 
            and  projekt_xd_id      = ? 
 
                        
            """

  /**
   * Query tO edit project details
   */
  val projectEditIfPeriodNotChangedQuery = """ 
            update zb_projekte_xd set projekt_name   = ?
                          , kz_feiertag_pruefung        = ?
                          , aend_pers_nr              = ?
                          , letz_aend_dat         = ?
                          , kz_sortiment_typ          = ?  
                                                , is_split_allowed          = ?
                                                 ,PORT1              =?
                          , PORT2            =?
                          ,COT1 =?
                          ,COT2 =?
                          
                          ,is_auto_exp_allowed         =?
                          ,moqPercentage=?
                          ,SQSBOXES=?
                          ,SQSDMS=?
                          ,SQSSB=?
                          ,AUTOEXP_PORT1_STATUS =?
                          ,AUTOEXP_PORT2_STATUS =?
                          ,PUSH_THROUGH=?
                          ,WS_EXPORT=?
   
            where  1          = 1 
            and  projekt_xd_id      = ? 
                        
            """
  /**
   * Query tO insert new project into zb_projekte_xd
   */
  val insertPro_XD_Query = """
              insert into zb_projekte_xd 
                (
              PROJEKT_XD_ID
              ,projekt_name
              ,STATUS
              ,zeitr_von
              ,zeitr_bis
              ,einkaeufer_id
              ,kz_feiertag_pruefung
              ,eksg_xd_id
              ,erst_pers_nr
              ,erst_dat
              ,aend_pers_nr
              ,letz_aend_dat
              ,kz_sortiment_typ
                        ,IS_SPLIT_ALLOWED
                         ,PORT1
                        ,PORT2
                        ,COT1
                        ,COT2
                        ,is_auto_exp_allowed
                        ,moqPercentage
                        ,SQSBOXES
                        ,SQSDMS
                        ,SQSSB
                        ,AUTOEXP_PORT1_STATUS
                        ,AUTOEXP_PORT2_STATUS
                        ,PUSH_THROUGH
                        ,WS_EXPORT    
              )  
              values (
                  ?  --project_xd_id_seqid
                   ,?  --project name
                           ,?  --project status
                   ,?  --valid from
                           ,?  --valid until
                   ,?  -- responisble CB
                   ,?  --holday approval
                   ,?  --puar_xd_id
                   ,?  --CreatedPerson
                   ,?  --creation date 
                   ,?  --last modified person
                   ,?  --LastModified date
                   ,?  -- project typr
                               ,?  --isSplitAllowed 
                                ,? --PORT1
                               ,? --PORT2
                               ,? --COT1
                               ,? --COT2
                             ,?--moqPercentage
                             ,?--sqsboxes
                             ,?--sqsmax
                             ,?--sqsSB
                              ,? --is_auto_exp_allowed
                   ,?-- 0
                   ,?-- 0
                   ,? -- push_through
                   ,? -- WS_EXPORT
                     )                    """
  /**
   * Query tO insert new project into zb_projekte_vl_xd
   */
  val insertPro_VL_XD_Query = """
              insert into zb_projekte_vl_xd 
                (
              projekt_vl_xd_id
              ,PROJEKT_XD_ID
              ,vl_id
              ,erst_pers_nr
              ,erst_dat
              ,aend_pers_nr
              ,letz_aend_dat
              )  
              values (
                  ?  --projekt_vl_xd_id_seqid
                   ,?  --projekt_xd_id
                           ,?  -- sales line ID
                   ,?  --CreatedPerson
                   ,?  --creation date 
                   ,?  --last modified person
                   ,?  --LastModified date
                     )
                        """

  /**
   * Query tO get MOQ and FACTOR for the  article and Supplier
   */
    /* ALTER TABLE zb_projekte_xd
ADD (best_ende_zeit1 VARCHAR2(5 CHAR),best_ende_zeit2 VARCHAR2(5 CHAR),is_auto_exp_allowed  NUMBER(1));
   */
  /*val projectQuery = """
                 SELECT 
                    pro.projekt_name as proName,
                    TRUNC(pro.zeitr_von) as validFrom,
                    TRUNC(pro.zeitr_bis) as validUntil,
                    pro.status as status,
                    pro.kz_feiertag_pruefung as holiday,
                                  pro.is_split_allowed as isSplitAllowed,
                    pro.kz_sortiment_typ as proType,
                    eksg.eksg as puar,
                    pro.projekt_xd_id as proId,
                    proVl.projekt_vl_xd_id as proVl,
                    eksg.HOLD_MDLS_EXP as expAllow,
                     pro.PORT1 as portTime1,
                    pro.PORT2 as portTime2,
                    pro.COT1 as COT1,
                    pro.COT2 as COT2,
            
                    pro.is_auto_exp_allowed as isAutoExpAllowed,
                    pro.AUTOEXP_PORT1_STATUS as AUTOEXP_PORT1_STATUS,
                    pro.AUTOEXP_PORT2_STATUS as AUTOEXP_PORT2_STATUS
            
                  FROM 
                  zb_projekte_xd  pro ,
                  zb_eksg_xd eksg,
                  zb_projekte_vl_XD proVl
                  where 1=1
                  and eksg.eksg_xd_id=pro.eksg_xd_id
                  and pro.projekt_xd_id=proVl.projekt_xd_id
              """
*/
    
    
    val projectQuery = """SELECT distinct
    pro.projekt_name as proName,
    TRUNC(pro.zeitr_von) as validFrom,
    TRUNC(pro.zeitr_bis) as validUntil,
    pro.status as status,
    pro.kz_feiertag_pruefung as holiday,
                  pro.is_split_allowed as isSplitAllowed,
    pro.kz_sortiment_typ as proType,
    eksg.eksg as puar,
    pro.projekt_xd_id as proId,
    proVl.projekt_vl_xd_id as proVl,
    EKSG.HOLD_MDLS_EXP as EXPALLOW,
    PRO.PORT1 as PORTTIME1,
    PRO.PORT2 as PORTTIME2,
    PRO.COT1 as COT1,
    PRO.COT2 as COT2
    , EKSG1.PORT1 as EKSGPort1
    , EKSG1.PORT2 as eksgPort2
    ,EKSG1.BEST_ENDE_ZEIT1 as puarcot1
    ,eksg1.best_ende_zeit2 as puarcot2,
    pro.is_auto_exp_allowed as isAutoExpAllowed,
    pro.moqPercentage as moqPercentage,
    pro.SQSBOXES as SQSBOXES,
    pro.SQSDMS  as SQSDMS,
    pro.SQSSB as  SQSSB,
    pro.AUTOEXP_PORT1_STATUS as AUTOEXP_PORT1_STATUS,
    pro.AUTOEXP_PORT2_STATUS as AUTOEXP_PORT2_STATUS,
    pro.PUSH_THROUGH PUSH_THROUGH,
    pro.WS_EXPORT as WS_EXPORT
  FROM 
  zb_projekte_xd  pro ,
  zb_eksg_xd eksg,
  ZB_PROJEKTE_VL_XD PROVL,
  zb_eksg_best_ende_xd eksg1
  where 1=1
  and EKSG.EKSG_XD_ID=PRO.EKSG_XD_ID
  and PRO.PROJEKT_XD_ID=PROVL.PROJEKT_XD_ID
  and EKSG.EKSG_XD_ID = EKSG1.EKSG_XD_ID
  and EKSG1.HIER_LFD_MARKT is null """
  /**
   * Query tO delete project articles saleslines
   */
  val delProjectArtVl = """ 
                delete ZB_PROJEKT_ART_VL_XD pasl where pasl.PROJEKTARTIKEL_XD_ID 
                in 
                (select pa.PROJEKTARTIKEL_XD_ID from ZB_PROJEKTARTIKEL_XD pa where pa.PROJEKT_XD_ID = ?)
      
                  """

  /**
   * Query tO delete project articles
   */
  val delProjectArt = """
                delete ZB_PROJEKTARTIKEL_XD pa where pa.PROJEKT_XD_ID = ?
      
                """
  /**
   * Query tO delete project saleslines
   */
  val delProjectVl = """
                delete ZB_PROJEKTE_VL_XD pvl where pvl.PROJEKT_XD_ID = ?
      
                 """

  /**
   * Query tO delete project
   */
  val delProject = """ 
                delete From ZB_PROJEKTE_XD p where p.PROJEKT_XD_ID = ?
      
               """

  val afterChngPeriodQry = """
                    UPDATE zb_projekt_art_vl_xd avl 
                  SET avl.gueltig_bis = ? , avl.export_kz = 0
                  WHERE TRUNC(avl.gueltig_bis) < TRUNC(?)
                  AND (  
                    (TRUNC(avl.gueltig_ab) >= TRUNC(SYSDATE)) --upgrade all article(s) (sl) in the future (eg newly added ones)
                      OR (TRUNC(SYSDATE) BETWEEN TRUNC(avl.gueltig_ab) AND TRUNC(avl.gueltig_bis) AND TRUNC(avl.gueltig_bis) <> TRUNC(SYSDATE))  --upgrade currently valid ones but they shall not end today (possible deleted ones)          
                      OR (TRUNC(SYSDATE) BETWEEN TRUNC(avl.gueltig_ab) AND TRUNC(avl.gueltig_bis) AND TRUNC(avl.gueltig_bis) = TRUNC(?))  --upgrade currently valid ones which end today but only if project ends also on the same day (then those article(s) (sl) shall be upgraded)         
                    ) 
                  AND avl.export_kz <> 2
                  AND avl.projektartikel_xd_id IN
                          ( SELECT a.projektartikel_xd_id
                            FROM zb_projektartikel_xd a
                            WHERE a.projekt_xd_id = ?
                            AND TRUNC(a.gueltig_bis) < TRUNC(?)
                            AND TRUNC(a.gueltig_bis) >= TRUNC(?) )  
         
                        """

  val beforeChngPeriodQry = """
                UPDATE zb_projekt_art_vl_xd avl
              SET avl.gueltig_bis = ?, avl.export_kz = 0
              WHERE
              TRUNC(avl.gueltig_bis) > TRUNC(?) --should be enough, as schedule cannot be smaller than today and thus terminated are not upgraded
                AND avl.export_kz <> 2
              AND avl.projektartikel_xd_id IN
              (SELECT a.projektartikel_xd_id
                FROM zb_projektartikel_xd a
                WHERE a.projekt_xd_id = ?
                AND TRUNC(a.gueltig_bis) > TRUNC(?) )
      
                """

  val updateProArt = """
                UPDATE zb_projektartikel_xd proArt SET proArt.gueltig_bis = ?
              WHERE
              TRUNC(proArt.gueltig_bis) != TRUNC(?)
              AND (
                (TRUNC(proArt.gueltig_ab) >= TRUNC(SYSDATE))  -- upgrade all articles in the future (e.g. newly added ones)
                  OR (TRUNC(SYSDATE) BETWEEN TRUNC(proArt.gueltig_ab) AND TRUNC(proArt.gueltig_bis) AND TRUNC(SYSDATE) != TRUNC(proArt.gueltig_bis))  -- upgrade currently valid ones but they shall not end today (possible deleted ones!)         
                  OR (TRUNC(SYSDATE) BETWEEN TRUNC(proArt.gueltig_ab) AND TRUNC(proArt.gueltig_bis) AND TRUNC(proArt.gueltig_bis) = TRUNC(?))  -- upgrade currently valid ones which end today but only if project ends also on the same day (then those articles shall be upgraded!)         
                )   
              AND proArt.projekt_xd_id = ?
      
                """

  def updateProArtsByIds(ids: String) = """
                UPDATE zb_projektartikel_xd proArt SET proArt.gueltig_bis = ?
              WHERE 1=1
              AND proArt.projektartikel_xd_id in (""" + ids + """)
                """

  val warsql = """
                  select MELDUNG from MA_T_MA575F00 where session_id  = ? 
                          union 
                  select error_text MELDUNG from ZB_T_EXPORTFEHLER 
                    where session_id =  ?
                        and   error_text is not null 
              """

  val proArt4OtherPro = """ 
                  SELECT DISTINCT pa1.art_nr, pa1.var, pa1.gebi_nr, pa1.gueltig_ab, pa1.gueltig_bis, p1.projekt_name
                FROM 
                  zb_projektartikel_xd pa1, 
                        zb_projektartikel_xd pa2 , 
                        zb_projekte_xd p1 , 
                        zb_projekte_xd p2
                WHERE  1=1
                AND pa1.PROJEKT_XD_ID=p1.PROJEKT_XD_ID
                AND pa2.PROJEKT_XD_ID=p2.PROJEKT_XD_ID 
                AND p1.projekt_xd_id != p2.projekt_xd_id
                AND p2.projekt_xd_id = ?
                AND pa2.art_nr = pa1.art_nr
                AND pa2.var = pa1.var
                AND pa2.gebi_nr = pa1.gebi_nr
              AND pa2.gueltig_bis = p2.zeitr_bis
                AND (TRUNC(?) BETWEEN pa1.gueltig_ab AND pa1.gueltig_bis
                OR TRUNC(?) BETWEEN pa1.gueltig_ab AND pa1.gueltig_bis
                OR (TRUNC(?) <= pa1.gueltig_ab AND TRUNC(?) >= pa1.gueltig_bis))
                ORDER BY pa1.art_nr, pa1.var, pa1.gebi_nr, pa1.gueltig_ab, pa1.gueltig_bis
      
                   """
  val openPreOrd4Pro = """
                  SELECT MAX(stock.liefer_dat) as dat
              FROM 
                  zb_bestellung stock, 
                  zb_projekte_xd proj, 
                  zb_projekte_vl_xd proj_vl
              WHERE 
              stock.bestell_status = 'EXP'
              AND stock.bestell_typ = 'STOC'
                AND stock.projekt_vl_xd_id = proj_vl.projekt_vl_xd_id
                AND proj.projekt_xd_id = proj_vl.projekt_xd_id
                AND proj.projekt_xd_id = ?
                AND stock.liefer_dat > TRUNC(?)
      
                """
  val proArtSl = """
            SELECT pavl.projektartikel_xd_id,pavl.projekt_vl_xd_id FROM 
              ZB_PROJEKT_ART_VL_XD pavl
              ,zb_projektartikel_xd pa
              WHERE 1=1
              and pavl.projektartikel_xd_id = pa.projektartikel_xd_id
              and pa.projekt_xd_id = ?
    
            """

  val getProbyId = """
                select pro.zeitr_von as validFrom,pro.zeitr_bis as validUntil from zb_projekte_xd pro
                 where 1=1
                 and pro.projekt_xd_id =?
    
               """

  val checkProIfOSExistQry = """
                SELECT DISTINCT osa.art_nr, osa.gebi_nr, osa.var, os.gueltig_ab, os.gueltig_bis
                                 FROM ZB_BEST_SCHEMA_ART_VL_XD osartvl, 
                                                 ZB_PROJEKT_ART_VL_XD partvl,
                                 ZB_BEST_SCHEMA_ARTIKEL_XD osa,
                                 ZB_BEST_SCHEMA_XD os,
                                 zb_projektartikel_xd pa,
                                 zb_projekte_xd p ,
                                                ZB_BEST_SCHEMA_grp_xd osgrp,
                                                zb_best_schema_grp_vl_xd grsl
                                 WHERE 1=1
                                 and osa.art_nr = pa.art_nr
                                 and osa.var = pa.var
                                 and osa.gebi_nr = pa.gebi_nr
                                 and osgrp.best_schema_grp_xd_id = grsl.best_schema_grp_xd_id
                   and osgrp.best_schema_grp_xd_id = os.best_schema_grp_xd_id  
                                 and osartvl.best_schema_grp_vl_xd_id= grsl.best_schema_grp_vl_xd_id
                   and osartvl.best_schema_artikel_xd_id= osa.best_schema_artikel_xd_id
                                 and p.projekt_xd_id = ?
                                 and pa.projekt_xd_id = p.projekt_xd_id 
                                 and partvl.projektartikel_xd_id=pa.projektartikel_xd_id
                                 and (trunc(?) BETWEEN os.gueltig_ab and os.gueltig_bis
                                 OR trunc(?) BETWEEN os.gueltig_ab and os.gueltig_bis
                                 OR (trunc(?) <= os.gueltig_ab and trunc(?) >= os.gueltig_bis))
                                 ORDER BY osa.art_nr, osa.gebi_nr, osa.var, os.gueltig_ab, os.gueltig_bis
                  
                 """

  val checkProIfOSNotExistQry = """ 
                    SELECT DISTINCT pa.art_nr, pa.var, pa.gebi_nr
                                                 FROM zb_projektartikel_xd pa
                                                  ,zb_projekte_xd p
                                                 WHERE 1=1
                                                 and pa.projekt_xd_id = p.projekt_xd_id
                                                 and p.projekt_xd_id = ?
                                                 ORDER BY pa.art_nr, pa.var, pa.gebi_nr
                  """

  val getProArtSlInfoQuery = """
        select  pasl.projekt_art_vl_xd_id as proArtSlId,
          pa.gueltig_ab as validFrom,
            pa.gueltig_bis as validTo,
          pasl.projektartikel_xd_id as proArtId, 
          pasl.projekt_vl_xd_id as proSlID 
          from 
          ZB_PROJEKT_ART_VL_XD pasl,
          ZB_PROJEKTARTIKEL_XD pa
          where pasl.projektartikel_xd_id = pa.projektartikel_xd_id
          and trunc(pa.gueltig_bis) > trunc(?) 
                and trunc(pa.gueltig_ab) <= trunc(sysdate+1)
          and pasl.export_kz <> 2 --deleting articels are not consider
          and pa.projekt_xd_id = ?
      
      """

  val insertProArt_VL_XD_Query = """
              insert into zb_projekt_art_vl_xd 
                (
               projekt_art_vl_xd_id
              ,gueltig_ab
              ,gueltig_bis
              ,export_kz
              ,projektartikel_xd_id
              ,projekt_vl_xd_id
              ,erst_pers_nr
                    ,erst_dat
                    ,aend_pers_nr
                    ,letz_aend_dat
              ) 
                    values (
                  ?  --projectart_vl_xd_id_seqid
                   ,?  --valid from
                           ,?  --valid until
                           ,?  --export kz
                   ,?  --project article id
                           ,?  --project sales line id
                   ,?  --CreatedPerson
                   ,?  --creation date 
                   ,?  --last modified person
                   ,?  --LastModified date
                     )
                        """
  val updateStatusInSteerungXdQry = """update zb_t_export_steuerung_xd set status = ?, aend_pers_nr =?, letz_aend_dat = sysdate where project_xd_id = ? and bestell_dat = trunc(sysdate) and status = ? and exp_typ = 4"""

} //end of ProjectGlue

@serializable
case class TempProjectInfoEntity(
  var proArtSlId: Long,
  var proArtId: Long,
  var proSlId: Long,
  var validFrom: Date,
  var validTo: Date) {
}//end of TempProjectInfoEntity