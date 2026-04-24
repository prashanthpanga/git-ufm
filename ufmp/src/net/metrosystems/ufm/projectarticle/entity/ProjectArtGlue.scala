package net.metrosystems.ufm.projectarticle.entity

import java.sql.CallableStatement
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.util.Date
import scala.annotation.implicitNotFound
import scala.annotation.serializable
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import scala.math.BigDecimal.javaBigDecimal2bigDecimal
import scala.util.control.Breaks.break
import scala.util.control.Breaks.breakable
import net.metrosystems.ufm.common.util.ArticleAdditionalInfoUtil
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.project.entity.ProjectEntity
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import java.sql.Types
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity

@serializable
class ProjectArtGlue(filterEnty: ProjectArtSelFilterEntity) extends DBGlue[ProjectArtEntity] {

  log.debug("call Project Article Glue")

  def defaultMapping = (rs: ResultSet) =>{ 
    val enty = ProjectArtEntity(
    rs.getString("sortNo"),
    rs.getInt("artNo"),
    rs.getInt("var"),
    rs.getInt("gebiNo"),
    rs.getString("artDesc"),
    rs.getString("artSort"),
    rs.getString("artSize"),
    rs.getString("info"),
    rs.getInt("bcCurrent"),
    rs.getString("promotion"),
    rs.getLong("proArtSl"),
    rs.getLong("proArtId"),
    rs.getDate("validFrom"),
    rs.getDate("validTo"),
    rs.getLong("proSl"))
    enty.old_status_ibcDate= rs.getTimestamp("letz_aend_dat_ibc")
    if(rs.getInt("ibc_kz") == 1){
      enty.isClosed = true
      enty.old_status_isClosed = true 
    }else{
      enty.isClosed = false
      enty.old_status_isClosed = false
    }
    enty
  }
  
  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: ProjectArtEntity) = {}
  def update(entity: ProjectArtEntity) = {}
  def loadAll = _load("", Nil)

  val trimmedUserId = UFMUtils.trim(filterEnty.userID, 12)
  lazy val proEnty = findProInfoById(filterEnty.proId)
  lazy val puarId = getEksgId(filterEnty.puar)

  /** getting all project article entites*/
  def getprojectArtEntities(): ListBuffer[ProjectArtEntity] = {
    log.debug("getprojectArtEntities() is called...")
    val con = RootApp.datasource.getConnection()
    var proArtEntities = ListBuffer[ProjectArtEntity]()
    try {
      con.setAutoCommit(false)
      proArtEntities = findProjectArtilceList(con)
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("getprojectArtEntities is failed",sqlE)
        log.error(sqlE.getMessage(),sqlE)
        throw sqlE
      }
      case th: Exception => {
        log.error("getprojectArtEntities is failed",th)
        log.error(th.getMessage(),th)
        throw th
      }
     } finally {
      if (con != null) con.close()
    }
    proArtEntities
  } //end of getprojectArtEntities

  /**Get Articles based on project status */
  def findProjectArtilceList(con: Connection): ListBuffer[ProjectArtEntity] = {
    var result = ListBuffer[ProjectArtEntity]()
    var projectArticleQuery = new StringBuffer
    try {

      if (proEnty.status == RootAppConstants.CLOSED) {
        projectArticleQuery = projectArtQuery("pa.gueltig_bis", "pro.zeitr_bis", false)
      } else {
        if (proEnty.validFrom.after(DateUtil.today)) {
          projectArticleQuery = projectArtQuery("pro.zeitr_von", "sysdate", false)

        } else {
          projectArticleQuery = projectArtQuery("sysdate", "sysdate", true)
        }
      }
      val getProjectArtQuery = projectArticleQuery + filterEnty.getWhereClause().toString() + projectArtQueryOrderBy
      log.debug("findProjectArtList using project id:" + getProjectArtQuery)
      val params = ListBuffer[Any]()
      params.+=(filterEnty.proId)
       if(filterEnty.intradayType == "All" || filterEnty.intradayType == null || filterEnty.intradayType == "")
      {params.+=(null) 
       params.+=(null)}
      if(filterEnty.intradayType == "Yes" )
      {params.+=(1) 
       params.+=(1)}
      if(filterEnty.intradayType == "No"  )
      { params.+=(0)
        params.+=(0)}
      params.+=(filterEnty.proId)
      result = result.++=(_load(getProjectArtQuery, params.toList))

      if (!result.isEmpty) {
        val tempList = ListBuffer[ProjectArtEntity]()
        // val proArtMap = result.groupBy(_.proArtId)

        var srNo = 1
        result.groupBy(_.proArtId).foreach(ele => {
          val eleList = ele._2.filter(pro => (pro.bcCurrent == 0 | pro.bcCurrent == 1))
          val resEntity = if (eleList.size > 0) eleList.head else ele._2.head
          resEntity.bcSet = if (resEntity.bcCurrent == 1) true else false
          setProArtStatus(resEntity, proEnty)
          tempList.+=(resEntity)
        })
        /*1EGT151323 - ES MCC UFM Online article description*/
        ArticleAdditionalInfoUtil.setProjectArtAddlInfo(tempList, proEnty, con)
        result.clear
        result.++=(tempList.sortBy(ele => ((if (ele.sortNo == null) "999999" else ele.sortNo), ele.artNo)))
        result.foreach(el => { el.srNo_=(srNo); srNo += 1 })
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getprojectArtEntities is failed",sqlE)
        log.error(sqlE.getMessage(),sqlE)
        throw sqlE
      }
      case th: Throwable => {
        log.error("getprojectArtEntities is failed",th)
         log.error(th.getMessage(),th)
       throw th
      }
      case e: Exception => {
        log.error("getprojectArtEntities is failed",e)
        log.error(e.getMessage(),e)
        throw e
      }
    }
    result
  } //end of findProjectList

  /** This method set export_kz = 1 in project_Art_Sl table*/
  def exportToCB(projectId: Long, takeEndDate: Boolean): (ListBuffer[HashMap[String, String]], String) = {
    log.debug(" exportToCB function called......")
    var pstmt: PreparedStatement = null
    var startDate: Date = proEnty.validFrom
    var endDate: Date = proEnty.validUntil
    var rs: ResultSet = null
    val con = RootApp.datasource.getConnection()
    val msgkey = "COMMON_EXPORT_KEY"
    var msges = ListBuffer[HashMap[String, String]]()
    try {
      val today = DateUtil.getCutOffDate()
      if (DateUtil.before(startDate, today) || DateUtil.isSameDay(startDate, today)) {
        startDate = DateUtil.getNextDayDate()
      }
      if (takeEndDate)
        msges = exportProject(projectId, endDate, RootAppConstants.SC_BLOCKINGCODE, con)
      else
        msges = exportProject(projectId, startDate, RootAppConstants.SC_BLOCKINGCODE, con)
    } catch {
      case e: Exception => {
        log.error("Export to CB Opertion Failed",e)
        log.error(e.getMessage(),e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
    (msges, msgkey)
  } // end of exportToCB

  /** This method set export_kz = 1 in project_Art_Sl table*/
  def exportProject(projectID: Long, startDate: Date, steeringCode: Long, con: Connection): ListBuffer[HashMap[String, String]] = {
    log.debug(" exportProject function called......")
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
        log.error("Getting Sessiond Id call failed in Exprot to CB Operation ",e)
        log.error(e.getMessage(),e)
        throw e
      }
    } finally {
      if (stmtSession != null) stmtSession.close()
      if (stmtSetUser != null) stmtSetUser.close()
    }
    try {
      //Query should be called by default!
      // The package also updates the export column in the table zb_projekt_art_vl_xd to exported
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
        log.error("Export Project operation Failed ",e)
        log.error(e.getMessage(),e)
        throw e
      }
    } finally {
      if (pstmt4NoSession != null) pstmt4NoSession.close()
      if (pstmt != null) pstmt.close()
      if (resSet != null) resSet.close()
    }
    msges
  }

  /** Deleting the selected Articles from the project */
  def deleteProArticleList(proArtEntites: ListBuffer[ProjectArtEntity]): (Int, ListBuffer[HashMap[String, String]], String) = {
    log.debug("deleteProArticleList() called...")
    var result = 0
    val messages = ListBuffer[HashMap[String, String]]()
    val mesgKey = "COMMON_DELETEMesg_KEY"
    val con = RootApp.datasource.getConnection()
    try {
      con.setAutoCommit(false)
      proArtEntites.foreach(ele => {
        if (ele.proArtId != 0) {
          if (RootAppConstants.TERMINATION_STATE_TO_BE_DELETED.equals(ele.terminationState)) {
            messages.+=(HashMap("artNr" -> (ele.artNo + "")))
            result = 1
          } else {
            val preOrdsInfo = findOrdDayOpenPreOrdForProArt(ele.proArtId, DateUtil.today, con)
            if (preOrdsInfo._1 >= 0 && !preOrdsInfo._2.toString.trim.equals("")) {
              messages.+=(HashMap("artNr" -> ele.artNo.toString(), "ordNums" -> (preOrdsInfo._2.deleteCharAt(preOrdsInfo._2.lastIndexOf(","))).toString()))
            } else {
              val resultInfo = terminateProjectArticle(ele, con)
              if (resultInfo._1 >= 0) {
                messages.++=(resultInfo._2)
                ele.terminationState_=(RootAppConstants.TERMINATION_STATE_TO_BE_DELETED)
                messages.+=(HashMap("artNr" -> (ele.artNo + "")))
                result = resultInfo._1
              }
            }
          }
        }
      })
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("deleteProArticle  is failed ",sqlE)
         log.error(sqlE.getMessage(),sqlE)
       con.rollback()
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("deleteProArticle  is failed ",e)
        log.error(e.getMessage(),e)
        con.rollback()
        result = -1
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
    (result, messages, mesgKey)
  } // End of deleteProArticleList

  /** To find whether Project Article has Open Stock, if exist then get Delivery day*/
  def findOrdDayOpenPreOrdForProArt(proArtId: Long, terminateDate: Date, con: Connection): (Int, StringBuffer) = {
    log.debug("findOrdDayOpenPreOrdForProArt() called...")
    var result = 0
    var pstmt: PreparedStatement = null
    var preOrdNums = new StringBuffer
    try {
      pstmt = con.prepareStatement(findOrdDayOpenPreOrdForProArtQuery)
      log.debug("findOrdDayOpenPreOrdForProArtQuery => : " + findOrdDayOpenPreOrdForProArtQuery)
      pstmt.setLong(1, proArtId) //proArticle Id
      //pstmt.setDate(2, DateUtil.toSqlDate(terminateDate)) //termination date
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        preOrdNums.append(rs.getString("bestell_nr") + ",")
      }
    } catch {
      case sqlE: SQLException => {
        log.error("findOrderDayOpenPreOrderForProjectArticle  is failed ",sqlE)
         log.error(sqlE.getMessage(),sqlE)
       result = -1
      }
      case e: Throwable => {
        log.error("findOrderDayOpenPreOrderForProjectArticle  is failed ",e)
         log.error(e.getMessage(),e)
       result = -1
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    (result, preOrdNums)
  }

  /** Terminate Project Article based on Validity*/
  def terminateProjectArticle(proArtEntity: ProjectArtEntity, con: Connection, isFromArtEx: Boolean = false): (Int, ListBuffer[HashMap[String, String]]) = {
    log.debug("terminateProjectArticle() called...")
    var result = 0
    val terminateDate = DateUtil.toSqlDate(DateUtil.today)
    val messages = ListBuffer[HashMap[String, String]]()
    try {
      //terminate project articles, set project valid to to tomorrow and process flag to 0
      if (proArtEntity.validFrom.after(DateUtil.today)) {
          val pstmt1 = con.prepareStatement(artDelFrmProjekt_art_vl_xd)
        log.debug(" Delete article from zb_projekt_art_vl_xd :" + artDelFrmProjekt_art_vl_xd)
        pstmt1.setDate(1, terminateDate) //termination date
        pstmt1.setLong(2, proArtEntity.proArtId) //proArticle Id
        pstmt1.setDate(3, terminateDate) //termination date
        pstmt1.executeUpdate()

        val pstmt2 = con.prepareStatement(artDelFrmProjektartikel_xd)
        log.debug(" Delete article from zb_Projektartikel_xd :" + artDelFrmProjektartikel_xd)
        pstmt2.setDate(1, terminateDate) //termination date
        pstmt2.setLong(2, proArtEntity.proArtId) //proArticle Id
        pstmt2.setLong(3, proArtEntity.proArtId) //proArticle Id
        result = pstmt2.executeUpdate()

        val pstmt3 = con.prepareStatement(artUpdPro_art_vl_xdIfProNtStrted)
        log.debug(" Update articles export status in  zb_projekt_art_vl_xd :" + artUpdPro_art_vl_xdIfProNtStrted)
        pstmt3.setDate(1, terminateDate) //termination date
        pstmt3.setLong(2, proArtEntity.proArtId) //proArticle Id
        pstmt3.setDate(3, terminateDate) //termination date
        pstmt3.executeUpdate()
      } else {
        val pstmt1 = con.prepareStatement(artUpdPro_art_vl_xdIfProStrted)
        log.debug(" Update articles export status in  zb_projekt_art_vl_xd :" + artUpdPro_art_vl_xdIfProStrted)
        pstmt1.setDate(1, terminateDate) //termination date
        pstmt1.setLong(2, proArtEntity.proArtId) //proArticle Id
        pstmt1.setDate(3, terminateDate) //termination date
        pstmt1.executeUpdate()
        val pstmt2 = con.prepareStatement(artUpdateProjektartikel_xd)
        log.debug(" Update articles validTo to termination date in  zb_Projektartikel_xd :" + artUpdateProjektartikel_xd)
        pstmt2.setDate(1, terminateDate) //termination date
        pstmt2.setDate(2, terminateDate) //termination date
        pstmt2.setLong(3, proArtEntity.proArtId) //proArticle Id
        result = pstmt2.executeUpdate()
      }

      if (!isFromArtEx) {
      // deleting articles from Stoc order if order is not yet exported.
      val pstmt1 = con.prepareStatement(findNewPreOrdsQuery)
      log.debug(" findNewPreOrdsQuery:" + findNewPreOrdsQuery)
      pstmt1.setLong(1, proArtEntity.proArtId) //proArticle Id
      val rs = pstmt1.executeQuery()
      val delPreOrdNums = new StringBuffer

      while (rs.next()) {
        val proArtId = rs.getLong("proArtId")
        val ordNum = rs.getLong("ordNum")
        val pstmt = con.prepareStatement("DELETE FROM zb_lief_bestellung stock WHERE stock.projektartikel_xd_id = ? AND stock.bestell_nr = ?")
        pstmt.setLong(1, proArtId) //proArticle Id
        pstmt.setLong(2, ordNum) // order number
        result = pstmt.executeUpdate()
        delPreOrdNums.append(ordNum + ",")
      }
      if (delPreOrdNums != null && delPreOrdNums.toString.trim.size > 0) messages.+=(HashMap("artNr" -> proArtEntity.artNo.toString(), "delPreOrds" -> (delPreOrdNums.deleteCharAt(delPreOrdNums.lastIndexOf(","))).toString()))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("terminateProjectArticle()  is failed ",sqlE)
         log.error(sqlE.getMessage(),sqlE)
       result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("terminateProjectArticle  is failed ",e)
        log.error(e.getMessage(),e)
        result = -1
        throw e
      }
    } finally {
    }
    (result, messages)
  } //terminateProjectArticle

  /**
   * Using this method search article add to article block
   */
  def getNewArticles(liArtResEnty: List[ArtResultEntity], existLb: ListBuffer[ProjectArtEntity]): ListBuffer[ProjectArtEntity] = {
    var result = ListBuffer[ProjectArtEntity]()
    val validTo = proEnty.validUntil
    //for future started article valid from is same as project valid from / already started assortment article valid from consider as tomorrow.
    val validFrom = if(DateUtil.isFutureDate(proEnty.validFrom))proEnty.validFrom else DateUtil.getNextDayDate()
    var srNo = 1
    liArtResEnty.distinct.foreach(are => {
      val enty = ProjectArtEntity(are.sg_no.toString(), are.art_no, are.varnr, are.gebi_nr,  
          are.art_bez, are.sorten_text, are.size_text, "",  0, "", 0, 0, validFrom, validTo, 0)
    enty.subsysNo = are.subSysNo    
      enty.cbb = are.cbb    
      enty.isWriteMode_=(true)
      enty.isActiveSl_=(true)
      enty.setChangeType(StateChangeType.ADD)
      enty.srNo_=(srNo); srNo += 1
      result += enty
    })
    existLb.foreach(ele => {
      ele.srNo_=(srNo); srNo += 1
      result += ele
    })
    result
  }

  /** getting selected Project Information.*/
  def findProInfoById(projId: Long): ProjectEntity = {
    log.debug(" findProInfoById  called....")
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var enty: ProjectEntity = null
    val con = RootApp.datasource.getConnection()
    try {
      val pstmt = con.prepareStatement(getProbyId)
      log.debug(" findProInfoById => " + getProbyId)
      pstmt.setLong(1, projId)
      rs = pstmt.executeQuery()
      while (rs.next()) {

        enty = ProjectEntity(rs.getString("proName"), rs.getInt("puar"), rs.getDate("validUntil"), rs.getDate("validFrom"), rs.getString("status"), filterEnty.proId, rs.getInt("proSl"), false, rs.getInt("proType"), false,false, rs.getString("portTime1"), rs.getString("portTime2"),rs.getString("COT1"),rs.getString("COT2"),rs.getBoolean("isAutoExpAllowed"),rs.getBoolean("PUSH_THROUGH"),rs.getBoolean("WS_EXPORT"), rs.getFloat("moqPercentage"),rs.getInt("AUTOEXP_PORT1_STATUS"),

   rs.getInt("AUTOEXP_PORT2_STATUS"))
      }
    } catch {
      case e: Exception => {
        log.error("Export to CB Opertion Failed",e)
         log.error(e.getMessage(),e)
       throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
    enty
  } //end of findProInfoById 

  /** Insert new projectArtSl record into zb_projekt_art_vl_xd */
  def insertProArtSLRecord(enty: ProjectArtEntity, con: Connection): Int = {
    log.debug("insertProArtSLRecord() called...")
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      //get projekt_art_vl_xd_id sequence id
      val projektArt_vl_id = getSeqId4ProjectArtSL(con)
      log.debug(" chaildQuery:" + insertProArt_VL_XD_Query)
      pstmt = con.prepareStatement(insertProArt_VL_XD_Query)
      pstmt.setLong(1, projektArt_vl_id) //projectart_vl_xd_id_seqid
      pstmt.setDate(2, DateUtil.toSqlDate(enty.validFrom)) //valid from
      pstmt.setDate(3, DateUtil.toSqlDate(enty.validTo)) //valid to
      pstmt.setInt(4, RootAppConstants.EXPORT_STATE_NOT_EXPORTED) //export kz
      pstmt.setNull(5, java.sql.Types.NUMERIC) // export session Id = null
      pstmt.setLong(6, enty.proArtId) //project article id
      pstmt.setLong(7, enty.proSl) //project sales line id
      pstmt.setString(8, trimmedUserId) //created person
      pstmt.setTimestamp(9, DateUtil.utilDateToSqlTimestamp(new Date())) //creation date
      pstmt.setString(10, trimmedUserId) //modified user
      pstmt.setTimestamp(11, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date
      /** To execute the query to insert a record*/
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("insertProArtSLRecord  is failed ",sqlE)
        log.error(sqlE.getMessage(),sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("insertProArtSLRecord  is failed ",e)
        log.error(e.getMessage(),e)
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } //end of insertProArtSLRecord

  /**Set state of article. State is used for steering of gui elements*/
  def setProArtStatus(proArt: ProjectArtEntity, pro: ProjectEntity): Unit = {
    if (pro.status.equalsIgnoreCase(RootAppConstants.CLOSED)) {
      //project is closed
      proArt.terminationState_=(RootAppConstants.TERMINATION_STATE_NOT_TERMINATED)
    } else if (DateUtil.before(proArt.validTo, DateUtil.getRequiredDate(0))) {
      //article has been deleted
      proArt.terminationState_=(RootAppConstants.TERMINATION_STATE_DELETED)
      proArt.styleClass_=(RootAppConstants.STYLE_DELETED)
    } else if (!DateUtil.isSameDay(pro.validUntil, proArt.validTo) && (DateUtil.isSameDay(proArt.validTo, DateUtil.getRequiredDate(0)))) {
      //article is to be deleted sysdate +1
      proArt.terminationState_=(RootAppConstants.TERMINATION_STATE_TO_BE_DELETED)
      proArt.styleClass_=(RootAppConstants.STYLE_TO_BE_DELETED)
    } else if (DateUtil.isSameDay(proArt.validFrom, DateUtil.getRequiredDate(1))) {
      //article is active tomorrow
      proArt.terminationState_=(RootAppConstants.TERMINATION_STATE_ACTIVE_TOMORROW)
      proArt.styleClass_=(RootAppConstants.STYLE_ACTIVE_TOMORROW)
    } else {
      //article is currently valid
      proArt.terminationState_=(RootAppConstants.TERMINATION_STATE_NOT_TERMINATED)
    }
  }

  /** To save or update ProjectArticle & projectArtSl depending on operation */
  def saveProArtList(proArtList: ListBuffer[ProjectArtEntity]): (Int, ListBuffer[HashMap[String, String]], String) = {
    val messages = ListBuffer[HashMap[String, String]]()
    var result = 0
    var mesgKey = "COMMON_SAVE_KEY"
    val con = RootApp.datasource.getConnection()
    var proArtSaveList = ListBuffer[ProjectArtEntity]()
    var isSaveArticle = true
    try {
      proArtList.foreach(proArt => {
        if (proArt.getChangeType == StateChangeType.ADD || proArt.getChangeType == StateChangeType.UPDATE) {
          isSaveArticle = true
          val OSinfo = articleHasOrderScheme(proArt, con)
          if (!OSinfo._1) {
            messages.++=(OSinfo._2)
            isSaveArticle = false
          } else {
            if (proArt.proArtId != 0 && (proArt.proArtSl != 0 && !proArt.isActiveSl) && RootAppConstants.EXPORT_STATE_EXPORTED == proArt.bcCurrent) {
              val openPreOrdDate = findOrdDayPreOrdForProArtSL(proArt, con)
              if (openPreOrdDate != null) {
                messages.+=(HashMap("SL" -> (RootApp.vl + ""), "preOrdDate" -> (DateUtil.dateFormat.format(openPreOrdDate) + "")))
                isSaveArticle = false
              }
            }
          }
          if (isSaveArticle) proArtSaveList.+=(proArt)
        }
      })
      if (proArtSaveList.size > 0) { doSync(proArtSaveList, con); result = 1 }
    } catch {
      case sqlE: SQLException => {
        log.error("findOrdDayPreOrderForProArtSL  is failed ",sqlE)
        log.error(sqlE.getMessage(),sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("findOrdDayPreOrderForProArtSL  is failed ",e)
         log.error(e.getMessage(),e)
       result = -1
        throw e
      }
    } finally { if (con != null) con.close() }
    (result, messages, mesgKey)
  }

  /** To save or update ProjectArticle & projectArtSl depending on operation */
  def doSync(entyList: ListBuffer[ProjectArtEntity], con: Connection): Int = {
    log.debug("doSync() method called...")
    var result = 0
    try {
      con.setAutoCommit(false)
      entyList.foreach(enty => {
        enty.getChangeType match {
          case StateChangeType.ADD => {
            val parentInfo = insertProArtRecord(enty, con) //parentInfo contains  result, projectId
            if (parentInfo._1 > 0) {
              enty.proSl_=(proEnty.proVl)
              enty.proArtId_=(parentInfo._2)
              result = chkToSaveProArt_SL(enty, con)
            }
          }
          case StateChangeType.UPDATE => {
            val UpdResult = UpdateProArt(enty, con)
            if (UpdResult >= 0) {
              result = chkToSaveProArt_SL(enty, con)
            }
          }
          case _ => { log.error("mode not matched in doSync") }
        }
      })
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("doSync  is failed in project article glue ",sqlE)
         log.error(sqlE.getMessage(),sqlE)
       con.rollback()
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doSync  is failed in project article glue",e)
        log.error(e.getMessage(),e)
        con.rollback()
        result = -1
        throw e
      }
    } finally {
    }
    result
  } //end of doSync

  /** Insert Project Article in zb_projektartikel_xd table */
  def insertProArtRecord(enty: ProjectArtEntity, con: Connection, projEntity: AssortmentEntity = null): (Int, Long) = {
    log.debug(" insertProArtRecord() called... ")
    var result = 0
    var proArtId: Long = 0
    var pstmt: PreparedStatement = null
    try {
      //get projektartikel_xd_id sequence Id
      proArtId = getSeqId4ProjectArt(con)
      log.debug(" insertProArt_XD_Query => " + insertProArt_XD_Query)
      pstmt = con.prepareStatement(insertProArt_XD_Query)
      pstmt.setLong(1, proArtId) //projectart_xd_id_seqid
      pstmt.setString(2, enty.info) //info
      pstmt.setString(3, enty.promotion) //promotion info
      pstmt.setString(4, if(enty.sortNo==null || enty.sortNo.trim().equals("") ) "0" else enty.sortNo) //sort text
      pstmt.setDate(5, DateUtil.toSqlDate(enty.validFrom)) //valid from
      pstmt.setDate(6, DateUtil.toSqlDate(enty.validTo)) //valid to
      pstmt.setInt(7, enty.artNo) //art_no
      pstmt.setInt(8, enty.varNo) //var_no
      pstmt.setInt(9, enty.gebiNo) //gebi no
      pstmt.setLong(10, if (projEntity != null) projEntity.projektID else filterEnty.proId) //project id
      pstmt.setString(11, trimmedUserId) //created person
      pstmt.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date())) //creation date
      pstmt.setString(13, trimmedUserId) //modified user
      pstmt.setTimestamp(14, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date
      (enty.isClosed == true) match {
          case true => {
            pstmt.setInt(15, 1)
          }
          case false => {
            pstmt.setInt(15, 0)
          }
        }
      pstmt.setTimestamp(16, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date
      /** To execute the query to insert a record*/
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("insertProArtRecord  is failed ",sqlE)
         log.error(sqlE.getMessage(),sqlE)
       result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertProArtRecord  is failed ",e)
          log.error(e.getMessage(),e)
      result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    (result, proArtId)
  } //end of insertProArtRecord

  /** Updating Project Article in zb_projektartikel_xd table */
  def UpdateProArt(proArtEntity: ProjectArtEntity, con: Connection) = {
    log.debug(" UpdateProArt method called... ")
    var pstmt: PreparedStatement = null
    val ibc_status= null
    var result = 0
    try {
      pstmt = con.prepareStatement(UpdateProArtQuery)
      log.debug(" UpdQuery of project period => " + UpdateProArtQuery)
      pstmt.setString(1, proArtEntity.info)
      pstmt.setString(2, proArtEntity.promotion)
      pstmt.setDate(3, DateUtil.toSqlDate(proArtEntity.validTo))
      pstmt.setString(4, trimmedUserId)
       pstmt.setTimestamp(5, DateUtil.utilDateToSqlTimestamp(new Date()))
       if(proArtEntity.old_status_isClosed != proArtEntity.isClosed){
       (proArtEntity.isClosed == true) match {
          case true => {
            pstmt.setInt(6, 1)
            pstmt.setTimestamp(7, DateUtil.utilDateToSqlTimestamp(new Date()))
          }
          case false => {
            pstmt.setInt(6, 0)
            pstmt.setTimestamp(7, DateUtil.utilDateToSqlTimestamp(new Date()))
          }
        }
       }else{
         (proArtEntity.isClosed == true) match {
          case true => {
            pstmt.setInt(6, 1)
            pstmt.setTimestamp(7, DateUtil.utilDateToSqlTimestamp(proArtEntity.old_status_ibcDate))
          }
          case false => {
            pstmt.setInt(6, 0)
            if(proArtEntity.old_status_ibcDate == null) pstmt.setTimestamp(7, ibc_status)
            else pstmt.setTimestamp(7, DateUtil.utilDateToSqlTimestamp(proArtEntity.old_status_ibcDate))
          }
        }
       }
      
      pstmt.setLong(8, proArtEntity.proArtId)
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("UpdateProArt SQL operation is failed",sqlE)
        log.error(sqlE.getMessage(),sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("UpdateProArt() operation is failed",e)
        log.error(e.getMessage(),e)
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of UpdateProArt

  /** Check whether ProArtSl need to Insert or Update and db operation done */
  def chkToSaveProArt_SL(proArtEntity: ProjectArtEntity, con: Connection) = {
    log.debug("chkToSaveProArt_SL() called...")
    var result = 0
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var exists = false
    var ProArtSLValidFrom: Date = null
    var ProArtSLValidUntil: Date = null
    var ProArtSlInfoQuery = ""
    try {
      if (proEnty.validFrom.after(DateUtil.today)) {
        ProArtSlInfoQuery = getproSLInfoIfNotProStrted
      } else
        ProArtSlInfoQuery = getproSLInfoIfProStrted

      pstmt = con.prepareStatement(ProArtSlInfoQuery)
      log.debug("ProArtSlInfoQuery:" + ProArtSlInfoQuery)
      pstmt.setLong(1, proArtEntity.proArtId)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        if (rs.getInt("sl") == RootApp.vl_id && !exists) {
          ProArtSLValidFrom = DateUtil.toUtilDate(rs.getDate("validFrom"))
          ProArtSLValidUntil = DateUtil.toUtilDate(rs.getDate("validUntil"))
          exists = true
        }

      }

      if (!exists && proArtEntity.isActiveSl) {
        if (proArtEntity.proSl != 0) {
          result = insertProArtSLRecord(proArtEntity, con)
        }
      } else if (exists) {

        //changed sales line, that has been saved before and value differs from db-value
        if (proArtEntity.proArtSl != 0
          && ((proArtEntity.proArtSl != 0 && !proArtEntity.isActiveSl) ||
            (proArtEntity.proArtSl == 0 && proArtEntity.isActiveSl))) {
          //update pa sl on export flag or delete
          if (DateUtil.before(DateUtil.today, ProArtSLValidFrom)) {
            //project hasn't started yet
            if (RootAppConstants.EXPORT_STATE_NOT_EXPORTED.equals(proArtEntity.bcCurrent)) {
              if (proArtEntity.isActiveSl) {
                result = UpdateProArtSl(proArtEntity, con)
              } else {
                result = deleteProArtSL(proArtEntity, con)
              }
            } else {
              //pa sl was exported before
              if (proArtEntity.isActiveSl) {
                proArtEntity.bcCurrent_=(RootAppConstants.EXPORT_STATE_NOT_EXPORTED)
                result = UpdateProArtSl(proArtEntity, con)
              } else {
                proArtEntity.bcCurrent_=(RootAppConstants.EXPORT_STATE_DELETED)
                result = UpdateProArtSl(proArtEntity, con)
              }
            }

          } else {
            if (RootAppConstants.EXPORT_STATE_NOT_EXPORTED.equals(proArtEntity.bcCurrent)) {
              //pa sl was not exported before
              //sl is selected -> terminate
              if (proArtEntity.isActiveSl) {
                if (DateUtil.isSameDay(proArtEntity.validTo, DateUtil.today)) result = UpdateProArtSl(proArtEntity, con)
              } else {
                //sl is unselected -> delete
                result = deleteProArtSL(proArtEntity, con)
              }

            } else {
              //pa sl was exported before
              if (proArtEntity.isActiveSl) {
                proArtEntity.bcCurrent_=(RootAppConstants.EXPORT_STATE_NOT_EXPORTED)
                result = UpdateProArtSl(proArtEntity, con)
              } else {
                proArtEntity.bcCurrent_=(RootAppConstants.EXPORT_STATE_DELETED)
                result = UpdateProArtSl(proArtEntity, con)
              }
            }
          }
        } else {
          //sl is unchanged check for reassigned sl
          if (proArtEntity.isActiveSl) {
            if((proArtEntity.terminationState ==RootAppConstants.TERMINATION_STATE_TO_BE_DELETED) && DateUtil.isSameDay(ProArtSLValidUntil, proEnty.validUntil)
              && !DateUtil.isSameDay(DateUtil.today, proEnty.validUntil)) {
              proArtEntity.bcCurrent_=(RootAppConstants.EXPORT_STATE_NOT_EXPORTED)
              result = UpdateProArtSl(proArtEntity, con)
            }
          }
        }
       /* if(projectarticleSLVO.getSelected()){
                  if(Boolean.TRUE.equals(projectarticleSLVO.getToBeDeletedTomorrow()) 
                      && DateUtil.isSameDay(projectarticleSLVO.getValidTo(), project.getDateTo())
                      && !DateUtil.isSameDay(DateUtil.getCutOffDate(), project.getDateTo())){
                    projectarticleSLVO.setValidTo(project.getDateTo());
                    projectarticleSLVO.setProcessed(Constants.EXPORT_STATE_NOT_EXPORTED);
                    saveProjectArticleSalesLine(user, projectarticleSLVO, projectXdArticle);
                  }
                }*/

      }
    } catch {
      case sqlE: SQLException => {
        log.error("chkToSaveProArt_SL  is failed ",sqlE)
         log.error(sqlE.getMessage(),sqlE)
       result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("chkToSaveProArt_SL  is failed ",e)
         log.error(e.getMessage(),e)
       result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    }
    result
  } // end of chkToSaveProArt_SL

  /** To check whether project article has OS or not */
  def articleHasOrderScheme(proArtEntity: ProjectArtEntity, con: Connection) = {
    log.debug("articleHasOrderScheme() called ... ")
    var artHasOS = true
    val messages = ListBuffer[HashMap[String, String]]()
    var mesgKey = ""
    var validFromCheckDate = DateUtil.getNextDayDate()
    if (proArtEntity.validFrom.after(validFromCheckDate)) validFromCheckDate = proArtEntity.validFrom
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null

    /**
     * SL check is selected then only below operation will perform
     * else always it returns True
     */
    if (proArtEntity.isActiveSl) {
      try {
        pstmt = con.prepareStatement(articleHasOrderSchemeQuery)
        pstmt.setLong(1, proArtEntity.artNo) // article  number
        pstmt.setLong(2, proArtEntity.gebiNo) // bundle number
        pstmt.setLong(3, proArtEntity.varNo) // variant number
        pstmt.setInt(4, puarId) //puarID
        pstmt.setInt(5, RootApp.vl_id) // VLUserId
        pstmt.setDate(6, DateUtil.toSqlDate(validFromCheckDate)) // valid from
        pstmt.setDate(7, DateUtil.toSqlDate(proArtEntity.validTo)) // ProArtValidUntil
        pstmt.setDate(8, DateUtil.toSqlDate(validFromCheckDate)) // valid from
        pstmt.setDate(9, DateUtil.toSqlDate(proArtEntity.validTo)) // ProArtValidUntil
        rs = pstmt.executeQuery()
        val osList = ListBuffer[String]()
        while (rs.next()) {
          osList.+=(rs.getInt("BEST_SCHEMA_XD_ID") + "," + DateUtil.dateFormat.format(DateUtil.dbDateFormat.parse(rs.getDate("gueltig_ab").toString())) + "," + DateUtil.dateFormat.format(DateUtil.dbDateFormat.parse(rs.getDate("gueltig_bis").toString())))
        }
        if (!osList.isEmpty) {
          val osFrstDetails = osList(0).split(",")
          val firstOSValidFrom = DateUtil.dateFormat.parse(osFrstDetails(1))
          val firstOSValidTo = DateUtil.dateFormat.parse(osFrstDetails(2))
          val osLastDetails = osList(osList.size - 1).split(",")
          val lastOSValidFrom = DateUtil.dateFormat.parse(osLastDetails(1))
          val lastOSValidTo = DateUtil.dateFormat.parse(osLastDetails(2))
          mesgKey = "OSGap4PrArt"

          //Check begin of project
          if (firstOSValidFrom.after(validFromCheckDate)) {

            messages.+=(HashMap("artNr" -> (proArtEntity.artNo + ""), "bdleNr" -> (proArtEntity.gebiNo + ""), "varNr" -> (proArtEntity.varNo + ""),
              "validFrom" -> (DateUtil.dateFormat.format(validFromCheckDate) + ""), "validUntil" -> (DateUtil.dateFormat.format(DateUtil.getShiftedDay(firstOSValidFrom, -1)) + ""), "SL" -> (RootApp.vl + "")))
            artHasOS = false
          }

          var preOrderSchemeValidTo: Date = null

          if (osList.size >= 2) {
            osList.foreach(ele => {
              val osDetails = ele.split(",")
              val OSValidFrom = DateUtil.dateFormat.parse(osDetails(1))
              val OSValidTo = DateUtil.dateFormat.parse(osDetails(2))

              if (preOrderSchemeValidTo != null && !DateUtil.isGapless(preOrderSchemeValidTo, OSValidFrom)) {

                if (!validFromCheckDate.after(preOrderSchemeValidTo)) {

                  if (proArtEntity.validTo.after(preOrderSchemeValidTo) && (proArtEntity.validTo.after(OSValidFrom) || DateUtil.isSameDay(proArtEntity.validTo, OSValidFrom))) {

                    messages.+=(HashMap("artNr" -> (proArtEntity.artNo + ""), "bdleNr" -> (proArtEntity.gebiNo + ""), "varNr" -> (proArtEntity.varNo + ""),
                      "validFrom" -> (DateUtil.dateFormat.format(DateUtil.getShiftedDay(preOrderSchemeValidTo, 1)) + ""), "validUntil" -> (DateUtil.dateFormat.format(DateUtil.getShiftedDay(OSValidFrom, -1)) + ""), "SL" -> (RootApp.vl + "")))
                    artHasOS = false
                  } else if (proArtEntity.validTo.after(preOrderSchemeValidTo) && proArtEntity.validTo.before(OSValidFrom)) {

                    messages.+=(HashMap("artNr" -> (proArtEntity.artNo + ""), "bdleNr" -> (proArtEntity.gebiNo + ""), "varNr" -> (proArtEntity.varNo + ""),
                      "validFrom" -> (DateUtil.dateFormat.format(DateUtil.getShiftedDay(preOrderSchemeValidTo, 1)) + ""), "validUntil" -> (DateUtil.dateFormat.format(proArtEntity.validTo) + ""), "SL" -> (RootApp.vl + "")))
                    artHasOS = false
                  }

                } else {
                  if (validFromCheckDate.before(OSValidFrom) && (proArtEntity.validTo.after(OSValidFrom) || DateUtil.isSameDay(proArtEntity.validTo, OSValidFrom))) {

                    messages.+=(HashMap("artNr" -> (proArtEntity.artNo + ""), "bdleNr" -> (proArtEntity.gebiNo + ""), "varNr" -> (proArtEntity.varNo + ""),
                      "validFrom" -> (DateUtil.dateFormat.format(validFromCheckDate) + ""), "validUntil" -> (DateUtil.dateFormat.format(DateUtil.getShiftedDay(OSValidFrom, -1)) + ""), "SL" -> (RootApp.vl + "")))
                    artHasOS = false
                  } else if (proArtEntity.validTo.before(OSValidFrom)) {

                    messages.+=(HashMap("artNr" -> (proArtEntity.artNo + ""), "bdleNr" -> (proArtEntity.gebiNo + ""), "varNr" -> (proArtEntity.varNo + ""),
                      "validFrom" -> (DateUtil.dateFormat.format(validFromCheckDate) + ""), "validUntil" -> (DateUtil.dateFormat.format(proArtEntity.validTo) + ""), "SL" -> (RootApp.vl + "")))
                    artHasOS = false
                  }
                }
              }
              preOrderSchemeValidTo = OSValidTo
            })
          }
          //Check end of project
          if (lastOSValidTo.before(proArtEntity.validTo)) {

            messages.+=(HashMap("artNr" -> (proArtEntity.artNo + ""), "bdleNr" -> (proArtEntity.gebiNo + ""), "varNr" -> (proArtEntity.varNo + ""),
              "validFrom" -> (DateUtil.dateFormat.format(DateUtil.getShiftedDay(lastOSValidTo, 1)) + ""), "validUntil" -> (DateUtil.dateFormat.format(proArtEntity.validTo) + ""), "SL" -> (RootApp.vl + "")))
            artHasOS = false
          }

        } else {

          messages.+=(HashMap("artNr" -> (proArtEntity.artNo + ""), "bdleNr" -> (proArtEntity.gebiNo + ""), "varNr" -> (proArtEntity.varNo + ""),
            "SL" -> (RootApp.vl + "")))
          mesgKey = "noOS4ProArt"

          artHasOS = false
        }

      } catch {
        case sqlE: SQLException => {
          log.error("articleHasOrderScheme() operation is  failed",sqlE)
           log.error(sqlE.getMessage(),sqlE)
       throw sqlE
        }
        case e: Exception => {
          log.error("articleHasOrderScheme() operation is failed",e)
         log.error(e.getMessage(),e)
         throw e
        }
      } finally {
        if (pstmt != null) pstmt.close()
        if (rs != null) rs.close()
      } //end of finally
    }
    (artHasOS, messages, mesgKey)
  } // end of articleHasOrderScheme

  /** While un-checking ProArtSl check it needs to check that article has contains any open pre orders or not */
  def findOrdDayPreOrdForProArtSL(proArtEntity: ProjectArtEntity, con: Connection) = {
    log.debug(" findOrdDayPreOrderForProArtSL() called... ")
    var result = 0
    var preOrdDate: Date = null
    var rs: ResultSet = null
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(preOrderProArtSLQuery)
      log.debug(" preOrderProArtSLQuery => :" + preOrderProArtSLQuery)
      pstmt.setString(1, RootAppConstants.STATUS_EXP) // PreOrder status
      pstmt.setString(2, RootAppConstants.STOC_TYP) // Order Type
      pstmt.setLong(3, proArtEntity.proArtId) //proArticle Id        
      pstmt.setLong(4, proArtEntity.proSl) // need to update with proSl id
      pstmt.setDate(5, DateUtil.toSqlDate()) //termination date       
      rs = pstmt.executeQuery()
      while (rs.next()) {
        preOrdDate = rs.getDate("preOrdDate")

      }
    } catch {
      case sqlE: SQLException => {
        log.error("findOrdDayPreOrderForProArtSL  is failed ",sqlE)
        log.error(sqlE.getMessage(),sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("findOrdDayPreOrderForProArtSL  is failed ",e)
        log.error(e.getMessage(),e)
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    }
    preOrdDate
  } // end of findOrdDayPreOrdForProArtSL

  /** delete proArtSl record from zb_projekt_art_vl_xd*/
  def deleteProArtSL(proArtEntity: ProjectArtEntity, con: Connection): Int = {
    log.debug(" deleteProArtSL()  called...")
    var result = 0
    var ProEndDate: Date = null
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(del4rmProArtSLQuery)
      log.debug(" del4rmProArtSL Query => " + del4rmProArtSLQuery)
      pstmt.setLong(1, proArtEntity.proArtSl.toLong) // proArtSlId
      result = pstmt.executeUpdate()

    } catch {
      case sqlE: SQLException => {
        log.error("deleteProArtSL()  failed",sqlE)
        log.error(sqlE.getMessage(),sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("deleteProArtSL()  failed",e)
        log.error(e.getMessage(),e)
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } // end of deleteProArtSL

  /** Update  record in zb_projekt_art_vl_xd */
  def UpdateProArtSl(enty: ProjectArtEntity, con: Connection): Int = {
    log.debug(" UpdateProArtSl() called...")
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      log.debug(" UpdateProArtSl Query:" + UpdProArtSlQuery)
      pstmt = con.prepareStatement(UpdProArtSlQuery)
      pstmt.setDate(1, DateUtil.toSqlDate(enty.validTo)) //valid to
      pstmt.setInt(2, enty.bcCurrent) //export kz
      pstmt.setNull(3, java.sql.Types.NUMERIC) // export-session ID
      pstmt.setString(4, trimmedUserId) //modified user
      pstmt.setTimestamp(5, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date
      pstmt.setLong(6, enty.proArtSl.toLong) //project article id   

      /** To execute the query to insert a record*/
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("UpdateProArtSl  is failed ",sqlE)
        log.error(sqlE.getMessage(),sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("UpdateProArtSl  is failed ",e)
         log.error(e.getMessage(),e)
       result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } //end of UpdateProArtSl

  /** Check & Re-assign project article to the same project */
  def doReassign(enty: ProjectArtEntity): (ListBuffer[HashMap[String, String]], String) = {
    log.debug(" doReassign() called......")
    val con = RootApp.datasource.getConnection()
    var msges = ListBuffer[HashMap[String, String]]()
    var msgkey = ""
    con.setAutoCommit(false)
    try {
      enty.validTo = proEnty.validUntil
      val ordschexist = articleHasOrderScheme(enty, con)
      if (ordschexist._1) {
        val chckOtherProject = checkProjArtForOtherProject(enty, con)
        if (chckOtherProject._1.isEmpty) {
          val reassignProArt1 = reassignProArt(enty, con)
        } else {
          msges = chckOtherProject._1
          msgkey = chckOtherProject._2
        }
      } else {
        msges = ordschexist._2
        msgkey = ordschexist._3
      }
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("doReassign is failed",sqlE)
        log.error(sqlE.getMessage(),sqlE)
        throw sqlE
      }
      case th: Throwable => {
        log.error("doReassign is failed",th)
         log.error(th.getMessage(),th)
       throw th
      }
      case e: Exception => {
        log.error("doReassign is failed",e)
        log.error(e.getMessage(),e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
    (msges, msgkey)
  }

  /** It checks whether article is assigned to any other project in specified period */
  def checkProjArtForOtherProject(enty: ProjectArtEntity, con: Connection): (ListBuffer[HashMap[String, String]], String) = {
    log.debug(" checkProjArtForOtherProject() called......")
    var pstmt: PreparedStatement = null
    var proArtEntities = ""
    var resSet: ResultSet = null
    var msges = ListBuffer[HashMap[String, String]]()
    val msgkey = "proReassignArt"
    try {
      log.debug(" checkProjArtForOtherProjectQuery => " + chkArtInOtherProj)
      pstmt = con.prepareStatement(chkArtInOtherProj)
      pstmt.setInt(1, enty.artNo) //art_no
      pstmt.setInt(2, enty.varNo) //var_no
      pstmt.setInt(3, enty.gebiNo) //gebi no
      pstmt.setDate(4, DateUtil.toSqlDate(DateUtil.getNextDayDate())) //next day
      pstmt.setDate(5, DateUtil.toSqlDate(enty.validTo)) //valid to
      pstmt.setDate(6, DateUtil.toSqlDate(DateUtil.getNextDayDate())) //next day
      pstmt.setDate(7, DateUtil.toSqlDate(enty.validTo)) //valid to
      resSet = pstmt.executeQuery()

      //if messages are returned by chkArtInOtherProj, the message have to be displayed for user
      while (resSet.next()) {
        msges.+=(HashMap("proName" -> resSet.getString("projName"), "validFrom" -> DateUtil.dateFormat.format(DateUtil.dbDateFormat.parse(resSet.getDate("validFrom").toString())), "validTo" -> DateUtil.dateFormat.format(DateUtil.dbDateFormat.parse(resSet.getDate("validTo").toString())), "artExistsInOtherPro" -> ""))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("checkProjArtForOtherProject is failed",sqlE)
         log.error(sqlE.getMessage(),sqlE)
       throw sqlE
      }
      case th: Throwable => {
        log.error("checkProjArtForOtherProject is failed",th)
         log.error(th.getMessage(),th)
       throw th
      }
      case e: Exception => {
        log.error("checkProjArtForOtherProject is failed",e)
         log.error(e.getMessage(),e)
       throw e
      }
    } finally {
      if (resSet != null) resSet.close()
      if (pstmt != null) pstmt.close()
    }
    (msges, msgkey)
  } // end of checkProjArtForOtherProject

  /** Re-assign project article to the same project*/
  def reassignProArt(proArtEnty: ProjectArtEntity, con: Connection, isArtMove: Boolean = false): Unit = {
    log.debug("reassignProArt() called... ")
    var rs: ResultSet = null
    var pstmt: PreparedStatement = null
    try {
      if (proArtEnty != null) {
        if (!isArtMove) proArtEnty.validTo_=(proEnty.validUntil)
        proArtEnty.bcCurrent_=(RootAppConstants.EXPORT_STATE_NOT_EXPORTED)
        if (proArtEnty.proArtSl == 0) {
          pstmt = con.prepareStatement(getProArtSlId)
          log.debug(" getProArtSlId => " + getProArtSlId)
          pstmt.setLong(1, proArtEnty.proArtId)
          rs = pstmt.executeQuery()
          while (rs.next()) {
            val sl = rs.getString("slUserID")
            val proartsl = rs.getLong("proartslId")
            if (RootApp.vl_id.compareTo(sl.toInt) == 0) proArtEnty.proArtSl_=(proartsl)
          }
        }
        if (proArtEnty.proArtId != 0) UpdateProArt(proArtEnty, con)
        if (proArtEnty.proArtSl == 0) {
          insertProArtSLRecord(proArtEnty, con)
        } else UpdateProArtSl(proArtEnty, con)

        chkToSaveProArt_SL(proArtEnty, con)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("reassignProArt is failed" ,sqlE)
        throw sqlE
      }
      case th: Throwable => {
        log.error("reassignProArt is failed  " , th)
        throw th
      }
      case e: Exception => {
        log.error("reassignProArt is failed " , e)
       throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    }
  } // end of reassignProArt

  /** To move the selected articles from one project to other project */
  def moveArtListToNewProject(proArtList: ListBuffer[ProjectArtEntity], targetProjEntity: AssortmentEntity): (Int, ListBuffer[HashMap[String, String]], String) = {
    val messages = ListBuffer[HashMap[String, String]]()
    var result = 0
    var mesgKey = "COMMON_SAVE_KEY"
    var oldProjectValidFrom: Date = null
    val oldProjectValidUntil = proArtList.head.validTo
    val newProjectValidFrom = if (DateUtil.isFutureDate(targetProjEntity.validFrom)) targetProjEntity.validFrom else DateUtil.getNextDayDate()
    val newProjectValidUntil = targetProjEntity.validUntil
    val con = RootApp.datasource.getConnection()
    var proArtCheckRes = ListBuffer[HashMap[String, String]]()
    var newProjArtId: Long = 0
    try {
      con.setAutoCommit(false)
      val targetProVLId = findProInfoById(targetProjEntity.projektID).proVl
      proArtList.foreach(proArt => {

        proArt.targetProjId = targetProjEntity.projektID
        proArt.targetProjVLId = targetProVLId
        if (proArt.proArtId != 0) {
          oldProjectValidFrom = proArt.validFrom
          proArt.validFrom_=(newProjectValidFrom); proArt.validTo_=(newProjectValidUntil)
          val OSinfo = articleHasOrderScheme(proArt, con)
          if (!OSinfo._1) {
            log.info("Article " + proArt.avg + " move to new project " + targetProjEntity.projektID + " from the project " + filterEnty.proId + " is not possible, as article has no valid order schema.")
            messages.++=(OSinfo._2)
          } else if (RootAppConstants.TERMINATION_STATE_TO_BE_DELETED.equals(proArt.terminationState) && { proArtCheckRes = checkProjArtForOtherProject(proArt, con)._1; proArtCheckRes.size > 0 }) {
            log.info("Article " + proArt.avg + " move to new project " + targetProjEntity.projektID + " from the project " + filterEnty.proId + " is not possible, as article is assigned to other project")
            messages.++=(proArtCheckRes)
          } else {

            if (!RootAppConstants.TERMINATION_STATE_TO_BE_DELETED.equals(proArt.terminationState)) {
              // Validity of article is reset back to old project as article has to delete from old project
              proArt.validFrom_=(oldProjectValidFrom); proArt.validTo_=(oldProjectValidUntil)
              terminateProjectArticle(proArt, con, true)
            }

            val projArtId = chkReassignIsAllowed4Art(proArt, con)
            // Validity of article is reset back to new project as all the insertions done for new project
            proArt.validFrom_=(newProjectValidFrom); proArt.validTo_=(newProjectValidUntil);
            if (projArtId != 0) {
              proArt.proArtId_=(projArtId); proArt.proArtSl = 0; newProjArtId = projArtId
              reassignProArt(proArt, con, true)
            } else {
              /**Add the deleted article into other project */
              val parentInfo = insertProArtRecord(proArt, con, targetProjEntity) //parentInfo contains  result, projectArtId
              if (parentInfo._1 > 0) {
                proArt.proSl_=(targetProVLId)
                proArt.proArtId_=(parentInfo._2); newProjArtId = parentInfo._2
                result = chkToSaveProArt_SL(proArt, con)
              }
            }

            proArt.stockOrdList.isEmpty match {
              case true => /*Do nothing */
              case false => {
                createNewStockOrds4ProArt(proArt, con)
              }
            }

              messages.+=(HashMap("artNr" -> (proArt.artNo + ""), "bdleNr" -> (proArt.gebiNo + ""), "varNr" -> (proArt.varNo + ""),
                "projectName" -> (targetProjEntity.assrtName), "artEx" -> ("")))

          }

        }
        proArtCheckRes.clear
      })
      result = 1
      con.commit()
    } catch {
      case sqlE: SQLException => {
        con.rollback()
        log.error("moveArtListToNewProject  is failed " , sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        con.rollback()
        log.error("moveArtListToNewProject  is failed ",e)
        result = -1
        throw e
      }
    } finally { if (con != null) con.close() }
    (result, messages, mesgKey)
  } // end of moveArtListToNewProject

  def createNewStockOrds4ProArt(projArtEntity: ProjectArtEntity, con: Connection) {
    var pstmt: PreparedStatement = null
    log.debug(" createNewStockOrds4ProArt() called... ")
    try {
      projArtEntity.stockOrdList.foreach(stockArt => {
        stockArt.ordStatus match {
          case "NEW" => {
            log.debug("Order status for this article is NEW, Article: " + projArtEntity.avg + " is Deleted from order :" + stockArt.oldOrdNr)
            pstmt = con.prepareStatement(deleteStocArtQry)
            pstmt.setLong(1, stockArt.artNr) //Art ID
            pstmt.setLong(2, stockArt.varNr)
            pstmt.setLong(3, stockArt.gebiNr)
            pstmt.setLong(4, stockArt.oldOrdNr) // order number
            pstmt.executeUpdate()
          }
          case "EXP" => {
            pstmt = con.prepareStatement(closeStocArtQry)
            pstmt.setString(1, RootAppConstants.STATUS_CLO)
            pstmt.setString(2, trimmedUserId)
            pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmt.setLong(4, stockArt.artNr) //Art ID
            pstmt.setLong(5, stockArt.varNr)
            pstmt.setLong(6, stockArt.gebiNr)
            pstmt.setLong(7, stockArt.oldOrdNr) // order number
            val blnUpdResult = pstmt.executeUpdate()
            if (blnUpdResult > 0) {
              log.debug("Order status for this article is EXP, Article: " + projArtEntity.avg + " is CLOSED from order :" + stockArt.oldOrdNr)
              insertHeaderTabRecord(projArtEntity, stockArt, con)
            }
          }
          case _ => { /** Nothing to DO*/ }
        }

      })

    } catch {
      case sqlE: SQLException => {
        log.error("createNewStockOrds4ProArt  is failed ",sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("createNewStockOrds4ProArt  is failed ",e)
        throw e
      }
    } finally { if (pstmt != null) pstmt.close }
  }

  /**
   * To insert header record into ZB_BESTELLUNG table and call the method to insert into child table ZB_LIEF_BESTELLUNG.
   */
  def insertHeaderTabRecord(projArtEntity: ProjectArtEntity, artEle: ProjectArtStockOrdEntity, con: Connection): Int = {
    var result = 0
    var TID = 0L
    var ordNr = 0L
    var pstmt: PreparedStatement = null
    var pstmt1: PreparedStatement = null
    var isHeaderRecAvailable = false
    try {

      if (artEle.vorbest_id != 0) artEle.isOrdRefExists = checkOrderNrExists(artEle, con)
      /* Check the Stock order is exists for the old order reference in zb_bestellung table*/
      /**
       * check if record exist for the order date, deliver date, Supplier, DC and Old ordNum combination in zb_bestellung
       * if exists then insert the article in zb_lief_bestellung table for exist order record.
       */
      pstmt = con.prepareStatement(checkStockOrdExistsQry)
      pstmt.setDate(1, DateUtil.toSqlDate(artEle.ordDate))
      pstmt.setDate(2, DateUtil.toSqlDate(artEle.delDay))
      pstmt.setInt(3, artEle.suppNr)
      pstmt.setInt(4, artEle.dcNr)
      if (artEle.vorbest_id != 0 && artEle.isOrdRefExists) pstmt.setLong(5, artEle.vorbest_id)
        else pstmt.setLong(5, artEle.oldOrdNr)
      pstmt.setLong(6, projArtEntity.targetProjId)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        TID = rs.getInt("tid")
        ordNr = rs.getInt("ordNr")
        isHeaderRecAvailable = true
        artEle.newOrdNr = (ordNr)
      } //end of while  

      /* If Stock order is not exists then insert Header record in  zb_bestellung */
      if (!isHeaderRecAvailable) {

        /* Get the required insert query to insert records in zb_bestellung */
        pstmt = con.prepareStatement(getInsertHeaderTabQuery)
        log.debug("insertHeaderTabRecord " + getInsertHeaderTabQuery)

        /** Get the TID from the sequence TID_SEQ */
        TID = getTid(con)

        /** Get the Order Number  from the sequence */
        ordNr = getOrdNr(con)
        log.debug("parentTID " + TID)
        log.debug("Order Number" + ordNr)

        /* Assign the values and insert a record for each  header table */
        pstmt.setLong(1, TID) // ZB.TID
        pstmt.setLong(2, ordNr) // ZB.BESTELL_NR 
        pstmt.setDate(3, DateUtil.toSqlDate(artEle.ordDate)) // ZB.BESTELL_DAT
        pstmt.setDate(4, DateUtil.toSqlDate(artEle.delDay)) // ZB.LIEFER_DAT
        pstmt.setInt(5, artEle.suppNr) // ZB.LIEF_NR
        pstmt.setInt(6, artEle.dcNr) // ZB.LAGER_LIEF_NR
        pstmt.setString(7, artEle.ordStatus)
        pstmt.setLong(8, projArtEntity.targetProjId) //zb_bestellung.projekt_xd_id              
        pstmt.setLong(9, projArtEntity.targetProjVLId) //zb_bestellung.projekt_vl_xd_id
        /* To set the maintenance fields */
        pstmt.setString(10, trimmedUserId)
        pstmt.setTimestamp(11, DateUtil.utilDateToSqlTimestamp(new Date()))
        pstmt.setString(12, trimmedUserId)
        pstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date()))
        pstmt.setInt(14, puarId)
        if (artEle.vorbest_id != 0 && artEle.isOrdRefExists) pstmt.setLong(15, artEle.vorbest_id)
        else pstmt.setLong(15, artEle.oldOrdNr)
        /* To execute the query to insert a record*/
        val blnHeadResult = pstmt.executeUpdate()
        if (blnHeadResult > 0) {
          artEle.newOrdNr = (ordNr)
          isHeaderRecAvailable = true
        }
      }

      if (isHeaderRecAvailable) {
        log.debug("header order record successfully inserted ... Order Nr " + ordNr)
        insertArtOrdRecord(TID, ordNr, projArtEntity, artEle, con)
      }
      
      /* update the distribution tid with new order tid*/
       pstmt1 = con.prepareStatement(getStockOrdTid)
       pstmt1.setLong(1, artEle.oldOrdNr)
       pstmt1.setInt(2, artEle.artNr)
        pstmt1.setInt(3, artEle.varNr)
        pstmt1.setInt(4, artEle.gebiNr)
        
        val  rs1 = pstmt1.executeQuery()
      while (rs1.next()) {
         var  oldtid = rs1.getInt("tid")
        
         pstmt1 = con.prepareStatement(updateTid)
          pstmt1.setLong(1, TID)
         pstmt1.setLong(2, projArtEntity.proArtId) 
         pstmt1.setLong(3, oldtid) 
         pstmt1.setInt(4, artEle.artNr) 
         pstmt1.setInt(5, artEle.varNr) 
         pstmt1.setInt(6, artEle.gebiNr)
        var updateRs = pstmt1.executeUpdate()
        if(updateRs>0)  log.info("stock distribution is updated with new stock order tid ,due to article move. oldtid: " + oldtid +" new tid: "+ TID)
        else  log.info("stock distribution tid is not updated ,  new tid: "+ TID)
      }

    } catch {
      case sqlE: SQLException => {
        log.error("Insert operation is failed: for article: Query:",sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Insert operation is failed: for article: Query:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
      if (pstmt1 != null) pstmt1.close
    }
    result
  }

  /**
   * Insert a ordered article  record  into ZB_LIEF_BESTELLUNG
   */
  def insertArtOrdRecord(parentTID: Long, ordId: Long, projArtEntity: ProjectArtEntity, artEle: ProjectArtStockOrdEntity, con: Connection): Int = {
    var result = 0
    var isRecPstmt: PreparedStatement = null
    var updPstmt: PreparedStatement = null
    var pstmt: PreparedStatement = null
    try {
      log.debug("insertArtOrdRecord called to insert article in ZB_lief_bestellung table..")
      isRecPstmt = con.prepareStatement(isRecExistQuery)
      pstmt = con.prepareStatement(getInsertZLBTabQuery)

      /**
       * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
       * if exists update the existing record else insert the new record.
       */

      val blnRecExists = isRecExists(parentTID, ordId, artEle, con, isRecPstmt)

      if (blnRecExists) {
        val updPstmt = con.prepareStatement(updateQuery)
        /* * Updating the order qty and price*/
        updPstmt.setFloat(1, artEle.ordQty) // bestell_menge
        if (artEle.price == 0f) updPstmt.setObject(2, null)
        else updPstmt.setDouble(2, (artEle.price).toDouble) // price

        if (artEle.phyQty == 0f) updPstmt.setObject(3, null) // Liefer_menge
        else updPstmt.setFloat(3, artEle.phyQty)
        /*  To set the maintenance fields */
        updPstmt.setString(4, trimmedUserId)
        updPstmt.setTimestamp(5, DateUtil.utilDateToSqlTimestamp(new Date()))
        updPstmt.setFloat(6, artEle.distQty) //VERTEILTE_MENGE
        updPstmt.setString(7, artEle.artStatus)
        updPstmt.setLong(8, projArtEntity.proArtId)
        if (artEle.we_menge == 0f) updPstmt.setObject(9, null) // we_menge
        else updPstmt.setFloat(9, artEle.we_menge)
        if (artEle.we_box == 0f) updPstmt.setObject(10, null) // we_box
        else updPstmt.setFloat(10, artEle.we_box)

        /* * where Clause */
        updPstmt.setInt(11, artEle.artNr)
        updPstmt.setInt(12, artEle.varNr)
        updPstmt.setInt(13, artEle.gebiNr)
        updPstmt.setLong(14, parentTID)

        /*  To execute the query to update a record*/
        val result = updPstmt.executeUpdate()

      } else {

        pstmt.setLong(1, parentTID)
        pstmt.setLong(2, ordId)
        pstmt.setInt(3, artEle.artNr)
        pstmt.setInt(4, artEle.varNr)
        pstmt.setInt(5, artEle.gebiNr)
        pstmt.setInt(6, artEle.subSysNr)
        pstmt.setFloat(7, artEle.ordQty) // bestell_menge
        if (artEle.price == 0f) pstmt.setObject(8, null)
        else pstmt.setDouble(8, (artEle.price).toDouble) // price

        if (artEle.phyQty == 0f) pstmt.setObject(9, null) // Liefer_menge
        else pstmt.setFloat(9, artEle.phyQty)
        /*  To set the maintenance fields */
        pstmt.setString(10, trimmedUserId)
        pstmt.setTimestamp(11, DateUtil.utilDateToSqlTimestamp(new Date()))
        pstmt.setString(12, trimmedUserId)
        pstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date()))
        pstmt.setFloat(14, artEle.distQty) //VERTEILTE_MENGE
        pstmt.setString(15, artEle.artStatus)
        if (artEle.vorbest_id != 0 && artEle.isOrdRefExists) pstmt.setLong(16, artEle.vorbest_id)
        else pstmt.setLong(16, artEle.oldOrdNr)
        pstmt.setLong(17, projArtEntity.proArtId)
        if (artEle.we_menge == 0f) pstmt.setObject(18, null) // Liefer_menge
        else pstmt.setFloat(18, artEle.we_menge)
        if (artEle.we_box == 0f) pstmt.setObject(19, null) // Liefer_menge
        else pstmt.setFloat(19, artEle.we_box)
        pstmt.executeUpdate()
        log.debug("order article record successfully inserted ...")
      }

    } catch {
      case sqlE: SQLException => {
        log.error("insertArtOrdRecord/Update is failed for TID:" + parentTID + " and Article:  " ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertArtOrdRecord/Update is failed for TID:" + parentTID + " and Article: " ,e)
        result = -1
        throw e
      }
    } finally {

      if (isRecPstmt != null) isRecPstmt.close()
      if (updPstmt != null) updPstmt.close()
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } //end of insertArtOrdRecord   

  /**
   * Generate TID  for the table ZB_BESTELLUNG
   */
  def getTid(con: Connection): Long = {
    var seq: Long = -1;
    var tidPstmt: PreparedStatement = null
    try {
      if (con != null) {
        tidPstmt = con.prepareStatement(newTIDQuery)
        var rs = tidPstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("tid")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getTid is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getTid is failed:" ,e)
        throw e
      }
    } finally {
    } //end of try
    seq
  } //end of getTid

  /**
   * Generate new order number
   */
  def getOrdNr(con: Connection): Long = {
    var seq: Long = -1;
    var ordNrPstmt: PreparedStatement = null
    try {
      if (con != null) {
        ordNrPstmt = con.prepareStatement(newOrdNrQuery)
        var rs = ordNrPstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("ordNr")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getOrdNr is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getOrdNr is failed:" ,e)
        throw e
      }
    } finally {
    } //end of try
    seq
  } //end of getOrdNr

  /*
  * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
  */
  def isRecExists(parentTID: Long, ordId: Long, art: ProjectArtStockOrdEntity, con: Connection, pstmt: PreparedStatement): Boolean = {
    var result = false;
    try {
      if (con != null) {

        pstmt.setLong(1, parentTID)
        pstmt.setLong(2, ordId)
        pstmt.setInt(3, art.artNr)
        pstmt.setInt(4, art.varNr)
        pstmt.setInt(5, art.gebiNr)

        var rs = pstmt.executeQuery()

        while (rs.next()) {
          val cnt = rs.getInt("cnt")
          if (cnt > 0) result = true
        } //end of while  
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("isRecExists is failed:",sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("isRecExists is failed:" ,e)
        throw e
      }
    } finally {
    } //end of try
    result
  } //end of isRecExists

 
  /*
  * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
  */
  def checkOrderNrExists(art: ProjectArtStockOrdEntity, con: Connection) = {
    var tid = 0l
    var ordNr = 0l
    var pstmt: PreparedStatement = null
    var isOrdNrExists = false
    try {
      if (con != null) {
        pstmt = con.prepareStatement(checkStockOrdNrQry)
        pstmt.setLong(1, art.vorbest_id)

        var rs = pstmt.executeQuery()

        while (rs.next()) {
          isOrdNrExists = true
        } //end of while  
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("checkOrderNrExists is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("checkOrderNrExists is failed:" ,e)
        throw e
      }
    } finally {
    } //end of try
    isOrdNrExists
  } //end of checkOrderNrExists

  /** get all the open stock orders for Project Article  */
  /* def getProjArtStockDetails(projArtEntity: ProjectArtEntity, con: Connection): Int = {
    val pStmt = con.prepareStatement(getProArtStockDetailsQry)
    var rs: ResultSet = null
    val stockOrdList4Art = ListBuffer[ProjectArtStockOrdEntity]()
    try {
      log.debug("getProjArtStockDetails() : " + getProArtStockDetailsQry)

      pStmt.setLong(1, projArtEntity.proArtId)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val stockArtEnty = ProjectArtStockOrdEntity(rs.getInt("artNr"), rs.getInt("var"), rs.getInt("gebiNr"), rs.getInt("subsysNr"), rs.getLong("oldOrdNr"), rs.getString("ordStatus"), rs.getDate("ordDate"), rs.getDate("delDay"), rs.getInt("suppNr"), rs.getInt("dcNr"), rs.getLong("projId"), rs.getLong("projVlId"), rs.getLong("proArtId"), rs.getFloat("ordQty"), rs.getFloat("phyQty"), rs.getFloat("distQty"), rs.getFloat("price"), rs.getString("artStatus"), rs.getFloat("we_menge"), rs.getFloat("we_box"), rs.getLong("vorbest_id"))
        //stockArtEnty.newProjId = projArtEntity.targetProjId
       // stockArtEnty.newProjVlId = projArtEntity.targetProjVLId

        stockOrdList4Art.+=(stockArtEnty)
      } //end of while  
      projArtEntity.stockOrdList.++=(stockOrdList4Art)
    } catch {
      case sqlE: SQLException => {
        log.error("getProjArtStockDetails() operation is  failed:" + sqlE.printStackTrace())
      }
      case e: Exception => {
        log.error("getProjArtStockDetails() operation is failed:" + e.printStackTrace())
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    0
  } //end of chkReassignIsAllowed4Art
*/

  /** get all the open stock orders for Project Article List  */
  def getProjArtStockDetails(proArtList: ListBuffer[ProjectArtEntity]): Boolean = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val stockOrdList4Art = ListBuffer[ProjectArtStockOrdEntity]()
    val con = RootApp.datasource.getConnection()
    try {
      var proArtIds = ""
      proArtList.foreach(proArt => proArtIds = proArtIds + proArt.proArtId + ",")
      if (proArtIds.size > 1) {
        proArtIds = proArtIds.dropRight(1)
        pStmt = con.prepareStatement(getProArtStockDetailsQry(proArtIds))
        log.debug("getProjArtStockDetails() : " + getProArtStockDetailsQry(proArtIds))

        // pStmt.setLong(1, projArtEntity.proArtId)
        rs = pStmt.executeQuery()
        while (rs.next()) {
          val stockArtEnty = ProjectArtStockOrdEntity(rs.getInt("artNr"), rs.getInt("var"), rs.getInt("gebiNr"), rs.getInt("subsysNr"), rs.getLong("oldOrdNr"), rs.getString("ordStatus"), rs.getDate("ordDate"), rs.getDate("delDay"), rs.getInt("suppNr"), rs.getInt("dcNr"), rs.getLong("projId"), rs.getLong("projVlId"), rs.getLong("proArtId"), rs.getFloat("ordQty"), rs.getFloat("phyQty"), rs.getFloat("distQty"), rs.getFloat("price"), rs.getString("artStatus"), rs.getFloat("we_menge"), rs.getFloat("we_box"), rs.getLong("vorbest_id"))
          stockOrdList4Art.+=(stockArtEnty)
        } //end of while  

        val result = stockOrdList4Art.groupBy(_.oldProjArtId)
        proArtList.foreach { ele =>
          ele.stockOrdList.clear()
          result.get(ele.proArtId) match {
            case Some(x) => ele.stockOrdList.++=(result.get(ele.proArtId).get)
            case _       => /*Nothing to do*/
          }
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getProjArtStockDetails() operation is  failed:" ,sqlE)
      }
      case e: Exception => {
        log.error("getProjArtStockDetails() operation is failed:",e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    (stockOrdList4Art.size > 0)
  } //end of chkReassignIsAllowed4Art

  /** To find No of valid articles in a project*/
  def getProArticlesCount(): Long = {
    var projectArticleQuery = new StringBuffer

    if (proEnty.status == RootAppConstants.CLOSED) {
      projectArticleQuery = projectArtCountQuery("pa.gueltig_bis", "pro.zeitr_bis", false)
    } else {
      if (proEnty.validFrom.after(DateUtil.today)) {
        projectArticleQuery = projectArtCountQuery("pro.zeitr_von", "sysdate", false)
      } else {
        projectArticleQuery = projectArtCountQuery("sysdate", "sysdate", true)
      }
    }

    val getProjectArtCountQuery = projectArticleQuery + projectArtQueryOrderBy
    val con: Connection = RootApp.datasource.getConnection()
    val pStmt = con.prepareStatement(getProjectArtCountQuery)
    var rs: ResultSet = null
    var validArtCount = 0
    try {
      log.debug("getProjectArtCountQuery => " + getProjectArtCountQuery)
      pStmt.setLong(1, proEnty.proId)
      pStmt.setLong(2, proEnty.proId)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        validArtCount = rs.getInt("ArtCount")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getProArticlesCount()  failed:" ,sqlE)
         log.error(sqlE.getMessage(),sqlE)
     }
      case e: Exception => {
        log.error("getProArticlesCount()  failed:" ,e)
        log.error(e.getMessage(),e)
      }
    } finally {
      if (pStmt != null) pStmt.close
      if (rs != null) rs.close
      if (con != null) con.close
    } //end of finally
    validArtCount
  } //end of getProArticlesCount

  /**To get new sequence Id to insert a new record in ZB_PROJEKTARTIKEL_XD table */
  def getSeqId4ProjectArt(con: Connection): Long = {
    val pStmt = con.prepareStatement("SELECT HBL_SEQ01.NEXTVAL as projectArt_id FROM dual")
    var rs: ResultSet = null
    var projectArt_id = 0
    try {
      log.debug("getSeqId4ProjectArt() : SELECT HBL_SEQ01.NEXTVAL as projectArt_id FROM dual")
      rs = pStmt.executeQuery()
      while (rs.next()) {
        projectArt_id = rs.getInt("projectArt_id")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getSeqId4ProjectArt()  failed:" ,sqlE)
          log.error(sqlE.getMessage(),sqlE)
    }
      case e: Exception => {
        log.error("getProjectArt_Id()  failed:" ,e)
        log.error(e.getMessage(),e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    projectArt_id
  } //end of getSeqId4ProjectArt

  /**To get new sequence Id to insert a new record in zb_projekt_art_vl_xd*/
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
        log.error(sqlE.getMessage(),sqlE)
      }
      case e: Exception => {
        log.error("getSeqId4ProjectArtSL()  failed:" ,e)
        log.error(e.getMessage(),e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    projectArtSL_id
  } //end of getSeqId4ProjectArtSL

  /**Get EksgId by using puar */
  def getEksgId(puar: Int): Int = {
    val con = RootApp.datasource.getConnection()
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
        log.error(sqlE.getMessage(),sqlE)
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:",e)
        log.error(e.getMessage(),e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close
    } //end of finally
    eksgId
  } //end of getEksgId

  /**Check is article is eligible for reassign */
  def chkReassignIsAllowed4Art(projArtEntity: ProjectArtEntity, con: Connection): Int = {
    val pStmt = con.prepareStatement(chkReassignIsAllowedQry)
    var rs: ResultSet = null
    var proArtId = 0
    try {
      log.debug("chkReassignIsAllowed4Art() : " + chkReassignIsAllowedQry)

      pStmt.setInt(1, projArtEntity.artNo)
      pStmt.setInt(2, projArtEntity.varNo)
      pStmt.setInt(3, projArtEntity.gebiNo)
      pStmt.setLong(4, projArtEntity.targetProjId)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        proArtId = rs.getInt("proArtId")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("chkReassignIsAllowed4Art() operation is  failed:" ,sqlE)
      }
      case e: Exception => {
        log.error("chkReassignIsAllowed4Art() operation is failed:" ,e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    proArtId
  } //end of chkReassignIsAllowed4Art

  /**Check is article is eligible for reassign */
  def deleteOpenStockOrds(projArtEntity: ProjectArtEntity, projId: Long, con: Connection): Int = {
    val pStmt = con.prepareStatement(chkReassignIsAllowedQry)
    var rs: ResultSet = null
    var proArtId = 0
    try {
      log.debug("chkReassignIsAllowed4Art() : " + chkReassignIsAllowedQry)

      pStmt.setInt(1, projArtEntity.artNo)
      pStmt.setInt(2, projArtEntity.varNo)
      pStmt.setInt(3, projArtEntity.gebiNo)
      pStmt.setLong(4, projId)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        proArtId = rs.getInt("proArtId")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("chkReassignIsAllowed4Art() operation is  failed:" ,sqlE)
      }
      case e: Exception => {
        log.error("chkReassignIsAllowed4Art() operation is failed:" ,e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    proArtId
  } //end of chkReassignIsAllowed4Art

  /**
   * Query tO get all valid article in a project
   */

  def projectArtQuery(val4ProArtValidity: String, val4ProValidity: String, currValidPro: Boolean) = {

    var proArtQuery = new StringBuffer

    proArtQuery.append(""" SELECT DISTINCT art.sg_nummer as sortNo,
                    pa.art_nr as artNo,
                            pa.var as var,
                    pa.gebi_nr as gebiNo,
                    art.art_bez||' '||art.var_bez||' '||art.gebi as artDesc,
                      art.sorten_text artSort, 
                      art.groessen_text artSize,
                    pa.werbe_info as promotion,
                    pa.sonstige_info as info,
                    pavl.projekt_art_vl_xd_id as proArtSl,
                                pa.projektartikel_xd_id as proArtId, 
                                pa.gueltig_ab as validFrom,
                                pa.gueltig_bis as validTo,
                                provl.projekt_vl_xd_id as proSl,
                    pavl.export_kz as bcCurrent,
                    pa.letz_aend_dat_ibc,
                    pa.ibc_kz
                    
                             FROM 
                              ZB_PROJEKTARTIKEL_XD pa, 
                              ZB_ARTIKEL_VIEW art,
                              zb_projekte_xd pro,
                                zb_projekt_art_vl_xd pavl,
                                zb_projekte_vl_xd provl
                  WHERE 1=1
                              and pro.PROJEKT_XD_ID = ? 
                               and (? is null or pa.ibc_kz = ?)
                              and art.art_nr = pa.art_nr  
                              and pa.gebi_nr=art.gebi_nr
                              and pa.var =art.var
                                  and provl.projekt_xd_id=pro.projekt_xd_id
                              and art.kz_ek =1
                              and pa.PROJEKT_XD_ID=pro.PROJEKT_XD_ID
                                  and pa.projektartikel_xd_id=pavl.projektartikel_xd_id(+) """)
    if (currValidPro) {
      proArtQuery.append("""  and ((trunc(sysdate) > pa.gueltig_ab AND trunc(sysdate) BETWEEN maj_gueltig_ab AND maj_gueltig_bis) OR (trunc(sysdate) <= pa.gueltig_ab AND pa.gueltig_ab BETWEEN maj_gueltig_ab AND maj_gueltig_bis))  
                          and ((trunc(sysdate) > pa.gueltig_ab AND trunc(sysdate) BETWEEN mam_gueltig_ab AND mam_gueltig_bis) OR (trunc(sysdate) <= pa.gueltig_ab AND pa.gueltig_ab BETWEEN mam_gueltig_ab AND mam_gueltig_bis))  
                          and ((trunc(sysdate) > pa.gueltig_ab AND trunc(sysdate) BETWEEN max_gueltig_ab AND max_gueltig_bis) OR (trunc(sysdate) <= pa.gueltig_ab AND pa.gueltig_ab BETWEEN max_gueltig_ab AND max_gueltig_bis)) """)

    } else {
      proArtQuery.append(""" and trunc(""" + val4ProArtValidity + """) BETWEEN maj_gueltig_ab AND maj_gueltig_bis 
                             and trunc(""" + val4ProArtValidity + """) BETWEEN mam_gueltig_ab AND mam_gueltig_bis 
                             and trunc(""" + val4ProArtValidity + """) BETWEEN max_gueltig_ab AND max_gueltig_bis """)
    }

    proArtQuery.append("""        and  trunc(pa.gueltig_bis) >= trunc(""" + val4ProValidity + """)  
                              and trunc(pavl.gueltig_bis(+))>=trunc(sysdate) 
                  and trunc(pavl.gueltig_ab(+))<=trunc(sysdate+1)
                  and  (pa.art_nr,pa.gebi_nr,pa.var,pa.gueltig_bis) in  
                                 (select pa2.art_nr,pa2.gebi_nr,pa2.var,max(pa2.gueltig_bis) 
                                        from ZB_PROJEKTARTIKEL_XD pa2
                                        where 1=1
                                        and trunc(pa2.gueltig_bis) >= trunc(""" + val4ProValidity + """)
                                        and pa.PROJEKT_XD_ID=pro.PROJEKT_XD_ID
                                        and pa2.PROJEKT_XD_ID= ?
                                        group by pa2.art_nr,pa2.gebi_nr,pa2.var) """)

    proArtQuery
  }

  def projectArtCountQuery(val4ProArtValidity: String, val4ProValidity: String, currValidPro: Boolean) = {

    var proArtQuery = new StringBuffer

    proArtQuery.append(""" SELECT DISTINCT count(*) as ArtCount
                             FROM 
                              ZB_PROJEKTARTIKEL_XD pa, 
                              ZB_ARTIKEL_VIEW art,
                              zb_projekte_xd pro,
                                zb_projekt_art_vl_xd pavl,
                                zb_projekte_vl_xd provl
                  WHERE 1=1
                              and pro.PROJEKT_XD_ID = ? 
                              and art.art_nr = pa.art_nr  
                              and pa.gebi_nr=art.gebi_nr
                              and pa.var =art.var
                                  and provl.projekt_xd_id=pro.projekt_xd_id
                              and art.kz_ek =1
                              and pa.PROJEKT_XD_ID=pro.PROJEKT_XD_ID
                                  and pa.projektartikel_xd_id=pavl.projektartikel_xd_id(+) """)
    if (currValidPro) {
      proArtQuery.append("""  and ((trunc(sysdate) > pa.gueltig_ab AND trunc(sysdate) BETWEEN maj_gueltig_ab AND maj_gueltig_bis) OR (trunc(sysdate) <= pa.gueltig_ab AND pa.gueltig_ab BETWEEN maj_gueltig_ab AND maj_gueltig_bis))  
                          and ((trunc(sysdate) > pa.gueltig_ab AND trunc(sysdate) BETWEEN mam_gueltig_ab AND mam_gueltig_bis) OR (trunc(sysdate) <= pa.gueltig_ab AND pa.gueltig_ab BETWEEN mam_gueltig_ab AND mam_gueltig_bis))  
                          and ((trunc(sysdate) > pa.gueltig_ab AND trunc(sysdate) BETWEEN max_gueltig_ab AND max_gueltig_bis) OR (trunc(sysdate) <= pa.gueltig_ab AND pa.gueltig_ab BETWEEN max_gueltig_ab AND max_gueltig_bis)) """)

    } else {
      proArtQuery.append(""" and trunc(""" + val4ProArtValidity + """) BETWEEN maj_gueltig_ab AND maj_gueltig_bis 
                             and trunc(""" + val4ProArtValidity + """) BETWEEN mam_gueltig_ab AND mam_gueltig_bis 
                             and trunc(""" + val4ProArtValidity + """) BETWEEN max_gueltig_ab AND max_gueltig_bis """)
    }

    proArtQuery.append("""        and  trunc(pa.gueltig_bis) >= trunc(""" + val4ProValidity + """)  
                             -- and trunc(pavl.gueltig_bis)>=trunc(sysdate) 
                 -- and trunc(pavl.gueltig_ab)<=trunc(sysdate+1)
                  and  (pa.art_nr,pa.gebi_nr,pa.var,pa.gueltig_bis) in  
                                 (select pa2.art_nr,pa2.gebi_nr,pa2.var,max(pa2.gueltig_bis) 
                                        from ZB_PROJEKTARTIKEL_XD pa2
                                        where 1=1
                                        and trunc(pa2.gueltig_bis) >= trunc(""" + val4ProValidity + """)
                                        and pa.PROJEKT_XD_ID=pro.PROJEKT_XD_ID
                                        and pa2.PROJEKT_XD_ID= ?
                                        group by pa2.art_nr,pa2.gebi_nr,pa2.var) """)

    proArtQuery
  }

  val projectArtQueryOrderBy = """  ORDER BY art.sg_nummer,pa.art_nr """

  val artUpdPro_art_vl_xdIfProNtStrted = """ 
                    UPDATE zb_projekt_art_vl_xd pavl 
                      SET pavl.export_kz = 2 
                      WHERE 
                      TRUNC(pavl.gueltig_ab) > ?
                      AND (pavl.export_kz = 1 OR pavl.export_kz = 0) 
                      AND pavl.projektartikel_xd_id IN ( 
                          SELECT pa.projektartikel_xd_id 
                          FROM zb_projektartikel_xd pa 
                          WHERE 
                          pa.projektartikel_xd_id = ?
                          AND TRUNC(pa.gueltig_bis) > ? )
                  """
  val artUpdPro_art_vl_xdIfProStrted = """ 
        UPDATE zb_projekt_art_vl_xd avl 
          SET avl.export_kz = 2 
          WHERE 
          (avl.export_kz = 1 OR avl.export_kz = 0) 
          AND TRUNC(avl.gueltig_bis) > TRUNC(:terminateDate) 
          AND avl.projektartikel_xd_id IN ( 
          SELECT a.projektartikel_xd_id 
          FROM zb_projektartikel_xd a 
          WHERE 
          a.projektartikel_xd_id = :projectArticleId 
          AND TRUNC(a.gueltig_bis) > TRUNC(:terminateDate) ) 
    """

  val artUpdateProjektartikel_xd = """ 
                       UPDATE zb_projektartikel_xd pa 
                        SET pa.gueltig_bis = ?
                        WHERE 
                        TRUNC(pa.gueltig_bis) > ?
                        AND pa.projektartikel_xd_id = ?  
                        """

  val artDelFrmProjektartikel_xd = """ 
                      DELETE FROM zb_projektartikel_xd pa 
                          WHERE 
                          TRUNC(pa.gueltig_ab) > ?
                          AND pa.projektartikel_xd_id = ?
                          AND pa.projektartikel_xd_id NOT IN ( 
                              SELECT pa2.projektartikel_xd_id 
                              FROM zb_projekt_art_vl_xd pavl, zb_projektartikel_xd pa2 
                              WHERE 
                              pa2.projektartikel_xd_id = pavl.projektartikel_xd_id 
                              AND pa2.projektartikel_xd_id = ?
                              AND pavl.export_kz = 1
                        ) 
                        """
  val artDelFrmProjekt_art_vl_xd = """ 
                        DELETE FROM zb_projekt_art_vl_xd pavl 
                              WHERE 
                              TRUNC(pavl.gueltig_ab) > ?
                              AND pavl.export_kz != 1 
                              AND pavl.projektartikel_xd_id IN ( 
                                SELECT pa.projektartikel_xd_id 
                                FROM zb_projektartikel_xd pa 
                                WHERE 
                                pa.projektartikel_xd_id = ? 
                                AND TRUNC(pa.gueltig_bis) > ?
                            ) 
                            """
  val findOrdDayOpenPreOrdForProArtQuery = """ 
        SELECT DISTINCT
             stock.vorbest_xd_id,
             stock.bestell_nr,
             stock.liefer_dat,
             stock.lief_nr,
             stock.lager_lief_nr,
             stock.bestell_status,
             stock_art.vorbest_art_xd_id,
             stock_art.projektartikel_xd_id,
             stock_art.bestell_menge,
             stock_art.liefer_menge,
             stock_art.verteilte_menge,
             stock_art.pers_nr_sperr,
             li.match_name
             FROM zb_bestellung stock, zb_lief_bestellung stock_art, li_lieferant li
           WHERE  
             stock.tid = stock_art.tid
             AND stock.lief_nr = li.lief_nr
             AND stock.bestell_typ = 'STOC' 
             AND stock.bestell_status = 'EXP'
             AND stock_art.projektartikel_xd_id = ? 
             AND UPPER(NVL(stock_art.artikel_status,'NEW')) != 'CLO' 
             ORDER BY stock.bestell_nr                
      
                              """

  val warsql = """
                  select MELDUNG from MA_T_MA575F00 where session_id  = ? 
                          union 
                  select error_text MELDUNG from ZB_T_EXPORTFEHLER 
                    where session_id =  ?
                        and   error_text is not null 
              """

  val getProbyId = """
                 select pro.zeitr_von as validFrom,
                   pro.zeitr_bis as validUntil, 
                           pro.projekt_name as proName,
                         pro.kz_sortiment_typ as proType,
                         pro.eksg_xd_id as puar,
                   pro.status as status,  
                           provl.projekt_vl_xd_id as proSl,
                           pro.PORT1 as portTime1,
                           pro.PORT2 as portTime2,
                           pro.COT1 as COT1,
                           pro.COT2 as COT2,
                           pro.MOQPERCENTAGE as MOQPERCENTAGE,
                           pro.is_auto_exp_allowed as isAutoExpAllowed,
                           pro.PUSH_THROUGH PUSH_THROUGH,
                           pro.WS_EXPORT as WS_EXPORT,
                          pro.AUTOEXP_PORT1_STATUS as AUTOEXP_PORT1_STATUS,
                    pro.AUTOEXP_PORT2_STATUS as AUTOEXP_PORT2_STATUS
             
                from zb_projekte_xd pro,
                        zb_projekte_vl_XD proVl 
                where 1=1
                  and pro.projekt_xd_id=proVl.projekt_xd_id
                  and pro.projekt_xd_id = ?
    
               """

  /**
   * Query tO insert new project into zb_projekte_xd
   */
  val insertProArt_XD_Query = """
              insert into zb_projektartikel_xd 
                (
              projektartikel_xd_id
              ,sonstige_info
              ,werbe_info
              ,sortierung
              ,gueltig_ab
              ,gueltig_bis
              ,art_nr
              ,var
              ,gebi_nr
              ,projekt_xd_id
              ,erst_pers_nr
                    ,erst_dat
              ,aend_pers_nr
                    ,letz_aend_dat
                    ,ibc_kz
                    , letz_aend_dat_ibc
              ) 
              values (
                   ?  --projectart_xd_id_seqid
                            ,?  --info
                          ,?  --promotion info
                          ,?  -- sort text
                    ,?  --valid from
                          ,?  --valid until
                   ,?  -- art
                   ,?  --var
                   ,?  --gebi no
                           ,?  --project id
                   ,?  --CreatedPerson
                   ,?  --creation date 
                   ,?  --last modified person
                   ,?  --LastModified date
                   ,?  -- Article block 
                   ,?  -- letz_aend_dat_ibc
                               
                     )
                        """
  /**
   * Query tO insert new project into zb_projekte_vl_xd
   */
  val insertProArt_VL_XD_Query = """
              insert into zb_projekt_art_vl_xd 
                (
               projekt_art_vl_xd_id
              ,gueltig_ab
              ,gueltig_bis
              ,export_kz
              ,export_session_id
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
                           ,?  --export_session_id
                   ,?  --project article id
                           ,?  --project sales line id
                   ,?  --CreatedPerson
                   ,?  --creation date 
                   ,?  --last modified person
                   ,?  --LastModified date
                     )
                        """

  val articleHasOrderSchemeQuery = """
        SELECT osa.BEST_SCHEMA_XD_ID, 
              osa.gueltig_ab ,osa.gueltig_bis  
              from  ZB_BEST_SCHEMA_ART_VL_XD osavl  
              inner join  ZB_BEST_SCHEMA_ARTIKEL_XD osa  
              on osavl.BEST_SCHEMA_ARTIKEL_XD_ID=osa.BEST_SCHEMA_ARTIKEL_XD_ID  
              inner join ZB_BEST_SCHEMA_XD os  
              on osa.BEST_SCHEMA_XD_ID=os.BEST_SCHEMA_XD_ID,  
              ZB_BEST_SCHEMA_GRP_XD osg,  ZB_BEST_SCHEMA_GRP_VL_XD osgvl   
              where  os.BEST_SCHEMA_GRP_XD_ID=osg.BEST_SCHEMA_GRP_XD_ID  
              and osavl.BEST_SCHEMA_GRP_VL_XD_ID=osgvl.BEST_SCHEMA_GRP_VL_XD_ID 
              AND osa.art_nr = ? 
              AND osa.gebi_nr = ?
              AND osa.var = ?
              AND osg.EKSG_XD_ID =?
              AND osgvl.VL_ID = ? 
              AND ( ? BETWEEN osa.gueltig_ab and osa.gueltig_bis 
              OR ? BETWEEN osa.gueltig_ab and osa.gueltig_bis 
              OR (? <= osa.gueltig_ab AND ? >= osa.gueltig_bis)) 
              ORDER BY osa.gueltig_ab 
     """

  val preOrderProArtSLQuery = """
        SELECT MAX(stock2.liefer_dat) as preOrdDate
        FROM zb_bestellung stock2 
        WHERE  
        (stock2.liefer_dat, stock2.vorbest_xd_id) IN ( 
            SELECT MAX(stock.liefer_dat), stock.vorbest_xd_id 
            FROM zb_bestellung stock, zb_lief_bestellung stock_art 
            WHERE 
            stock.bestell_status = ?
            AND stock.tid = stock_art.tid 
            AND stock.bestell_typ = ?
            AND stock_art.projektartikel_xd_id = ? 
            AND stock.projekt_vl_xd_id = ?
            AND stock.liefer_dat > ?
            GROUP BY stock.vorbest_xd_id
        )
    """

  val del4rmProArtSLQuery = """
    delete zb_projekt_art_vl_xd where projekt_art_vl_xd_id = ?
    """

  val getproSLInfoIfNotProStrted = """
      select prosl.VL_ID as sl,
              max(pa.gueltig_ab) as validFrom,
          max(pa.gueltig_bis) as validUntil
            from
              ZB_PROJEKT_ART_VL_XD pa,
              ZB_PROJEKTE_VL_XD prosl 
          where
              pa.PROJEKT_VL_XD_ID=prosl.PROJEKT_VL_XD_ID 
              and pa.PROJEKTARTIKEL_XD_ID=? 
          group by
              prosl.VL_ID
    """

  val getproSLInfoIfProStrted = """
        select prosl.VL_ID as sl,
              max(pa.gueltig_ab) as validFrom,
          max(pa.gueltig_bis) as validUntil
          from
              ZB_PROJEKT_ART_VL_XD pa,
              ZB_PROJEKTE_VL_XD prosl 
          where
              pa.PROJEKT_VL_XD_ID=prosl.PROJEKT_VL_XD_ID 
              and pa.PROJEKTARTIKEL_XD_ID=? 
              and trunc(pa.gueltig_bis)>=trunc(sysdate) 
              and trunc(pa.gueltig_ab)<=trunc(sysdate+1) 
          group by
              prosl.VL_ID

    """

  val UpdateProArtQuery = """
    UPDATE zb_projektartikel_xd SET
          sonstige_info =?,
          werbe_info =?,
          gueltig_bis =?,
          aend_pers_nr =?,
          letz_aend_dat =?,
          ibc_kz = ?,
          letz_aend_dat_ibc = ?
          WHERE projektartikel_xd_id = ?
    """

  val UpdProArtSlQuery = """
      UPDATE zb_projekt_art_vl_xd 
          set gueltig_bis =? ,
          export_kz=?, 
          export_session_id=?,
          aend_pers_nr=?,
          letz_aend_dat=? 
          where projekt_art_vl_xd_id = ?
               """
  val findNewPreOrdsQuery = """
   SELECT stock_art.projektartikel_xd_id as proArtId, stock_art.bestell_nr as ordNum
         FROM zb_bestellung stock, zb_lief_bestellung stock_art
         WHERE 
         stock.bestell_status = 'NEW'
         AND stock.tid = stock_art.tid
         AND stock.bestell_typ = 'STOC'
         AND stock_art.projektartikel_xd_id = ?
               """

  val getProArtSlId = """
                SELECT DISTINCT prosl.vl_id as slUserID,
                  pasl.projekt_art_vl_xd_id as proartslId
                FROM 
                ZB_PROJEKT_ART_VL_XD pasl,
                ZB_PROJEKTARTIKEL_XD pa,
                ZB_PROJEKTE_VL_XD prosl 
                WHERE 1=1
                and pasl.PROJEKTARTIKEL_XD_ID=pa.projektartikel_xd_id
                and pa.PROJEKT_XD_ID=prosl.PROJEKT_XD_ID
                and prosl.PROJEKT_VL_XD_ID=pasl.PROJEKT_VL_XD_ID
                and pasl.projektartikel_xd_id =? 
              """

  val chkArtInOtherProj = """
          select distinct pa.gueltig_ab as validFrom,
            pa.gueltig_bis as validTo,
            pro.projekt_name as projName
           from
            ZB_PROJEKTARTIKEL_XD pa 
           inner join
            ZB_PROJEKTE_XD pro 
             on pa.PROJEKT_XD_ID=pro.PROJEKT_XD_ID 
           where
            pa.art_nr=?
            and pa.var=? 
            and pa.gebi_nr=?
            and (
             ? between pa.gueltig_ab and pa.gueltig_bis 
             or ? between pa.gueltig_ab and pa.gueltig_bis 
             or ? <=pa.gueltig_ab 
             and ? >=pa.gueltig_bis)
     """

  val chkReassignIsAllowedQry = """
       select projektartikel_xd_id proArtId from zb_projektartikel_xd where art_nr = ? and var=? and gebi_nr =? 
                          and projekt_xd_id = ?
                          and trunc(gueltig_ab) <= trunc(sysdate)
                          and trunc(gueltig_bis) = trunc(sysdate)
                  and rownum = 1
      """

  /*
  * update query for the price and qty on ZB_LIEF_BESTELLUNG table based on the given  articles id  
  */
  var updateQuery = """ 
        UPDATE zb_lief_bestellung set
          bestell_menge = ? 
          , ek_preis_eur = ?
          ,LIEFER_MENGE = ?
          ,aend_pers_nr = ?
          ,letz_aend_dat= ?
          ,VERTEILTE_MENGE = ?
          ,ARTIKEL_STATUS = ?
          , PROJEKTARTIKEL_XD_ID = ?
          , WE_MENGE = ?
          , WE_BOX = ?
          where art_nr = ? and var = ? and gebi_nr = ? and tid = ?
          """

  /**
   * Query to insert a new STOC order record in zb_bestellung ( Header record ).
   */
  def getInsertHeaderTabQuery: String = {
    var insertPredQuery = """
      insert into ZB_BESTELLUNG(tid,                                                               
          BESTELL_NR,                                                                      
          BESTELL_TYP,                                                                     
          BESTELL_DAT ,                                                                    
          LIEFER_DAT,                                                                      
          ERSTE_ZWEITE_LIEF_KZ,                                                            
          LIEF_NR,                                                                         
          LAGER_LIEF_NR,                                                                   
          STATUS ,                                                                         
          BESTELL_STATUS ,                                                                 
          BESTELL_ART, 
        PROJEKT_XD_ID,                                                                   
          PROJEKT_VL_XD_ID  ,                                                              
          HIER_LFD   ,                                                                     
          HIER_LFD_VL  ,                                                                   
          ZEITPUNKT_MARKT_IMPORT,                                                          
          LIEFER_DAT_NAECHST,                                                              
          LIEF_DAT_NAECHST_MARKT_ABW ,                                                     
          FAX_STATUS ,                                                                     
          KOMMENTAR ,                                                                       
          ERST_PERS_NR ,                                                                   
          ERST_DAT   ,                                                                     
          AEND_PERS_NR ,                                                                   
          LETZ_AEND_DAT ,
        EKSG_XD_ID ,
        VORBEST_XD_ID
      ) values(
       ?      --  TID          1
        ,?      --  BESTELL_NR   2                                                        
        ,'STOC'     --  BESTELL_TYP                                                         
        ,?      --  BESTELL_DAT  3                                                      
        ,?          --  LIEFER_DAT   4                                                       
        ,null       --  ERSTE_ZWEITE_LIEF_KZ                                               
        ,?          --  LIEF_NR    5                                                     
        ,?          --  LAGER_LIEF_NR   6                                                  
        ,'INITIAL'  --  STATUS                                                             
        ,?       --  BESTELL_STATUS  7                                                   
        ,null       --  BESTELL_ART
      ,?          --  PROJEKT_XD_ID    8                                                     
        ,?          --  PROJEKT_VL_XD_ID 9                                                       
        ,null       --  HIER_LFD    (store id)                                              
        ,null       --  HIER_LFD_VL                                                        
        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
        ,null       --  LIEFER_DAT_NAECHST                                                 
        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
        ,null       --  FAX_STATUS                                                         
        ,null       --  KOMMENTAR                                                          
        ,?          --  ERST_PERS_NR  10                                                        
        ,?          --  ERST_DAT      11                                                       
        ,?          --  AEND_PERS_NR  12                                                       
        ,?         --  LETZ_AEND_DAT 13
        ,?         --  EKSG_XD_ID  14
      ,?)     --  VORBEST_XD_ID  15
     """
    insertPredQuery
  } //end of getInsertSTASQuery

  /**
   * Query to insert a new STOC order record into zb_lief_bestellung (  chiled  record)
   */
  def getInsertZLBTabQuery: String = {
    var insertPredQuery = """
        insert into zb_lief_bestellung                                  
        (                                                               
        TID                            ,                                
        BESTELL_NR                     ,                                
        BESTELL_TYP                    ,                                
        ART_NR                         ,                                
        VAR                            ,                                
        GEBI_NR                        ,                                
        SUBSYS_ART_NR                  ,                                
        SOLL_MENGE                     ,                                
        BESTELL_MENGE                  ,                                
        EK_PREIS_EUR                   ,                                
        EK_PREIS_UKZ                   ,                                
        EK_PREIS                       ,                                
        LIEFER_MENGE                   ,                                
        ERST_PERS_NR                   ,                                
        ERST_DAT                       ,                                
        AEND_PERS_NR                   ,                                
        LETZ_AEND_DAT                  ,                                
        VERTEILTE_MENGE                ,                                
        ARTIKEL_STATUS                 ,                                
        PERS_NR_SPERR                  ,                                
        BESTELL_MENGE_LETZT            ,                                
        EK_PREIS_EUR_LETZT             ,                                
        VORBEST_XD_ID                  ,                                
        VORBEST_ART_XD_ID              ,                                
        PROJEKTARTIKEL_XD_ID           ,                                
        MARKT_BEST_LIEF_XD_ID          ,                                
        MARKT_BESTELL_ART_XD_ID        ,                                
        MARKT_BEST_LIEF_ART_XD_ID      ,                                
        MARKT_BESTELL_ART_LIEF_XD_ID   ,                                
        BESTELLUNG_XD_ID           ,
          WE_MENGE             ,
          WE_BOX
        )                                                               
        values                                                          
        (                                                               
           ?                  ---TID          1                          
          ,?                  ---BESTELL_NR   2                          
          ,'STOC'                     ---BESTELL_TYP                    
          ,?                  ---ART_NR      3                            
          ,?                  ---VAR          4                          
          ,?                  ---GEBI_NR       5                          
          ,?                  ---SUBSYS_ART_NR   6                       
          ,null                   ---SOLL_MENGE                             
            ,?                  ---BESTELL_MENGE   7                     
          ,?                  ---EK_PREIS_EUR     8                      
            ,null               ---EK_PREIS_UKZ                         
          ,null               ---EK_PREIS                               
            ,?                  ---LIEFER_MENGE    9                     
          ,?                  ---ERST_PERS_NR    10                       
          ,?                  ---ERST_DAT         11                      
          ,?                  ---AEND_PERS_NR       12                    
          ,?                  ---LETZ_AEND_DAT       13                   
          ,?                    ---VERTEILTE_MENGE   14                    
          ,?                  ---ARTIKEL_STATUS   15                      
          ,null               ---PERS_NR_SPERR                          
          ,null               ---BESTELL_MENGE_LETZT                    
          ,null               ---EK_PREIS_EUR_LETZT                     
          ,?                  ---VORBEST_XD_ID      16                       
          ,null               ---VORBEST_ART_XD_ID                      
          ,?                  ---PROJEKTARTIKEL_XD_ID 17                 
          ,null               ---MARKT_BEST_LIEF_XD_ID                  
          ,null               ---MARKT_BESTELL_ART_XD_ID                
          ,null               ---MARKT_BEST_LIEF_ART_XD_ID              
          ,null               ---MARKT_BESTELL_ART_LIEF_XD_ID           
          ,null               ---BESTELLUNG_XD_ID
            ,?                  ---WE_MENGE       18         
          ,?                  ---WE_BOX         19
                                                                        
        )                                                               
      """
    insertPredQuery
  } //end of getInsertSTASQuery

  /* Query to get the TID of ZB_BESTELLUNG table*/
  var newTIDQuery = "SELECT TID_SEQ.NEXTVAL as tid FROM dual"

  /* Query to get the NEW ORDER NUMBER . the -1 is done to avoid any duplication from the legacy sequence generation. refer to : generateUniqueOrderNumber() */
  var newOrdNrQuery = "  select HBJ_SEQ02.nextval + (c02k01.C02P02_GET_PAR_N('ZB','BEST_NR_ADD', 99000000 )-1) ordNr from dual"

  var isRecExistQuery: String = """
            select count(*) as cnt  from zb_lief_bestellung zlb
            where  zlb.tid        = ? 
            and    zlb.bestell_nr = ?
            and    zlb.art_nr     = ?
            and    zlb.var        = ?
            and    zlb.gebi_nr    = ?

        """
  var closeStocArtQry = """ UPDATE zb_lief_bestellung stock set stock.ARTIKEL_STATUS = ? , stock.AEND_PERS_NR = ?, stock.LETZ_AEND_DAT = ?
                WHERE stock.art_nr = ? AND stock.var = ? AND stock.gebi_nr = ? 
                AND stock.bestell_nr = ?
              """
  var deleteStocArtQry = """ DELETE FROM zb_lief_bestellung stock WHERE stock.art_nr = ? AND stock.var = ? AND stock.gebi_nr = ? AND stock.bestell_nr = ? """
  /*  var getProArtStockDetailsQry = """
                   select 
                   zb.bestell_nr          oldOrdNr
                  ,zb.bestell_dat         ordDate
                  ,zb.liefer_dat          delDay
                  ,zb.lief_nr             suppNr
                  ,zb.lager_lief_nr       dcNr
                  ,zb.bestell_status      ordStatus
                  ,zb.projekt_xd_id       projId
                  ,zb.projekt_vl_xd_id    projVlId
                  
                  ,zlb.art_nr             artNr
                  ,zlb.var                var
                  ,zlb.gebi_nr            gebiNr
                    ,zlb.subsys_art_nr      subsysNr
                  ,zlb.bestell_menge      ordQty
                  ,zlb.liefer_menge       phyQty
                  ,zlb.verteilte_menge    distQty
                  ,zlb.ek_preis_eur       price
                  ,zlb.artikel_status     artStatus
                    ,zlb.we_menge     we_menge
                    ,zlb.we_box       we_box
                                    ,zlb.projektartikel_xd_id       proArtId
                                    ,zb.vorbest_xd_id vorbest_id
                  from
                  zb_bestellung zb,
                  zb_lief_bestellung zlb
                  where 1=1
                  and zb.tid=zlb.tid
                  and zb.bestell_typ='STOC'
                  and  zlb.projektartikel_xd_id = ? 
                  and nvl(zlb.artikel_status,'NEW') !='CLO'
    """
  */
  def getProArtStockDetailsQry(proArtIds: String) = {
    """
                   select 
                   zb.bestell_nr          oldOrdNr
                  ,zb.bestell_dat         ordDate
                  ,zb.liefer_dat          delDay
                  ,zb.lief_nr             suppNr
                  ,zb.lager_lief_nr       dcNr
                  ,zb.bestell_status      ordStatus
                  ,zb.projekt_xd_id       projId
                  ,zb.projekt_vl_xd_id    projVlId
                  
                  ,zlb.art_nr             artNr
                  ,zlb.var                var
                  ,zlb.gebi_nr            gebiNr
                    ,zlb.subsys_art_nr      subsysNr
                  ,zlb.bestell_menge      ordQty
                  ,zlb.liefer_menge       phyQty
                  ,zlb.verteilte_menge    distQty
                  ,zlb.ek_preis_eur       price
                  ,zlb.artikel_status     artStatus
                    ,zlb.we_menge     we_menge
                    ,zlb.we_box       we_box
                    ,zlb.projektartikel_xd_id       proArtId
                    ,zb.vorbest_xd_id vorbest_id
                  from
                  zb_bestellung zb,
                  zb_lief_bestellung zlb
                  where 1=1
                  and zb.tid=zlb.tid
                  and zb.bestell_typ='STOC'
                  and  zlb.projektartikel_xd_id in (""" + proArtIds + """) 
                  and nvl(zlb.artikel_status,'NEW') !='CLO'
    """
  }

  var checkStockOrdExistsQry = """
                      select tid tid, bestell_nr ordNr from zb_bestellung zb where  1=1 
                             and zb.BESTELL_TYP  = 'STOC' 
                             AND zb.BESTELL_DAT = ? 
                             AND zb.liefer_dat  = ?
                             AND zb.lief_nr = ?
                             and zb.LAGER_LIEF_NR  = ? 
                             and zb.vorbest_xd_id = ?
                             and zb.projekt_xd_id = ?
     """
  var checkStockOrdNrQry = """
                      select tid tid, bestell_nr ordNr from zb_bestellung zb where  1=1 
                             and zb.BESTELL_TYP  = 'STOC' 
                             and zb.bestell_nr = ?
     """

  var getStockOrdTid =""" 
                      select tid tid from zb_lief_bestellung where bestell_nr =? and art_nr=? and var=? and gebi_nr=?
    """
  
 var updateTid = """ update zb_bkz_verteilung set tid_lief =?, projektartikel_xd_id = ? where tid_lief =? and art_nr =? and var=? and gebi_nr =? 
  """
  
}//end of ProjectGlue