package net.metrosystems.ufm.orderschema.entity

import java.sql.CallableStatement
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil._
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.orderschema.osdefinition.entity.OSDefinitionFilterEntity
import net.metrosystems.ufm.orderschema.osdefinition.entity.OsDetailsArticleEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootAppGlue

@serializable
class OSGlue(filterOpt: Option[OSDefinitionFilterEntity] = None, var filterDate:Option[Date] = None) extends DBGlue[OSGroupEntity] {
  def defaultMapping = (rs: ResultSet) => OSGroupEntity(Option(rs.getInt("OSG_ID")),
    rs.getString("OSG_NAME"),
    Option(rs.getInt("PUAR")))

  def articleMapping = (rs: ResultSet) => new OsDetailsArticleEntity(rs.getInt("artNr"), 
      if(rs.getString("art_bez") == null) "" else rs.getString("art_bez"), 
      if(rs.getString("sorten_text") == null) "" else rs.getString("sorten_text"), 
      rs.getInt("varNr"), rs.getInt("gebiNr"), 
      rs.getDate("validFrom"), rs.getDate("validTill"), false, rs.getInt("osId"), rs.getInt("osArtId"), rs.getInt("osArtVlId"), rs.getInt("OsGrpVLId"),
      ""
      ,0
      ,rs.getString("sizetext")
//      ,rs.getString("promotion")
      ,0)

  def groupDefMapping = (rs: ResultSet) => new OSGroupDefEntity(Option(rs.getInt("DEF_ID")),
    Option(rs.getInt("GROUP_ID")),
    "",
    if (rs.getString("DEF_COMMENT") == null) "" else rs.getString("DEF_COMMENT"), rs.getBoolean("HOLIDAY"),
    rs.getDate("VALID_FROM"),
    if (isInfiniteSqlDate(rs.getDate("VLID_TILL"))) null else rs.getDate("VLID_TILL"))

  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head

  def save() = {}
  def save(entitiy: OSGroupEntity) = {}
  def update(entity: OSGroupEntity) = {}

  def loadGroup(osGroupID: Int): List[OSGroupEntity] = {
    _load("select  BEST_SCHEMA_GRP_XD_ID OSG_ID, BEST_SCHEMA_GRP_BEZ OSG_NAME, EKSG_XD_ID PUAR from zb_best_schema_grp_xd where BEST_SCHEMA_GRP_XD_ID = ? ",
      List(osGroupID))
  } //end of loadGroup	

  /**
   * To load all the OSGorups
   */
  def loadAllOSGorups(puar: Int, validFrom: java.sql.Date, isWithOutDefRequired: Boolean = true): List[OSGroupEntity] = {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var liResult: List[OSGroupEntity] = List()
    var sortedLi: List[OSGroupEntity] = List()
    
    try {
      log.debug("Input params: puar:" + puar + " validFrom:" + validFrom)
      pStmt = con.prepareStatement(osgWithDefsQuery.toString())

      pStmt.setDate(1, validFrom) //;new java.sql.Date(getNextDayDate.getTime()));
      pStmt.setDate(2, validFrom)
      pStmt.setInt(3, puar)
      pStmt.setInt(4, RootApp.vl_HierLfd)
      val rs1 = pStmt.executeQuery()
      while (rs1.next()) { liResult ::= OSGroupEntity(Option(rs1.getInt("OSG_ID")), rs1.getString("OSG_NAME"), Option(rs1.getInt("PUAR"))) } //end of while
      if (rs1 != null) rs1.close()

      if (isWithOutDefRequired) {
        pStmt = con.prepareStatement(osgWithoutDefsQuery.toString())
        pStmt.setInt(1, puar)
        pStmt.setInt(2, RootApp.vl_HierLfd)
        val rs2 = pStmt.executeQuery()
        while (rs2.next()) { liResult ::= OSGroupEntity(Option(rs2.getInt("OSG_ID")), rs2.getString("OSG_NAME"), Option(rs2.getInt("PUAR"))) } //end of while
        if (rs2 != null) rs2.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("loadAllOSGorups is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("loadAllOSGorups is failed:" ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of try
    log.debug("Fetched list of OS groups:" + liResult)
    
    /* Sort with group name, and asign a row id*/
    sortedLi = sortedLi.++:(liResult.sortBy(_.name))    
    //for(ele <- sortedLi) { ele.rowId_=(sortedLi.indexOf(ele) + 1) }
    
    sortedLi
  } //end of loadOrderReportsParam

  /**
   * To load the OS definition based on the given definition id
   */
  def loadOSDef(defId: String): ListBuffer[OSGroupDefEntity] = {
    var lbDef = new ListBuffer[OSGroupDefEntity]()
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    try {
      /* Get the def records and add it to respective groups */
      if (defId != null && !defId.trim().equals("")) {
        var defQuery = osgDefQuery + defId + ")"
        pStmt = con.prepareStatement(defQuery.toString())

        val rs = pStmt.executeQuery()
        while (rs.next()) { lbDef.append(groupDefMapping(rs)) } //end of while 

        if (rs != null) rs.close()
      } //end of result check.	
    } catch {
      case sqlE: SQLException => {
        log.error("load OS Def is failed for def ID:" + defId ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("load OS Def is failed for def ID:" + defId ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of try
    
    lbDef.sortBy(_.validFrom).foreach(osgDef => osgDef.rowId_=(lbDef.indexOf(osgDef) + 1))
    lbDef
  } //end of loadOSDef

  /**
   * To load the OS definitions related to given group id.
   */
  def loadOSDefs(groupId: String): ListBuffer[OSGroupDefEntity] = {
    var lbDef = new ListBuffer[OSGroupDefEntity]()
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    try {
      
      val filterValidFrom = filterOpt match {        
        case Some(x) => filterOpt.get.validFrom
        case _ => if(filterDate != None) filterDate.get else getNextDayDate()
      }   
      log.debug("Selected filter valid from date:" + filterValidFrom)
             
      /* Get the def records and add it to respective groups */
      if (!groupId.trim().equals("")) {
        var defQuery = osgDefsQuery + groupId + ") order by valid_from"
        log.debug("def query:" + defQuery)
        pStmt = con.prepareStatement(defQuery.toString())
        
        pStmt.setDate(1,  toSqlDate(filterValidFrom))
        pStmt.setDate(2,  toSqlDate(filterValidFrom))
        
        val rs = pStmt.executeQuery()
        while (rs.next()) { lbDef.append(groupDefMapping(rs)) } //end of while 
        if (rs != null) rs.close()
      } //end of result check.	
    } catch {
      case sqlE: SQLException => {
        log.error("load OS Def is failed for group ID:" + groupId ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("load OS Def is failed for group ID:" + groupId ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of try

    //lbDef.sortBy(_.validFrom).foreach(osgDef => osgDef.rowId_=(lbDef.indexOf(osgDef) + 1))
    
    var f = (a: OSGroupDefEntity, b: OSGroupDefEntity) => (a.validFrom.compareTo(b.validFrom) < 0)
    lbDef.sortWith(f).foreach(osgDef => osgDef.rowId_=(lbDef.indexOf(osgDef) + 1))
    
    lbDef
  } //end of loadOSDef

  /**
   * To insert a new record of PUAR to DB
   */
  def insertOSGroup(osg: OSGroupEntity, userID: String): Boolean = {
    var result = false
    var osgQuery: String = ""
    var osgVLQuery: String = ""
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(OSGInsertQuery)
      val newGrpId = getSequenceID("HBC_SEQ01")
      pStmt.setInt(1, newGrpId)
      pStmt.setString(2, osg.name)
      pStmt.setInt(3, osg.puar)
      pStmt.setString(4, userID)
      pStmt.setString(5, userID)
      pStmt.execute()
      /* To insert the record in ZB_BEST_SCHEMA_GRP_VL_XD */
      pStmt = con.prepareStatement(OSGVLInsertOsgQuery)
      pStmt.setInt(1, newGrpId)
      pStmt.setInt(2, RootApp.vl_id)
      pStmt.setString(3, userID)
      pStmt.setString(4, userID)

      pStmt.execute()

      /* Commit the transaction */
      //if(!con.getAutoCommit()) con.commit()
      osg._id_=(Option(newGrpId))
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Insert OSGroup is failed: Query:" + osgQuery ,sqlE)
        //con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Insert OSGroup is failed: Query:" + osgQuery ,e)
        //con.rollback()
        throw e
      }
    } finally {
      log.debug("Insert OSGroup:" + osg.disID + " name:" + osg.name)
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of try

    result
  } //end of insertOSGroup

  /**
   * To update the given PUAR to DB
   */
  def updateOSGroup(osg: OSGroupEntity, userID: String): Boolean = {
    var result = false
    var con:Connection = null
    var pStmt: PreparedStatement = null
    try {
     con= RootApp.datasource.getConnection()
      pStmt = con.prepareStatement("UPDATE ZB_BEST_SCHEMA_GRP_XD SET best_schema_grp_bez = ? , aend_pers_nr = ? , letz_aend_dat = sysdate  WHERE best_schema_grp_xd_id = ? ")
      pStmt.setString(1, osg.name)
      pStmt.setString(2, userID)
      pStmt.setInt(3, osg._id.get)
      log.info("updateOSGroup params:" + osg.name + ":" + userID + ":" + osg._id.get)
      pStmt.execute()

//      con.commit()
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Update OSGroup is failed:" ,sqlE)
        //con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Update OSGroup is failed:" ,e)
        //con.rollback()
        throw e
      }
    } finally {      
      log.info("Update OSGroup:" + osg.name + " status:" + result)
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of try

    result
  } //updateOSGroup

  /**
   * To delete the OS Group, the given group will not have any childs.
   */
  def prepareForDeleteOSGroup(osg: OSGroupEntity, today: java.sql.Date) : Boolean ={
      var result = false
      
    log.info(" Delete request for OSGroup ID:" + osg.disID)
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var schemaDefinition=0
    try {
      //select 
      //update
      //delete Schema Group
      var updateStatement = "UPDATE zb_best_schema_xd SET gueltig_bis =? WHERE best_schema_grp_xd_id = ? and gueltig_bis>=?"
      pStmt = con.prepareStatement(updateStatement)
      pStmt.setDate(1, today)
      pStmt.setInt(2, osg._id.get)
      pStmt.setDate(3, today)
      pStmt.execute()
      
      var selectQuerry=" select count(*) schemaDef  from zb_best_schema_xd WHERE best_schema_grp_xd_id=?"
      pStmt = con.prepareStatement(selectQuerry)
      pStmt.setInt(1, osg._id.get)
      val rs = pStmt.executeQuery()
      while (rs.next()) { schemaDefinition = rs.getInt("schemaDef") }    
      if (rs != null) rs.close()
      
      if(schemaDefinition==0){
        var delStmt = "DELETE FROM ZB_BEST_SCHEMA_GRP_VL_XD WHERE best_schema_grp_xd_id = ? "
        pStmt = con.prepareStatement(delStmt)
        pStmt.setInt(1, osg._id.get)
        pStmt.execute()
        var deleteStatement="DELETE FROM ZB_BEST_SCHEMA_GRP_XD WHERE best_schema_grp_xd_id = ?"
        pStmt = con.prepareStatement(deleteStatement)
        pStmt.setInt(1, osg._id.get)
        pStmt.execute()
        result = true
      }
      //if(!con.getAutoCommit()) con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("Delete OSGroup is failed:" ,sqlE)
       // con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Delete OSGroup is failed:" ,e)
        //con.rollback()
        throw e
      }
    } finally {
      log.info("Delete OSGroup ID:" + osg._id.get + " status:" + result)
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of try

    result
  }
  def deleteOSGroup(osg: OSGroupEntity): Boolean = {
    var result = false
    log.debug(" Delete request for OSGroup ID:" + osg.disID)
      var con:Connection = null
    var pStmt: PreparedStatement = null
    try {
    //  var delBestSchemaXD=" delete FROM ZB_BEST_SCHEMA_XD where BEST_SCHEMA_GRP_XD_ID=?"
     // var delArticle="DELETE FROM zb_best_schema_artikel_xd where BEST_SCHEMA_XD_ID in (select BEST_SCHEMA_XD_ID from zb_best_schema_artikel_xd where best_schema_xd_id in(select best_schema_xd_id from zb_best_schema_xd where best_schema_grp_xd_id=?))"
      //var delArticleVl="DELETE FROM zb_best_schema_art_vl_xd where BEST_SCHEMA_GRP_VL_XD_ID=?"
      /* Delete the child records first from ZB_BEST_SCHEMA_GRP_VL_XD */
//      pStmt = con.prepareStatement(delArticleVl)
//      pStmt.setInt(1, osg._id.get)
//      pStmt.execute()
//
//      pStmt = con.prepareStatement(delArticle)
//      pStmt.setInt(1, osg._id.get)
//      pStmt.execute()
//      
//      pStmt = con.prepareStatement(delBestSchemaXD)
//      pStmt.setInt(1, osg._id.get)
//      pStmt.execute()
      con= RootApp.datasource.getConnection()
      var delStmt = "DELETE FROM ZB_BEST_SCHEMA_GRP_VL_XD WHERE best_schema_grp_xd_id = ? "
      pStmt = con.prepareStatement(delStmt)
      pStmt.setInt(1, osg._id.get)
      pStmt.execute()

      /* Delete the parent record now */
      delStmt = "DELETE FROM ZB_BEST_SCHEMA_GRP_XD WHERE best_schema_grp_xd_id = ? "
      pStmt = con.prepareStatement(delStmt)
      pStmt.setInt(1, osg._id.get)
      pStmt.execute()

     // if(!con.getAutoCommit()) con.commit()
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Delete OSGroup is failed:" ,sqlE)
       // con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Delete OSGroup is failed:" ,e)
       // con.rollback()
        throw e
      }
    } finally {
      log.info("Delete OSGroup ID:" + osg._id.get + " status:" + result)
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of try

    result
  } //end of deleteOSGroup

  /**
   * To insert a new record of PUAR to DB
   */
  def insertOSGDef(osgDef: OSGroupDefEntity, userID: String, con: Connection): Boolean = {
    var osgDefQuery: String = ""
    var result = false
    var pStmt: PreparedStatement = null
    val seqId = getSequenceID("HAP_SEQ01")
    try {
      log.info("Inser"+OSDefInsertQuery)
      pStmt = con.prepareStatement(OSDefInsertQuery)
      pStmt.setInt(1, seqId)
      pStmt.setDate(2, toSqlDate(osgDef.validFrom))
      osgDef.validTill match {
        case x: Date => pStmt.setDate(3, toSqlDate(x))
        case _ => pStmt.setDate(3, infiniteSqlDate)
      }
      pStmt.setString(4, osgDef.comment)
      pStmt.setInt(5, osgDef.groupID.get)
      pStmt.setString(6, userID)
      pStmt.setString(7, userID)
      pStmt.setBoolean(8, osgDef.NoholidayShift)
      pStmt.execute()

      osgDef._id = Some(seqId)
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Save OSGroup Definition is failed: Query:" + osgDefQuery ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Save OSGroup Definition is failed: Query:" + osgDefQuery ,e)
        throw e
      }
    } finally {
      log.info("Save OSGroup Definition:" + osgDef.disID + " Status:" + result)
      if (pStmt != null) pStmt.close()
    } //end of try

    result
  } //end of insertOSGroup   

  /**
   * To update the given PUAR to DB
   */
  def updateOSGDef(osgDef: OSGroupDefEntity, userID: String, sqlCon: Connection): Boolean = {
    var result = false
    var pStmt: PreparedStatement = null
    var isTransactional = true
    var con = sqlCon
   
    try {
       if (sqlCon == null) { isTransactional = false; con = RootApp.datasource.getConnection() }
    con.setAutoCommit(false)
      pStmt = con.prepareStatement("UPDATE ZB_BEST_SCHEMA_XD SET GUELTIG_AB = ? , GUELTIG_BIS = ? , BEST_SCHEMA_BEZ = ? , HOLIDAY_KZ=?, AEND_PERS_NR = ? , LETZ_AEND_DAT = sysdate  WHERE BEST_SCHEMA_XD_ID = ? ")

      pStmt.setDate(1, toSqlDate(osgDef.validFrom))
      osgDef.validTill match {
        case x: Date => pStmt.setDate(2, toSqlDate(x))
        case _ => pStmt.setDate(2, infiniteSqlDate)
      }
      pStmt.setString(3, osgDef.comment)
      pStmt.setBoolean(4, osgDef.NoholidayShift)
     
      pStmt.setString(5, userID)
      pStmt.setInt(6, osgDef._id.get)
      pStmt.execute()
      if (!isTransactional) con.commit()
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Update OSGroup def is failed:" ,sqlE)
        if (!isTransactional) con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Update OSGroup def is failed:" ,e)
        if (!isTransactional) con.rollback()
        throw e
      }
    } finally {
      log.info("Update OSGroup def:" + osgDef.comment + " status:" + result)
      if (pStmt != null) pStmt.close()
      if (!isTransactional && con != null) con.close()
    } //end of try

    result
  } //updateOSGroup

  /**
   * To get OSGroup def holiday
   */
  def getOSGDefNoHolidayShift(validFrom:Date, defID:Int): Boolean = {
    var result = false
    var pStmt: PreparedStatement = null
    var con:Connection=null
     try {
       con= RootApp.datasource.getConnection()
      pStmt = con.prepareStatement("select HOLIDAY_KZ from  ZB_BEST_SCHEMA_XD where GUELTIG_AB = ?   and BEST_SCHEMA_XD_ID = ? ")

      pStmt.setDate(1, toSqlDate(validFrom))
      pStmt.setInt(2, defID)
     val rs= pStmt.executeQuery()
      while (rs.next()) {
         result= rs.getBoolean("HOLIDAY_KZ")     
      }
    } catch {
      case sqlE: SQLException => {
        log.error("get OSGroup def holiday is failed:" ,sqlE)
       throw sqlE
      }
      case e: Throwable => {
        log.error("get OSGroup def holiday is failed:" ,e)
        throw e
      }
    } finally {
      
      if (pStmt != null) pStmt.close()
       con.close()
    } //end of try

    result
  } //updateOSGroup
  

  
  
  /**
   * To delete the OS Group, the given group will not have any child's.
   */
  def prepareTodeleteOSGDef(osgDef: OSGroupDefEntity, today: java.sql.Date): Boolean = {
      var result = false
      var sqlCon:Connection=null
    val isOSFutureValid = osgDef.validFrom.compareTo(today) > 0
    log.debug(" Delete request for OSGroupDef ID:" + osgDef.disID)
    var pStmt: PreparedStatement = null
    try {
      sqlCon=RootApp.datasource.getConnection()
      //QC 30980: Error message while trying to delete OS Group
      //QC 33894: In case if the OS is future valid and having schedule with out articles then we can also delete schedule.
      if (!isOSFutureValid) {
      var delStmt = "UPDATE zb_best_schema_xd SET gueltig_bis = ? WHERE best_schema_xd_id = ? and gueltig_ab <= ?"
      pStmt = sqlCon.prepareStatement(delStmt)
      pStmt.setDate(1,today)
      pStmt.setInt(2,osgDef._id.get)
      pStmt.setDate(3,today)
      pStmt.execute()
      } else {
        deleteOSGDef(osgDef, sqlCon)
      }
     // if(!sqlCon.getAutoCommit())sqlCon.commit()
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Delete OSGroup is failed:" ,sqlE)
        //sqlCon.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Delete OSGroup is failed:" ,e)
        //sqlCon.rollback()
        throw e
      }
    } finally {
      log.info("Delete OSGroup Def ID:" + osgDef._id.get + " status:" + result)
      if (pStmt != null) pStmt.close()
      if (sqlCon != null) sqlCon.close()
    } //end of try

    result
  }
  def deleteOSGDef(osgDef: OSGroupDefEntity, sqlCon: Connection): Boolean = {
    var result = false
    log.debug(" Delete request for OSGroupDef ID:" + osgDef.disID)
    var isTransactional = true
    var con = sqlCon 
    var pStmt: PreparedStatement = null
    try {
       if (sqlCon == null) { isTransactional = false; con = RootApp.datasource.getConnection() }
    con.setAutoCommit(false)
      val delStmt = "DELETE FROM ZB_BEST_SCHEMA_XD WHERE best_schema_xd_id = ? "
      val delSchd = "DELETE FROM zb_best_schema_hier_lief_wo_xd    WHERE best_schema_xd_id = ? "
      pStmt = con.prepareStatement(delSchd)
      pStmt.setInt(1, osgDef._id.get)
      pStmt.execute()
      pStmt = con.prepareStatement(delStmt)
      pStmt.setInt(1, osgDef._id.get)
      pStmt.execute()
     if(!con.getAutoCommit()) con.commit()
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Delete OSGroup Def is failed:" ,sqlE)
        if (!isTransactional) con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Delete OSGroup Def is failed:" ,e)
        if (!isTransactional) con.rollback()
        throw e
      }
    } finally {
      log.info("Delete OSGroup Def ID:" + osgDef._id.get + " status:" + result)
      if (pStmt != null) pStmt.close()
      if (!isTransactional && con != null) con.close()
    } //end of try

    result
  } //end of deleteOSGroup

  /**
   * To get the new os group id from HBC_SEQ01 sequence
   */
  def getSequenceID(seqName: String): Int = {
    var result: Int = -1
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    try {
      var sbGetSeqIdQuery: StringBuffer = new StringBuffer("select ")
      sbGetSeqIdQuery.append(seqName)
      sbGetSeqIdQuery.append(".nextval from dual")
      log.debug(sbGetSeqIdQuery.toString())
      pStmt = con.prepareStatement(sbGetSeqIdQuery.toString())
      val rs = pStmt.executeQuery()
      while (rs.next()) { result = rs.getInt("nextval") } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Getting Sequence id failed for :" + seqName)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting Sequence id failed for :" + seqName)
        throw e
      }
    } finally {
      log.debug("Newly fetched Sequence Id for :" + seqName + " is " + result)
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of try

    result
  } //end of getNewOSGroupID

  /**
   * To get the OS Group ID for given OS Id
   */
  def getOSGroupVLId(osId: Int, con: Connection): Int = {
    var result: Int = -1
    //    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement("select best_schema_grp_vl_xd_id osGrpVL from zb_best_schema_grp_vl_xd where best_schema_grp_xd_id = ?")
      pStmt.setInt(1, osId)
      val rs = pStmt.executeQuery()
      while (rs.next()) { result = rs.getInt("osGrpVL") } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Getting OS Group VL Id failed.")
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting OS Group VL Id failed")
        throw e
      }
    } finally {
      log.debug("OS Group VL Id is" + result)
      if (pStmt != null) pStmt.close()
//      if (con != null) con.close()
    } //end of try

    result
  } //end of getNewOSGroupID  

  /*	
   * This method is used to get the Articles which are part of Given Order Schema def
   */
  def getOSArticles(osDefId: Int, refDate: Date, isArtFilterRequired:Boolean =true): ListBuffer[OsDetailsArticleEntity] = {
    var result: ListBuffer[OsDetailsArticleEntity] = new ListBuffer()
  	var pStmt: PreparedStatement = null
    var resultQry = ""
    val isOSFutureValid = refDate.compareTo(today) > 0
//    var artSelDt = toSqlDate(getNextDayDate())
    var artSelDt = toSqlDate(refDate)
    /* To set the date to fetch the articles, if it is current date then 
     * it will be sysdate other wise sysdate + 1 */
    if(isArtFilterRequired && filterOpt != None) {
      val filterEnty = filterOpt.get
      val filterDate = filterEnty.validFrom
      if(!isOSFutureValid) artSelDt = toSqlDate(filterEnty.validFrom)
      val artWhereClauseSB = filterEnty.getArtSearchWhereClause
      if(artWhereClauseSB != null && artWhereClauseSB.length() > 0) {
        resultQry = osArticlesQry + artWhereClauseSB.toString()
      } else {
        resultQry = osArticlesQry
      }      
    } else {
      if(!isOSFutureValid) artSelDt = toSqlDate(getNextDayDate())
      resultQry = osArticlesQry
    }  
    log.debug("Seleted filter valid from date:" + artSelDt + "  OSDefId:" + osDefId)
    log.debug("The result article query:" + resultQry)    
    
    val con = RootApp.datasource.getConnection()
    try {
            
      pStmt = con.prepareStatement(resultQry)
      pStmt.setDate(1, artSelDt)
      pStmt.setDate(2, artSelDt)
      pStmt.setDate(3, artSelDt)
      pStmt.setDate(4, artSelDt)
      pStmt.setDate(5, artSelDt)
      pStmt.setInt(6, osDefId)

      val rs = pStmt.executeQuery()
     
      while (rs.next()) {
        result.append(articleMapping(rs))
      } //end of while		
      
      setArticleInfo(result, artSelDt)
      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Getting OS Articles failed for OS :" + osDefId ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting OS Articles failed for OS :" + osDefId ,e)
        throw e
      }
    } finally {
      log.info("OS Articles fetched successfully for OS :" + osDefId + " Count : " + result.size)
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of try

    result
  }
   
  def setArticleInfo(artLi: ListBuffer[OsDetailsArticleEntity], refDate: java.sql.Date): Unit = {
    var prst: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var artMD = ListBuffer[ArticleInfoEntity]()
    /* Get the In Memory Article Information */
    try {
      artMD = getMDArticleList()
    } catch {
      case e: Exception => {
        log.error("In memory data problem when seting the article information")
        throw e
      }
    }
    val con = RootApp.datasource.getConnection()
    try {
      artLi.foreach(artEle => {
        val ele = artMD.filter(_.avg == artEle.avg)
        if (!ele.isEmpty) {
          artEle.sgNr_=(ele.head.sgNr.toString)
          artEle.cbb_=(ele.head.cntBundle)
          artEle.art_bez_=(ele.head.articleDescription)
          artEle.sorten_text_=(ele.head.sortText)
          artEle.sizeText_=(ele.head.sizeText)
          artEle.subSys_=(ele.head.subSysNr)
        } else {
          try {
            prst = con.prepareStatement(artInfoQry.toString())
            prst.setDate(1, toSqlDate(refDate))
            prst.setInt(2, artEle.art_no)
            prst.setInt(3, artEle.varnr)
            prst.setInt(4, artEle.gebi_nr)
            prst.setDate(5, toSqlDate(refDate))
            prst.setDate(6, toSqlDate(refDate))
            prst.setDate(7, toSqlDate(refDate))
            rs = prst.executeQuery()
            while (rs.next()) {
              artEle.art_bez_=(rs.getString("artDesc"))
              artEle.sgNr_=(rs.getString("sgNr"))
              artEle.cbb_=(rs.getInt("content_bundle"))
              artEle.sorten_text_=(rs.getString("sorttext"))
              artEle.sizeText_=(rs.getString("sizetext"))
              artEle.subSys_=(rs.getInt("subsys"))
            } // end of while loop
          } finally {
            if (prst != null) prst.close()
            if (rs != null) rs.close()
          }
        }
      })
    } catch {
      case sqlE: SQLException => {
        log.error("setArticleInfo  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setArticleInfo  failed:" ,e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try
  } // end  setArticleInfo
  
  /**get article list from In memory */
  def getMDArticleList(validityDate: Date = new Date()) = {
    /** Get the In Memory Article Information */
    var mdArtList = ListBuffer[ArticleInfoEntity]()
    try {
      mdArtList = ListBuffer().++=(RootApp.proxyMD.getArticleInfoMap(validityDate).values.toList)
    } catch {
      case e: Exception => {
        log.debug("In Memory Article  Failed:" + e)
        throw new Exception("In memory data not loaded.Please contact Administrator...")
      }
    }
    log.debug(" In Memory Article  size:" + mdArtList.size)
    mdArtList
  } //end of getMDArticleList

  /*
   * This method is used to get the Store lead time definitions for the given Order Schema
   */

  def getOSStores(osId: Int) = {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var osStores = new ListBuffer[OSStoreEntity]()
    try {
      pStmt = con.prepareStatement(osStoresQry)
      pStmt.setInt(1, osId)
      val rs = pStmt.executeQuery()
      val stInfo = RootApp.proxyMD.getStoreInfoMap()

      while (rs.next()) {
        
        var stHLfd = Option(rs.getInt("stHLfd"))
        var stNr = Option(rs.getInt("stNr"))
        if (rs.wasNull()) { stHLfd = None; stNr = None }
        val stHierLfd = if(stHLfd == None || stHLfd.get == RootApp.vl_HierLfd) None else Some(stHLfd.get)  
        //the store name is not used for display so it is set as empty string
        var osStoreEntity = OSStoreEntity(false, 0, None, stNr, "", stHierLfd) //if (stHLfd != None) Some(stHLfd.get) else None
        val osDLt1 = Option(rs.getInt("osDLt1"))
        var osDLt2 = Option(rs.getInt("osDLt2"))
        if (rs.wasNull()) osDLt2 = None
        osStoreEntity.schedId = rs.getInt("schedId")
        osStoreEntity._LT1 = osDLt1
        osStoreEntity._LT2 = osDLt2
        osStoreEntity._bestelltag_Mo = if (rs.getInt("od1Mo") == 0) false else true
        osStoreEntity._bestelltag_Di = if (rs.getInt("od1Di") == 0) false else true
        osStoreEntity._bestelltag_Mi = if (rs.getInt("od1Mi") == 0) false else true
        osStoreEntity._bestelltag_Do = if (rs.getInt("od1Do") == 0) false else true
        osStoreEntity._bestelltag_Fr = if (rs.getInt("od1Fr") == 0) false else true
        osStoreEntity._bestelltag_Sa = if (rs.getInt("od1Sa") == 0) false else true
        osStoreEntity._bestelltag_So = if (rs.getInt("od1So") == 0) false else true
        osStoreEntity._zweitelief_Mo = if (rs.getInt("od2Mo") == 0) false else true
        osStoreEntity._zweitelief_Di = if (rs.getInt("od2Di") == 0) false else true
        osStoreEntity._zweitelief_Mi = if (rs.getInt("od2Mi") == 0) false else true
        osStoreEntity._zweitelief_Do = if (rs.getInt("od2Do") == 0) false else true
        osStoreEntity._zweitelief_Fr = if (rs.getInt("od2Fr") == 0) false else true
        osStoreEntity._zweitelief_Sa = if (rs.getInt("od2Sa") == 0) false else true
        osStoreEntity._zweitelief_So = if (rs.getInt("od2So") == 0) false else true

        var lt1Mo = Option(rs.getInt("lt1Mo"))
        if (rs.wasNull()) lt1Mo = None
        osStoreEntity._lieferzeit1_Mo = lt1Mo
        var lt1Di = Option(rs.getInt("lt1Di"))
        if (rs.wasNull()) lt1Di = None
        osStoreEntity._lieferzeit1_Di = lt1Di
        var lt1Mi = Option(rs.getInt("lt1Mi"))
        if (rs.wasNull()) lt1Mi = None
        osStoreEntity._lieferzeit1_Mi = lt1Mi
        var lt1Do = Option(rs.getInt("lt1Do"))
        if (rs.wasNull()) lt1Do = None
        osStoreEntity._lieferzeit1_Do = lt1Do
        var lt1Fr = Option(rs.getInt("lt1Fr"))
        if (rs.wasNull()) lt1Fr = None
        osStoreEntity._lieferzeit1_Fr = lt1Fr
        var lt1Sa = Option(rs.getInt("lt1Sa"))
        if (rs.wasNull()) lt1Sa = None
        osStoreEntity._lieferzeit1_Sa = lt1Sa
        var lt1So = Option(rs.getInt("lt1So"))
        if (rs.wasNull()) lt1So = None
        osStoreEntity._lieferzeit1_So = lt1So
        var lt2Mo = Option(rs.getInt("lt2Mo"))
        if (rs.wasNull()) lt2Mo = None
        osStoreEntity._lieferzeit2_Mo = lt2Mo
        var lt2Di = Option(rs.getInt("lt2Di"))
        if (rs.wasNull()) lt2Di = None
        osStoreEntity._lieferzeit2_Di = lt2Di
        var lt2Mi = Option(rs.getInt("lt2Mi"))
        if (rs.wasNull()) lt2Mi = None
        osStoreEntity._lieferzeit2_Mi = lt2Mi
        var lt2Do = Option(rs.getInt("lt2Do"))
        if (rs.wasNull()) lt2Do = None
        osStoreEntity._lieferzeit2_Do = lt2Do
        var lt2Fr = Option(rs.getInt("lt2Fr"))
        if (rs.wasNull()) lt2Fr = None
        osStoreEntity._lieferzeit2_Fr = lt2Fr
        var lt2Sa = Option(rs.getInt("lt2Sa"))
        if (rs.wasNull()) lt2Sa = None
        osStoreEntity._lieferzeit2_Sa = lt2Sa
        var lt2So = Option(rs.getInt("lt2So"))
        if (rs.wasNull()) lt2So = None
        osStoreEntity._lieferzeit2_So = lt2So
        osStores.append(osStoreEntity)
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Getting the OS Stores failed for OS Id : " + osId ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting the OS Stores failed for OS Id : " + osId ,e)
        throw e
      }
    } finally {
      log.info("Fetch of OS Stores Success for OS Id: " + osId)
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of try

    osStores
  }
  
   /*	
   * This method is used to get the Articles which are not valid in master data(MMS)
   */
  def checkForInvalidArticles(osDefId: Int, refDate: Date): ListBuffer[ArtVarGeb] = {
    var result: ListBuffer[ArtVarGeb] = new ListBuffer()
  	var pStmt: PreparedStatement = null
    var resultQry = osArticlesMissingInMD
    val isOSFutureValid = refDate.compareTo(today) > 0
//    var artSelDt = toSqlDate(getNextDayDate())
    var artSelDt = toSqlDate(refDate)
    /* To set the date to fetch the articles, if it is current date then 
     * it will be sysdate other wise sysdate + 1 */
    if(filterOpt != None) {
      val filterEnty = filterOpt.get
      val filterDate = filterEnty.validFrom
      if(!isOSFutureValid) artSelDt = toSqlDate(filterEnty.validFrom)
    }
    log.debug("Seleted filter valid from date:" + artSelDt + "  OSDefId:" + osDefId)
    log.debug("The result article query:" + resultQry)    
    
    val con = RootApp.datasource.getConnection()
    try {
            
      pStmt = con.prepareStatement(resultQry)
      pStmt.setDate(1, artSelDt)
      pStmt.setDate(2, artSelDt)
      pStmt.setDate(3, artSelDt)
      pStmt.setDate(4, artSelDt)
      pStmt.setDate(5, artSelDt)
      pStmt.setInt(6, osDefId)

      val rs = pStmt.executeQuery()
     
      while (rs.next()) {
        result.append(ArtVarGeb(rs.getInt("art_nr"), rs.getInt("var"), rs.getInt("gebi_nr")))
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Getting OS Articles failed for OS :" + osDefId ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting OS Articles failed for OS :" + osDefId ,e)
        throw e
      }
    } finally {
      log.info("OS Articles fetched successfully for OS :" + osDefId + " Count : " + result.size)
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of try

    result
  }
  
  def checkForOverlappingArticles(con: Connection, puar_id: Option[Int]): ListBuffer[ArtVarGeb] = {
    var result: ListBuffer[String] = new ListBuffer()
    var olArtList: ListBuffer[ArtVarGeb] = new ListBuffer()
    val puarId = puar_id.getOrElse(0)
  	var pStmt: PreparedStatement = null
    var resultQry = if(puarId == 0) overlappingValidityCheck else overlappingValidityCheck4Puar
//    val con = RootApp.datasource.getConnection()
    try {
      pStmt = con.prepareStatement(resultQry)
      if(puarId != 0) pStmt.setInt(1, puarId)
      val rs = pStmt.executeQuery()
      //a.best_schema_xd_id, a.art_nr, a.var, a.gebi_nr, a.gueltig_ab, a.gueltig_bis
      while (rs.next()) {
        olArtList.append(ArtVarGeb(rs.getInt("art_nr"), rs.getInt("var"), rs.getInt("gebi_nr")))
//       result.append(ArtVarGeb(rs.getInt("art_nr"), rs.getInt("var"), rs.getInt("gebi_nr")).toString())
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Getting OS Articles failed for OS :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting OS Articles failed for OS :" ,e)
        throw e
      }
    } finally {
      log.info("OS Articles fetched successfully for OS :" + " Count : " + result.size)
      if (pStmt != null) pStmt.close()
//      if (con != null) con.close()
    } //end of try
    olArtList.distinct
  }  


  /*
   * Below method is used to terminate the OS definition and create a new definition valid from current date + 1
   * when ever the schedule is created or updated or deleted(CUD). The old and new OS definitions will be exported.   
   */
  def doCreateNewOSDefForScheduleCUD(osDef: OSGroupDefEntity, userId: String, sqlCon: Connection, mode: String): StringBuffer = {
    log.info("Start: OS CreateNewOSDefForScheduleCUD"); val startTime = getLogTime
    var isTransactional = true
    var con = sqlCon
 
    var pStmt: PreparedStatement = null
   

    val isOSFutureValid = osDef.validFrom.compareTo(today) > 0
    var result = new StringBuffer("")
    try {
         if (sqlCon == null) { isTransactional = false; con = RootApp.datasource.getConnection() }
          con.setAutoCommit(false)
         
      if (isOSFutureValid || getValidTillDate(osDef.validTill).compareTo(today)==0) {
        mode match {
          case "C" => {
            result = doInsertOSSchedule(osDef, userId, sqlCon)
          }
          case "U" => {
            result = doUpdateOSSchedule(osDef, userId, sqlCon)
          }
          case "D" => {
            result = doDeleteOSSchedule(osDef, sqlCon)
          }
        }
      } else {
        var oldOSCopy = osDef.copy()
//        var newOSCopy = osDef.copy()
        //Terminate the old OS do not export
        //QC19639:termination should be done for all articles valid from next day
        //oldOSCopy.osArticles_=(getOSArticles(osDef._id.get, osDef.validFrom))
        val invalidArticles = checkForInvalidArticles(oldOSCopy._id.get, getNextDayDate())
        if (invalidArticles.size > 0) {
          result.append("MDERR:")
          invalidArticles.foreach(art => result.append(art + ";"))
        } else {
        oldOSCopy.osArticles_=(getOSArticles(osDef._id.get, getNextDayDate(),false))
//        oldOSCopy.osStores_=(getOSStores(osDef._id.get))
        oldOSCopy.validTill_=(today)
        updateOSGDef(oldOSCopy, userId, con)
        doUpdateOSArticles(oldOSCopy, userId, true, con)
        val exportType = RootAppConstants.EXPORT_TYPE_TERMINATE
        var exportError = doExportOS(osDef, exportType, None, con)
        result.append(exportError)

        //Create New OS
        oldOSCopy.validFrom_=(getNextDayDate())
        oldOSCopy.validTill_=(osDef.validTill)
        var lstSchedule = getOSStores(osDef._id.get)
        insertOSGDef(oldOSCopy, userId, con)
        mode match {
          case "C" => {
            lstSchedule = lstSchedule ++ osDef.osStores
          }
          case "U" => {
            lstSchedule = lstSchedule.filterNot(_._schedId == osDef.osStores.head._schedId) ++ osDef.osStores
          }
          case "D" => {
//            lstSchedule = lstSchedule diff osDef.osStores
            lstSchedule = lstSchedule.filterNot(a=>osDef.osStores.filter(b=>a._schedId==b._schedId).size>0)
          }
        }
        oldOSCopy.osStores_=(lstSchedule)
        doInsertOSArticles(oldOSCopy, userId, con)
        result.append(doInsertOSSchedule(oldOSCopy, userId, con))
        //QC 19177 The validation messages are not shown after create/update/delete
        osDef._id = oldOSCopy._id
        osDef.validFrom_=(getNextDayDate())
        osDef.osArticles_=(oldOSCopy.osArticles)
        osDef.osStores_=(lstSchedule)          
      }
      }
      log.info("End: OS CreateNewOSDefForScheduleCUD" + getLogDuration(startTime))    
    } catch {
      case sqlE: SQLException => {
        log.error("Schedule CUD failed : " + osDef._id.get ,sqlE)
        if (!isTransactional) con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Schedule CUD failed : " + osDef._id.get ,e)
        if (!isTransactional) con.rollback()
        throw e
      }
    } finally {
      if (!isTransactional && con != null) con.close()
    } //end of try    
    result
  } 
  
  

  /*
   * This method is used to insert OS Schedule i.e. Store lead time definitions
   */
  def doInsertOSSchedule(osDef: OSGroupDefEntity, userId: String, sqlCon: Connection): StringBuffer = {
    log.info("Start: OS InsertOSSchedule"); val startTime = getLogTime
    var isTransactional = true
    var con = sqlCon 
    var pStmt: PreparedStatement = null
//    var isSuccess = false
    var result = new StringBuffer("")
    try {
       if (sqlCon == null) { isTransactional = false; con = RootApp.datasource.getConnection() }
         con.setAutoCommit(false)
      val schedList = osDef.osStores
      pStmt = con.prepareStatement(osSechduleInsertQry)
//      val pstmtArt = con.prepareStatement(artUpdateExportKzQry)
      
      schedList.foreach(schedSt => {
        val seqShedId = getSequenceID("HAS_SEQ01")
        pStmt.setInt(1, seqShedId)
        pStmt.setInt(2, schedSt.LT1.get)
        if (schedSt.LT2 == None) pStmt.setObject(3, null) else pStmt.setInt(3, schedSt.LT2.get)
        if (schedSt.bestelltag_Mo) pStmt.setInt(4, 1) else pStmt.setInt(4, 0)
        if (schedSt.bestelltag_Di) pStmt.setInt(5, 1) else pStmt.setInt(5, 0)
        if (schedSt.bestelltag_Mi) pStmt.setInt(6, 1) else pStmt.setInt(6, 0)
        if (schedSt.bestelltag_Do) pStmt.setInt(7, 1) else pStmt.setInt(7, 0)
        if (schedSt.bestelltag_Fr) pStmt.setInt(8, 1) else pStmt.setInt(8, 0)
        if (schedSt.bestelltag_Sa) pStmt.setInt(9, 1) else pStmt.setInt(9, 0)
        if (schedSt.bestelltag_So) pStmt.setInt(10, 1) else pStmt.setInt(10, 0)
        if (schedSt.zweitelief_Mo) pStmt.setInt(11, 1) else pStmt.setInt(11, 0)
        if (schedSt.zweitelief_Di) pStmt.setInt(12, 1) else pStmt.setInt(12, 0)
        if (schedSt.zweitelief_Mi) pStmt.setInt(13, 1) else pStmt.setInt(13, 0)
        if (schedSt.zweitelief_Do) pStmt.setInt(14, 1) else pStmt.setInt(14, 0)
        if (schedSt.zweitelief_Fr) pStmt.setInt(15, 1) else pStmt.setInt(15, 0)
        if (schedSt.zweitelief_Sa) pStmt.setInt(16, 1) else pStmt.setInt(16, 0)
        if (schedSt.zweitelief_So) pStmt.setInt(17, 1) else pStmt.setInt(17, 0)
        if (schedSt.hier_lfd == None) pStmt.setObject(18, RootApp.vl_HierLfd) else pStmt.setInt(18, schedSt.hier_lfd.get)
        pStmt.setInt(19, osDef._id.get)
        pStmt.setString(20, userId)
        pStmt.setTimestamp(21, utilDateToSqlTimestamp())
        pStmt.setString(22, userId)
        pStmt.setTimestamp(23, utilDateToSqlTimestamp())

        if (schedSt.lieferzeit1_Mo == None) pStmt.setObject(24, null) else pStmt.setInt(24, schedSt.lieferzeit1_Mo.get)
        if (schedSt.lieferzeit1_Di == None) pStmt.setObject(25, null) else pStmt.setInt(25, schedSt.lieferzeit1_Di.get)
        if (schedSt.lieferzeit1_Mi == None) pStmt.setObject(26, null) else pStmt.setInt(26, schedSt.lieferzeit1_Mi.get)
        if (schedSt.lieferzeit1_Do == None) pStmt.setObject(27, null) else pStmt.setInt(27, schedSt.lieferzeit1_Do.get)
        if (schedSt.lieferzeit1_Fr == None) pStmt.setObject(28, null) else pStmt.setInt(28, schedSt.lieferzeit1_Fr.get)
        if (schedSt.lieferzeit1_Sa == None) pStmt.setObject(29, null) else pStmt.setInt(29, schedSt.lieferzeit1_Sa.get)
        if (schedSt.lieferzeit1_So == None) pStmt.setObject(30, null) else pStmt.setInt(30, schedSt.lieferzeit1_So.get)

        if (schedSt.lieferzeit2_Mo == None) pStmt.setObject(31, null) else pStmt.setInt(31, schedSt.lieferzeit2_Mo.get)
        if (schedSt.lieferzeit2_Di == None) pStmt.setObject(32, null) else pStmt.setInt(32, schedSt.lieferzeit2_Di.get)
        if (schedSt.lieferzeit2_Mi == None) pStmt.setObject(33, null) else pStmt.setInt(33, schedSt.lieferzeit2_Mi.get)
        if (schedSt.lieferzeit2_Do == None) pStmt.setObject(34, null) else pStmt.setInt(34, schedSt.lieferzeit2_Do.get)
        if (schedSt.lieferzeit2_Fr == None) pStmt.setObject(35, null) else pStmt.setInt(35, schedSt.lieferzeit2_Fr.get)
        if (schedSt.lieferzeit2_Sa == None) pStmt.setObject(36, null) else pStmt.setInt(36, schedSt.lieferzeit2_Sa.get)
        if (schedSt.lieferzeit2_So == None) pStmt.setObject(37, null) else pStmt.setInt(37, schedSt.lieferzeit2_So.get)
        pStmt.addBatch()
        //        pStmt.execute()
        //        con.commit()
        //Export Date to TD tables
        //osDef._id_=(Some(seqShedId))
      })
      pStmt.executeBatch()
      //      pstmtArt.setInt(1, 0)
      //      pstmtArt.setInt(2, osDef._id.get)
      //      pstmtArt.execute()      
      //      con.commit()      
      val exportType = RootAppConstants.EXPORT_TYPE_NEW
      val exportError = doExportOS(osDef, exportType, None, con)
      result.append(exportError)
      if (!isTransactional) con.commit()
//      isSuccess = true
    } catch {
      case sqlE: SQLException => {
        log.error("Insert of OS Schedule failed for OS :" + osDef._id.get ,sqlE)
        if (!isTransactional) con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Insert of OS Schedule failed for OS :" + osDef._id.get ,e)
        if (!isTransactional) con.rollback()
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (!isTransactional && con != null) con.close()
    } //end of try  

    log.info("End: OS InsertOSSchedule" + getLogDuration(startTime))
    result
  } //end of doInsertOSSchedule

  /*
   * This method is used to update the OS Schedule i.e. store lead time definitions
   */
  def doUpdateOSSchedule(osDef: OSGroupDefEntity, userId: String, sqlCon: Connection): StringBuffer = {
    log.info("Start: OS UpdateOSSchedule"); val startTime = getLogTime
    var isTransactional = true
    var con = sqlCon    
    var pStmt: PreparedStatement = null
//    var isSuccess = false
    var result = new StringBuffer("")
    try {
       if (sqlCon == null) { isTransactional = false; con = RootApp.datasource.getConnection() }
       con.setAutoCommit(false)
      val schedList = osDef.osStores
      pStmt = con.prepareStatement(osScheduleUpdateQry)
//      val pstmtArt = con.prepareStatement(artUpdateExportKzQry)

      schedList.foreach(schedSt => {
//        UFMUtils.log2db(logType, "OS ID: " + osDef._id.getOrElse("") + "OLD_SCHEDULE: " + schedSt.getScheduleInfo(), level, con)
        pStmt.setInt(1, schedSt.LT1.get)
        if (schedSt.LT2 == None) pStmt.setObject(2, null) else pStmt.setInt(2, schedSt.LT2.get)
        if (schedSt.bestelltag_Mo) pStmt.setInt(3, 1) else pStmt.setInt(3, 0)
        if (schedSt.bestelltag_Di) pStmt.setInt(4, 1) else pStmt.setInt(4, 0)
        if (schedSt.bestelltag_Mi) pStmt.setInt(5, 1) else pStmt.setInt(5, 0)
        if (schedSt.bestelltag_Do) pStmt.setInt(6, 1) else pStmt.setInt(6, 0)
        if (schedSt.bestelltag_Fr) pStmt.setInt(7, 1) else pStmt.setInt(7, 0)
        if (schedSt.bestelltag_Sa) pStmt.setInt(8, 1) else pStmt.setInt(8, 0)
        if (schedSt.bestelltag_So) pStmt.setInt(9, 1) else pStmt.setInt(9, 0)
        if (schedSt.zweitelief_Mo) pStmt.setInt(10, 1) else pStmt.setInt(10, 0)
        if (schedSt.zweitelief_Di) pStmt.setInt(11, 1) else pStmt.setInt(11, 0)
        if (schedSt.zweitelief_Mi) pStmt.setInt(12, 1) else pStmt.setInt(12, 0)
        if (schedSt.zweitelief_Do) pStmt.setInt(13, 1) else pStmt.setInt(13, 0)
        if (schedSt.zweitelief_Fr) pStmt.setInt(14, 1) else pStmt.setInt(14, 0)
        if (schedSt.zweitelief_Sa) pStmt.setInt(15, 1) else pStmt.setInt(15, 0)
        if (schedSt.zweitelief_So) pStmt.setInt(16, 1) else pStmt.setInt(16, 0)
        //if(schedSt.hier_lfd==None) pStmt.setObject(17, null) else pStmt.setInt(17, schedSt.hier_lfd.get)
        //pStmt.setInt(18, osDef._id.get)
        //pStmt.setString(19, userId)
        //pStmt.setTimestamp(20, utilDateToSqlTimestamp())

        pStmt.setString(17, userId)
        pStmt.setTimestamp(18, utilDateToSqlTimestamp())
        if (schedSt.lieferzeit1_Mo == None) pStmt.setObject(19, null) else pStmt.setInt(19, schedSt.lieferzeit1_Mo.get)
        if (schedSt.lieferzeit1_Di == None) pStmt.setObject(20, null) else pStmt.setInt(20, schedSt.lieferzeit1_Di.get)
        if (schedSt.lieferzeit1_Mi == None) pStmt.setObject(21, null) else pStmt.setInt(21, schedSt.lieferzeit1_Mi.get)
        if (schedSt.lieferzeit1_Do == None) pStmt.setObject(22, null) else pStmt.setInt(22, schedSt.lieferzeit1_Do.get)
        if (schedSt.lieferzeit1_Fr == None) pStmt.setObject(23, null) else pStmt.setInt(23, schedSt.lieferzeit1_Fr.get)
        if (schedSt.lieferzeit1_Sa == None) pStmt.setObject(24, null) else pStmt.setInt(24, schedSt.lieferzeit1_Sa.get)
        if (schedSt.lieferzeit1_So == None) pStmt.setObject(25, null) else pStmt.setInt(25, schedSt.lieferzeit1_So.get)

        if (schedSt.lieferzeit2_Mo == None) pStmt.setObject(26, null) else pStmt.setInt(26, schedSt.lieferzeit2_Mo.get)
        if (schedSt.lieferzeit2_Di == None) pStmt.setObject(27, null) else pStmt.setInt(27, schedSt.lieferzeit2_Di.get)
        if (schedSt.lieferzeit2_Mi == None) pStmt.setObject(28, null) else pStmt.setInt(28, schedSt.lieferzeit2_Mi.get)
        if (schedSt.lieferzeit2_Do == None) pStmt.setObject(29, null) else pStmt.setInt(29, schedSt.lieferzeit2_Do.get)
        if (schedSt.lieferzeit2_Fr == None) pStmt.setObject(30, null) else pStmt.setInt(30, schedSt.lieferzeit2_Fr.get)
        if (schedSt.lieferzeit2_Sa == None) pStmt.setObject(31, null) else pStmt.setInt(31, schedSt.lieferzeit2_Sa.get)
        if (schedSt.lieferzeit2_So == None) pStmt.setObject(32, null) else pStmt.setInt(32, schedSt.lieferzeit2_So.get)
        pStmt.setInt(33, schedSt.schedId)
        pStmt.addBatch()
        //        pStmt.execute()
        //        con.commit()
      })
      pStmt.executeBatch()
      //      pstmtArt.setInt(1, 0)
      //      pstmtArt.setInt(2, osDef._id.get)
      //      pstmtArt.execute()      
      //      con.commit()
      val exportType = RootAppConstants.EXPORT_TYPE_EDIT
      val exportError = doExportOS(osDef, exportType, None, con)
      result.append(exportError)
       if (!isTransactional) con.commit()
      //      isSuccess = true
    } catch {
      case sqlE: SQLException => {
        log.error("Update of OS Schedule failed:" ,sqlE)
        if (!isTransactional) con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Update of OS Schedule failed:" ,e)
        if (!isTransactional) con.rollback()
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
       if (!isTransactional && con != null) con.close()
    } //end of try  
    log.info("End: OS UpdateOSSchedule" + getLogDuration(startTime)) 
    result
  } //end of doUpdateOSSchedule

  /*
 * This method is used to delete the OS Schedule i.e. store lead time definitions
 */
  def doDeleteOSSchedule(osDef: OSGroupDefEntity, sqlCon: Connection): StringBuffer = {
    log.info("Start: OS DeleteOSSchedule"); val startTime = getLogTime
    var isTransactional = true
    var con = sqlCon
    var pStmt: PreparedStatement = null
    var pstmtScheKZ: PreparedStatement = null
    //    var isSuccess = false
    var result = new StringBuffer("")
    val logType = RootAppConstants.OS_SCHEDULE
    val level = RootAppConstants.DB_LEVEL_INF    
    try {
      if (sqlCon == null) { isTransactional = false; con = RootApp.datasource.getConnection() }   
    con.setAutoCommit(false)
    
      val schedList = osDef.osStores
      val osArticles = osDef.osArticles
      pStmt = con.prepareStatement(osScheduleDeleteQry)
      pstmtScheKZ = con.prepareStatement(osSchedUpdExportKzQry)
      //      val pstmtArt = con.prepareStatement(artUpdateExportKzQry)
      //      pstmtArt.setInt(1, 0)
      //      pstmtArt.setInt(2, osDef._id.get)
      //      pstmtArt.execute()

      schedList.foreach(schedSt => {
        pstmtScheKZ.setInt(1, 2)
        pstmtScheKZ.setInt(2, schedSt.schedId)
        pstmtScheKZ.addBatch()
      })
      pstmtScheKZ.executeBatch()
      //      con.commit()
      val exportType = RootAppConstants.EXPORT_TYPE_DELETE
      val exportError = doExportOS(osDef, exportType, None, con)
      result.append(exportError)
        // delete the schedule physically
        schedList.foreach(schedSt => {
        pStmt.setInt(1, schedSt.schedId)
        pStmt.addBatch()
        //should not be used log2db @toBeDone
        UFMUtils.log2db(logType, "OS ID: " + osDef._id.getOrElse("") + " SCH_DEL : " + schedSt.getScheduleInfo(), level, null)
        })
      pStmt.executeBatch()
      if (!isTransactional) con.commit()
      //        isSuccess = true
    } catch {
      case sqlE: SQLException => {
        log.error("Delete of OS Schedule failed:" ,sqlE)
        if (!isTransactional) con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Delete of OS Schedule failed:" ,e)
        if (!isTransactional) con.rollback()
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (pstmtScheKZ != null) pstmtScheKZ.close()
      if (!isTransactional && con != null) con.close()
    } //end of try    

    log.info("End: OS DeleteOSSchedule" + getLogDuration(startTime))
    result
  } //end of doDeleteOSSchedule

  /*
   * This method is used to insert the OS articles
   */

  def doInsertOSArticles(osDef: OSGroupDefEntity, userId: String, sqlCon: Connection, isFromAddArt: Boolean = false): StringBuffer = {
    var isTransactional = true
    var con = sqlCon
   
    var pstmtArt: PreparedStatement = null
    var pstmtArtVL: PreparedStatement = null
//    var isSuccess = false
    var result = new StringBuffer("")
    try {
       if (sqlCon == null) { isTransactional = false; con = RootApp.datasource.getConnection()}
    con.setAutoCommit(false)
      val artList = osDef._osArticles
      val osGrpVLId = getOSGroupVLId(osDef.groupID.get, con)
      pstmtArt = con.prepareStatement(osArtInsertQry)
      pstmtArtVL = con.prepareStatement(osArtVLInsertQry)
      val isOSFutureValid = osDef.validFrom.compareTo(today) > 0
      val validFrom = {
        if(isOSFutureValid) osDef.validFrom 
        else getNextDayDate()
      } 
      artList.foreach(art => {
        val osArtId = getSequenceID("HAQ_SEQ01")
        log.debug("" + osArtId + ", " + art.art_no + ", " + art.varnr + ", " + art.gebi_nr + ", " + art.best_schema_xd_id + ", " + userId)

        pstmtArt.setInt(1, osArtId)
        pstmtArt.setInt(2, art.art_no)
        pstmtArt.setInt(3, art.varnr)
        pstmtArt.setInt(4, art.gebi_nr)
        pstmtArt.setInt(5, osDef._id.get)
        pstmtArt.setString(6, userId)
        pstmtArt.setTimestamp(7, utilDateToSqlTimestamp())
        pstmtArt.setString(8, userId)
        pstmtArt.setTimestamp(9, utilDateToSqlTimestamp())
        pstmtArt.setDate(10, toSqlDate(validFrom))
        pstmtArt.setDate(11, toSqlDate(getValidTillDate(osDef.validTill)))
        pstmtArt.addBatch()

        pstmtArtVL.setInt(1, osGrpVLId)
        pstmtArtVL.setInt(2, osArtId)
        pstmtArtVL.setString(3, userId)
        pstmtArtVL.setTimestamp(4, utilDateToSqlTimestamp())
        pstmtArtVL.setString(5, userId)
        pstmtArtVL.setTimestamp(6, utilDateToSqlTimestamp())
        pstmtArtVL.setDate(7, toSqlDate(validFrom))
        pstmtArtVL.setDate(8, toSqlDate(getValidTillDate(osDef.validTill)))
        pstmtArtVL.setInt(9, 0) //0 means created
        pstmtArtVL.addBatch()
      })
      pstmtArt.executeBatch()
      pstmtArtVL.executeBatch()
     

      val exportType = RootAppConstants.EXPORT_TYPE_NEW
      val exportError = doExportOS(osDef, exportType, None, con)
      result.append(exportError)
      //Check for Overlapping articles
      if(isFromAddArt) {
        val olArtlist = checkForOverlappingArticles(con, Some(0))
        if (olArtlist.size > 0) {
            result.append("OLERR:")
            olArtlist.foreach(art => result.append(art + ";"))
            con.rollback()
        }      
      }
      
      if (!isTransactional) con.commit()
//      isSuccess = true
    } catch {
      case sqlE: SQLException => {
        log.error("Insert of OS Articles failed:" ,sqlE)
        if (!isTransactional) con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Insert of OS Articles failed:" ,e)
        if (!isTransactional) con.rollback()
        throw e
      }
    } finally {
      log.info("Insert of OS Articles successful")
      if (pstmtArt != null) pstmtArt.close()
      if (pstmtArtVL != null) pstmtArtVL.close()
      if (!isTransactional && con != null) con.close()
    } //end of try

    result
  } //end of doInsertOSArticles

  /*
   * This method is used to delete the OS Articles	
   */
  def doDeleteOSArticles(osDef: OSGroupDefEntity, user: String, sqlCon: Connection): StringBuffer = {
    var isTransactional = true
    var con = sqlCon
    if (sqlCon == null) { isTransactional = false; con = RootApp.datasource.getConnection() }
    con.setAutoCommit(false)
    var pstmtArt: PreparedStatement = null
    var pstmtArtVL: PreparedStatement = null    
    //    var isSuccess = false
    var result = new StringBuffer("")
    try {
      val artList4Terminate = osDef.osArticles.filter(art => art.validFrom.compareTo(today) <= 0)
      val artList4Delete = osDef.osArticles.diff(artList4Terminate)
      pstmtArt = con.prepareStatement("update zb_best_schema_artikel_xd set gueltig_bis = trunc(sysdate), AEND_PERS_NR = ? where best_schema_artikel_xd_id=?")
      pstmtArtVL = con.prepareStatement("update zb_best_schema_art_vl_xd set export_kz = 0, gueltig_bis = trunc(sysdate), AEND_PERS_NR = ? where best_schema_artikel_xd_id=?")

      if (artList4Terminate.size > 0) {
        artList4Terminate.foreach(art => {
          pstmtArtVL.setString(1, user)
          pstmtArtVL.setInt(2, art.best_schema_artikel_xd_id)
          
          pstmtArtVL.addBatch()
          pstmtArt.setString(1, user)
          pstmtArt.setInt(2, art.best_schema_artikel_xd_id)
          
          pstmtArt.addBatch()

        })
        pstmtArt.executeBatch()
        pstmtArtVL.executeBatch()
        //Export
        val exportError = doExportOS(osDef, RootAppConstants.EXPORT_TYPE_TERMINATE, None, con)
        result.append(exportError)
      }

      if (artList4Delete.size > 0) {
        pstmtArtVL = con.prepareStatement("update zb_best_schema_art_vl_xd set export_kz = 2 where best_schema_artikel_xd_id=?")
        artList4Delete.foreach(art => {
          pstmtArtVL.setInt(1, art.best_schema_artikel_xd_id)
          pstmtArtVL.addBatch()
        })
        pstmtArtVL.executeBatch()
        //Export
        val exportError = doExportOS(osDef, RootAppConstants.EXPORT_TYPE_DELETE, None, con)
        result.append(exportError)
        //In order to re-export in case of errors if the export gives back no message then only physical delete is done
        if (result.toString().trim() == "") {
          //Physical delete of articles
        pstmtArtVL = con.prepareStatement(osArtVLDeleteQry)
        pstmtArt = con.prepareStatement(osArtDeleteQry)
          artList4Delete.foreach(art => {
          pstmtArtVL.setInt(1, art.best_schema_artikel_xd_id)
          pstmtArt.setInt(1, art.best_schema_artikel_xd_id)
          pstmtArtVL.addBatch()
          pstmtArt.addBatch
          })
        pstmtArtVL.executeBatch()
        pstmtArt.executeBatch()
        }
      }
      if (!isTransactional) con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("Delete of OS Articles failed:" ,sqlE)
        if (!isTransactional) con.commit()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Delete of OS Articles failed:" ,e)
        if (!isTransactional) con.commit()
        throw e
      }
    } finally {
      log.info("Delete of OS Articles successful")
      if (pstmtArt != null) pstmtArt.close()
      if (pstmtArtVL != null) pstmtArtVL.close()
      if (!isTransactional && con != null) con.close()
    } //end of try    

    result
  } //end of doDeleteOSArticles  

  /*
   * This method is used to update the OS Article both valid from / until	
   */
  def doUpdateOSArticles(osDef: OSGroupDefEntity, userId: String, isValiTillChanged: Boolean, con: Connection) = {
    var pstmtArt: PreparedStatement = null
    var pstmtArtVL: PreparedStatement = null     
    try {
      con.setAutoCommit(false)
      var artList = osDef.osArticles.clone()
      pstmtArt = con.prepareStatement("update zb_best_schema_artikel_xd set gueltig_ab = ?, gueltig_bis = ?, AEND_PERS_NR = ?, LETZ_AEND_DAT = ?  where BEST_SCHEMA_ARTIKEL_XD_ID = ?")
      pstmtArtVL = con.prepareStatement("update zb_best_schema_art_vl_xd set gueltig_ab = ?, gueltig_bis = ?,  export_kz = 0, AEND_PERS_NR = ?, LETZ_AEND_DAT = ? where BEST_SCHEMA_ARTIKEL_XD_ID = ?")
      val delList = artList.filter(art=>art.validFrom.compareTo(osDef.validTill)>0)
      if(delList.size > 0) {
        osDef.osArticles_=(delList)
        doDeleteOSArticles(osDef, userId, con)
//        artList = artList.diff(delList)
        osDef.osArticles_=(artList)
      }
      
      artList.foreach(art => {
        val validFrom = if(isValiTillChanged) toSqlDate(art.validFrom) else toSqlDate(osDef._validFrom)
        pstmtArt.setDate(1, validFrom)
        pstmtArt.setDate(2, toSqlDate(getValidTillDate(osDef._validTill)))
        pstmtArt.setString(3, userId)
        pstmtArt.setTimestamp(4, utilDateToSqlTimestamp())
        pstmtArt.setInt(5, art.best_schema_artikel_xd_id)
        pstmtArt.addBatch()

        pstmtArtVL.setDate(1, validFrom)
        pstmtArtVL.setDate(2, toSqlDate(getValidTillDate(osDef._validTill)))
        pstmtArtVL.setString(3, userId)
        pstmtArtVL.setTimestamp(4, utilDateToSqlTimestamp())
        pstmtArtVL.setInt(5, art.best_schema_artikel_xd_id)
        pstmtArtVL.addBatch()
      })
      pstmtArt.executeBatch()
      pstmtArtVL.executeBatch()
     
    } catch {
      case sqlE: SQLException => {
        log.error("Update of OS Articles failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Update of OS Articles failed:" ,e)
        throw e
      }
    } finally {
      log.debug("Update of OS Articles successful")
      if (pstmtArt != null) pstmtArt.close()
      if (pstmtArtVL != null) pstmtArtVL.close()       
    } //end of try    
  }

  /*
   * This method is used insert OS definition. The OS termination and creating 
   * new ones with different validity will be done here. At any point of time if 
   * the OS is created between one OS are a over lapping OS's either two or three
   * OS will be created/updated. 
   */
  def doInsertOSDefinition(osGrp: OSGroupEntity, userId: String): StringBuffer = {
    val con = RootApp.datasource.getConnection()
    con.setAutoCommit(false)
    var result = new StringBuffer("")
    var exportType = RootAppConstants.EXPORT_TYPE_NEW
    var exportError = ""
    try {
      var osDefList = osGrp.lbDefs.toList
      osDefList.foreach(osDef => osDef.validTill_=(getValidTillDate(osDef.validTill)))
      //To identify the new one being created
      var newOSDef = osDefList.filter(_.getChangeType.equals(StateChangeType.ADD)).head
      //to remove from the list the newly created one
      val effOSDefs = osDefList.filterNot(_._id == newOSDef._id).sortBy(_._validFrom)
      if (effOSDefs.size == 0) {
        //only one record plain insert, no export required
        insertOSGDef(newOSDef, userId, con)
      } else {
        val effOSDefsList = effOSDefs
        //to find out the from index of OS being effected
        val fromFilter = effOSDefs.filter(osDef => newOSDef.validFrom.compareTo(osDef.validFrom) >= 0 && newOSDef.validFrom.compareTo(osDef.validTill) <= 0)
        val toFilter = effOSDefs.filter(osDef => newOSDef.validTill.compareTo(osDef.validFrom) >= 0 && newOSDef.validTill.compareTo(osDef.validTill) <= 0)
        val fromIdx = if (fromFilter.size == 0) -1
        else effOSDefsList.indexOf(effOSDefs.filter(osDef => newOSDef.validFrom.compareTo(osDef.validFrom) >= 0 && newOSDef.validFrom.compareTo(osDef.validTill) <= 0).head)
        //to find out the until index of OS being effected
        val untilIdx = if (toFilter.size == 0) -1
        else effOSDefsList.indexOf(effOSDefs.filter(osDef => newOSDef.validTill.compareTo(osDef.validFrom) >= 0 && newOSDef.validTill.compareTo(osDef.validTill) <= 0).head)
        var changedDef = newOSDef
        var reqOSEntity = effOSDefs.head
        //get the  nearest OS to copy articles & schedule
        if (fromIdx == -1) {
          var tmpList = effOSDefs.filter(os => os.validFrom.compareTo(changedDef.validFrom) < 0)
          if (tmpList.size > 0) reqOSEntity = tmpList.last
          else {
            tmpList = effOSDefs.filter(os => os.validFrom.compareTo(changedDef.validFrom) > 0)
            if (tmpList.size > 0) reqOSEntity = tmpList.head
          }
        } else {
          reqOSEntity = effOSDefs(fromIdx)
        }
        val invalidArticles = checkForInvalidArticles(reqOSEntity._id.get, reqOSEntity.validFrom)
        if (invalidArticles.size > 0) {
          result.append("MDERR:")
          invalidArticles.foreach(art => result.append(art + ";"))
        } else {
        val copyArticles = getOSArticles(reqOSEntity._id.get, reqOSEntity.validFrom, false)
        val copyStores = getOSStores(reqOSEntity._id.get)
        //delete the OS definition's found between the new definition valid from and valid until        
        effOSDefsList.filter(osDef => osDef.validFrom.compareTo(newOSDef.validFrom) >= 0 && osDef.validFrom.compareTo(newOSDef.validTill) <= 0).foreach(delDef => {
          doDeleteOSSchedule(delDef, con)
          doDeleteOSArticles(delDef, userId, con)
          deleteOSGDef(delDef, con)
        })
        //if os does not have parent
        if (fromIdx != -1) {
          changedDef = effOSDefsList(fromIdx).copy()
          val pValidTill = changedDef.validTill
          changedDef.validTill_=(getPriviousDayDate(newOSDef.validFrom))
          changedDef.osArticles_=(copyArticles)
          updateOSGDef(changedDef, userId, con)
          doUpdateOSArticles(changedDef, userId, true, con)
            //        Export changes to TD the updated OS def
          exportType = RootAppConstants.EXPORT_TYPE_EDIT
          exportError = doExportOS(changedDef, exportType, None, con)
          result.append(exportError)
          if (newOSDef.validTill.compareTo(pValidTill) < 0) {
            //create new def with valid till + 1 to effOSDefs.head.valid till copy articles from above updated os
            changedDef.validFrom_=(getNextDayDate(newOSDef.validTill))
            changedDef.validTill_=(pValidTill)
            changedDef.osArticles_=(copyArticles)
            insertOSGDef(changedDef, userId, con)
            doInsertOSArticles(changedDef, userId, con)
            result.append(doInsertOSSchedule(changedDef, userId, con))
          }
        }
        
        if (untilIdx > 0 && fromIdx != untilIdx) {
          changedDef = effOSDefsList(untilIdx).copy()
          changedDef.osArticles_=(copyArticles)
          changedDef.osStores_=(copyStores)
          if (changedDef.validTill.compareTo(newOSDef.validTill) > 0) {
            changedDef.validFrom_=(getNextDayDate(newOSDef.validTill))

            insertOSGDef(changedDef, userId, con)
            doInsertOSArticles(changedDef, userId, con)
            result.append(doInsertOSSchedule(changedDef, userId, con))
          }
        }
        changedDef = newOSDef
        changedDef.osArticles_=(copyArticles)
        changedDef.osStores_=(copyStores)
        insertOSGDef(changedDef, userId, con)
        doInsertOSArticles(changedDef, userId, con)
        result.append(doInsertOSSchedule(changedDef, userId, con))

      }
      //Check for Overlapping articles
      val olArtlist = checkForOverlappingArticles(con, osGrp._puar_id)
      if (olArtlist.size > 0) {
          result.append("OLERR:")
          olArtlist.foreach(art => result.append(art + ";"))
          con.rollback()
      } 
      if(!con.getAutoCommit()) con.commit()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("Insert of OS Definition failed:" ,sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Insert of OS Definition failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      log.info("Insert of OS Definition successful")
      if (con != null) con.close()
    } //end of try  
    result
  }

  //This method is used to update the OS Definitions	
  def doUpdateOSDefinition(osGrp: OSGroupEntity, userId: String): StringBuffer = {
    var con:Connection =null
    
    var result = new StringBuffer("")
    var osDefList = osGrp.lbDefs.toList
    osDefList.foreach(osDef => osDef.validTill_=(getValidTillDate(osDef.validTill)))
    try {
       con = RootApp.datasource.getConnection()
      con.setAutoCommit(false)
      var updOSDef = osDefList.filter(_.getChangeType.equals(StateChangeType.UPDATE)).head
      val updOSDefIdx = osDefList.indexOf(updOSDef)
      var changedOSDef = updOSDef
      //Export to TD the newlyCreated
      var effOSDefs = osDefList.drop(updOSDefIdx + 1).sortBy(_._validFrom)
      log.info("osdefSize"+effOSDefs.size)

      if (effOSDefs.size > 0) {
        val untilIdx = if (updOSDef.validTill.compareTo(effOSDefs.head.validFrom) < 0) 0
        else effOSDefs.indexOf(effOSDefs.filter(osDef => updOSDef.validTill.compareTo(osDef.validFrom) >= 0 && updOSDef.validTill.compareTo(osDef.validTill) <= 0).head)
        val untilDef = effOSDefs(untilIdx)
        val copyArticles = getOSArticles(untilDef._id.get, untilDef.validFrom, false)
        val copyStores = getOSStores(untilDef._id.get)

        effOSDefs.filter(osDef => osDef.validFrom.compareTo(updOSDef.validFrom) >= 0 && osDef.validFrom.compareTo(updOSDef.validTill) <= 0).foreach(delDef => {
          doDeleteOSSchedule(delDef, con)
          doDeleteOSArticles(delDef, userId, con)
          deleteOSGDef(delDef, con)
        })

        updateOSGDef(changedOSDef, userId, con)
        doUpdateOSArticles(changedOSDef, userId, true, con)
        var exportType = RootAppConstants.EXPORT_TYPE_EDIT
        var exportError = doExportOS(changedOSDef, exportType, None, con)
        result.append(exportError)

        if (!(updOSDef.validTill.compareTo(effOSDefs.last.validTill) >= 0 || effOSDefs.filter(osDef => osDef.validTill.compareTo(updOSDef.validTill) == 0).size > 0)) {
          val invalidArticles = checkForInvalidArticles(untilDef._id.get, untilDef.validFrom)
          if (invalidArticles.size > 0) {
            result.append("MDERR:")
            invalidArticles.foreach(art => result.append(art + ";"))
            con.rollback()
          } else {
            var newOSDef = effOSDefs(untilIdx).copy()
            newOSDef.osArticles_=(copyArticles)
            newOSDef.osStores_=(copyStores)
            if (updOSDef.validTill.compareTo(newOSDef.validFrom) < 0) newOSDef.validTill_=(getPriviousDayDate(newOSDef.validFrom))
            newOSDef.validFrom_=(getNextDayDate(updOSDef.validTill))
            insertOSGDef(newOSDef, userId, con)
            doInsertOSArticles(newOSDef, userId, con)
            doInsertOSSchedule(newOSDef, userId, con)
          }
        }
      }else{
         updateOSGDef(changedOSDef, userId, con)
        doUpdateOSArticles(changedOSDef, userId, true, con)
        var exportType = RootAppConstants.EXPORT_TYPE_EDIT
        var exportError = doExportOS(changedOSDef, exportType, None, con)
        result.append(exportError)
        
        val copyArticles = getOSArticles(updOSDef._id.get, updOSDef.validFrom, false)
        val copyStores = getOSStores(updOSDef._id.get)
        
        
            var newOSDef = updOSDef.copy()
            newOSDef.osArticles_=(copyArticles)
            newOSDef.osStores_=(copyStores)
              newOSDef.validTill_=(DateUtil.infiniteUtilDate)       
              newOSDef.validFrom_=(getNextDayDate(updOSDef.validTill))    
             insertOSGDef(newOSDef, userId, con)
             doInsertOSArticles(newOSDef, userId, con)
             doInsertOSSchedule(newOSDef, userId, con)
        
        } 
      
        //Check for Overlapping articles
      val olArtlist = checkForOverlappingArticles(con, osGrp._puar_id)
        if (olArtlist.size > 0) {
            result.append("OLERR:")
            olArtlist.foreach(art => result.append(art + ";"))
            con.rollback()
        }       
        if(!con.getAutoCommit()) con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("Update of OS Definitions failed:" ,sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Update of OS Definitions failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      log.info("Update of OS Definition successful")
      if (con != null) con.close()
    } //end of try
    result
  }

  /*This method is used tp update the OS Definitions	
  FUNCTION export_152_orderscheme( pi_best_schema_xd_id          NUMBER
                              , pi_valid_from                 DATE    DEFAULT NULL
                              , pi_valid_to                   DATE    DEFAULT NULL
                              , pi_changing_type              NUMBER  DEFAULT NULL
                              , pi_parameter_vl_id            NUMBER  DEFAULT -1
                              , pi_parameter_wo_id            NUMBER  DEFAULT -1
                              , pi_only_this_store_hier_lfd   NUMBER  DEFAULT -1
                              ) RETURN VARCHAR2*/
  def doExportOS(osDef: OSGroupDefEntity, exportType: Int, hierLfd: Option[Int], con: Connection): String = {
    log.info("Parameters for doExportOS::  exportType:" + exportType + "  St HierLfd:" + hierLfd + " Given OSDef:" + osDef)
//    val con = RootApp.datasource.getConnection()
    var stmt: CallableStatement = null
    var result = ""
    val osId = osDef._id.get
    val validFrom = osDef.validFrom
    val validTill = getValidTillDate(osDef.validTill)
    try {
      if (osDef.canExport()) {
        log.info("Inside Export of OS. Exporting OS: " + osDef._id.get)
        stmt = con.prepareCall("{  ? = call zb150k01.export_152_orderscheme_new(?,?,?,?,?, 'NO')  }")
        /* Register the output values */
        stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
        stmt.setInt(2, osId)
        stmt.setDate(3, toSqlDate(validFrom))
        stmt.setDate(4, toSqlDate(validTill))
        stmt.setInt(5, exportType)
        //Article VL as we do multiple delete this is set to  -1
        //stmt.setInt(6, -1)
        //As we set the hier_lfd parameter this is set to -1
        //stmt.setInt(7, -1)
        //should be set as -1 if None
        stmt.setInt(6, if (hierLfd == None) -1 else hierLfd.get)
        stmt.execute()
        val exportError = stmt.getString(1)
        result = if(exportError!=null) exportError else ""
        log.info("Export of OS done successfully!!!! " + osDef._id.get)
//        con.commit()
      }

    } catch {
      case sqlE: SQLException => {
        log.error("Export of OS Definition failed:" ,sqlE)
//        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Update of OS Definition failed:" ,e)
//        con.rollback()
        throw e
      }
    } finally {
      log.info("Export of OS Definition status:" + result)
//      if (con != null) con.close()
    } //end of try
    
    result
  }//end of doExportOS
  
  //to find the given article OS details
    def getOSForArticle(avg: ArtVarGeb): Option[OSDefinitionFilterEntity] = {
    var lbOSDefFilter = new ListBuffer[OSDefinitionFilterEntity]()
    val con = RootApp.datasource.getConnection()
    val pstmt = con.prepareStatement(osForArticleQuery)
    var result = new StringBuffer("")
    var df = RootApp.dateFormat
//    var osDefList = osGrp.lbDefs.toList
      try {
        pstmt.setInt(1, avg.artNo)
        pstmt.setInt(2, avg.varNo)
        pstmt.setInt(3, avg.gebNo)
        val rs = pstmt.executeQuery()
        while(rs.next()) {
          val filerEntity = new OSDefinitionFilterEntity( rs.getInt("puar"), getNextDayDate(), rs.getInt("grpid"), rs.getString("grpname"), 
              rs.getInt("osid"), rs.getString("osbez"), df.format(rs.getDate("validfrom")).toString(), df.format(rs.getDate("validto")).toString(), 0);
          filerEntity.noHolidayShift_=(rs.getBoolean("holidayshift"))
          lbOSDefFilter.append(filerEntity)
        }
    } catch {
      case sqlE: SQLException => {
        log.error("Get of OS Definitions faile for Art :" + avg.toString() ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Get of OS Definitions faile for Art :" + avg.toString()  ,e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try
    if(lbOSDefFilter.size > 0) Some(lbOSDefFilter.head) else None 
  }

  /**
   * To get the sales line id by giving sales line number.
   */
  def getNoOfAssignedArticles(osDefId: Integer): Option[Int] = {
    var isSaved = false
    var result: Option[Int] = None
    val con = RootApp.datasource.getConnection()
    try {
      val pstmt = con.prepareStatement(osDefArtCount)
      pstmt.setInt(1, osDefId)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = Option(rs.getInt("art_count"))
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("For a given definition id, fetching article count faliled: osDefId" + osDefArtCount ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("For a given definition id, fetching article count faliled:" + osDefArtCount ,e)
        throw e
      }
    } finally {
      log.debug("For osDefId Id:" + osDefId + " count of articles:" + result)
      if (con != null) con.close()
    } //end of try

    result
  }//end of SLID	   
  
  
  /**
   * To get the closed stores .
   */
  def getMaintainenceStores: ListBuffer[Int] = {
    var closedStores = ListBuffer[Int]()
    var pstmt: PreparedStatement = null
    var con:Connection =null
   
    try {
      con = RootApp.datasource.getConnection()
      pstmt = con.prepareStatement("SELECT zbm.bkz FROM zb_bkz_maintenance zbm WHERE is_closed=1 and TRUNC(sysdate) BETWEEN zbm.gueltig_ab AND zbm.gueltig_bis")
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        closedStores.+=(rs.getInt("bkz"))
        println(closedStores)
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
         throw sqlE
      }
      case e: Throwable => {
        throw e
      }
    } finally {
      if(pstmt!=null) pstmt.close()
      if (con != null) con.close()
    } //end of try

    closedStores
  }//end of getMaintainenceStores
  
  def getValidTillDate(tillDate: Date) = if(tillDate==null) infiniteUtilDate else tillDate
  
  
   /*
	 * set  the setDelDay1
	 */
   def getDelDay1(storeEnt:OSStoreEntity, ordDay:Date):Date = {
		var delDay : Date = null
		val con = RootApp.datasource.getConnection()
		var stmt: CallableStatement = null
		 try{
			 				stmt  = con.prepareCall("{  ? = call zb020k01.get_lief_dat(?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,? )  }")     
			   				/* Register the output values */
				 			stmt.registerOutParameter(1, java.sql.Types.DATE)
							/* set the input values */
							stmt.setDate(2, DateUtil.toSqlDate(ordDay))
							//println("=======================================================")
							//println("Order Day  : " + ordDay)
							  
							if (storeEnt.LT1== None) stmt.setObject(3, null) else stmt.setInt(3, storeEnt.LT1.get)

							if (storeEnt.bestelltag_Mo | storeEnt.foundLT14OPL != None) stmt.setInt(4, 1) else stmt.setInt(4, 0)
							if (storeEnt.lieferzeit1_Mo == None) stmt.setObject(5, null) else stmt.setInt(5, storeEnt.lieferzeit1_Mo.get)
							
							if (storeEnt.bestelltag_Di | storeEnt.foundLT14OPL != None) stmt.setInt(6, 1) else stmt.setInt(6, 0)
							if (storeEnt.lieferzeit1_Di == None) stmt.setObject(7, null) else stmt.setInt(7, storeEnt.lieferzeit1_Di.get)

							if (storeEnt.bestelltag_Mi | storeEnt.foundLT14OPL != None) stmt.setInt(8, 1) else stmt.setInt(8, 0)
							if (storeEnt.lieferzeit1_Mi == None) stmt.setObject(9, null) else stmt.setInt(9, storeEnt.lieferzeit1_Mi.get)

							if (storeEnt.bestelltag_Do | storeEnt.foundLT14OPL != None ) stmt.setInt(10, 1) else stmt.setInt(10, 0)
							if (storeEnt.lieferzeit1_Do == None) stmt.setObject(11, null) else stmt.setInt(11, storeEnt.lieferzeit1_Do.get)
							
							if (storeEnt.bestelltag_Fr | storeEnt.foundLT14OPL != None) stmt.setInt(12, 1) else stmt.setInt(12, 0)
							if (storeEnt.lieferzeit1_Fr == None) stmt.setObject(13, null) else stmt.setInt(13, storeEnt.lieferzeit1_Fr.get)
							
							if (storeEnt.bestelltag_Sa | storeEnt.foundLT14OPL != None) stmt.setInt(14, 1) else stmt.setInt(14, 0)
							if (storeEnt.lieferzeit1_Sa == None) stmt.setObject(15, null) else stmt.setInt(15, storeEnt.lieferzeit1_Sa.get)

							if (storeEnt.bestelltag_So | storeEnt.foundLT14OPL != None) stmt.setInt(16, 1) else stmt.setInt(16, 0)
							if (storeEnt.lieferzeit1_So == None) stmt.setObject(17, null) else stmt.setInt(17, storeEnt.lieferzeit1_So.get)

							//println("hier_lfd : " + storeEnt.hier_lfd.map(_.toInt).getOrElse(RootApp.vl_HierLfd))
							
							stmt.setInt(18, storeEnt.hier_lfd.map(_.toInt).getOrElse(RootApp.vl_HierLfd)) 
							
							stmt.setNull(19,java.sql.Types.DATE)
							stmt.setDate(20	, DateUtil.toSqlDate(ordDay))
							/* Execute the procedure call */
							stmt.execute();
				
				 			/* Fetch the result from the out parameters */
							var delDay1 = stmt.getDate(1)
							log.info("setDelDay1: delDay1:"+delDay1)
							if(delDay1 != null)	 {
							  delDay = DateUtil.toUtilDate(delDay1)
							  //println("DelDay1 : " + delDay1)
							}
							
		    }catch {
		    	case sqlE:SQLException => { 
				log.error("setDelDay1() for a given filter criteria is failed:" ,sqlE)
				throw sqlE
		    	}
		    	case e:Exception => {
		 		log.error("setDelDay1() for a given filter criteria is failed:" ,e)
				throw e
		    	}
	     	}finally {
	     		if (stmt != null) stmt.close()
	     		con.close()
	     	}//end of finally
	     	delDay
  } // end of setDelDay1 	
    
 	/*
	 * set  the setDelDay1
	 */
   def getDelDay2(storeEnt:OSStoreEntity, ordDay:Date, delDay1:Date):Date = {
		var delDay : Date = null
		val con = RootApp.datasource.getConnection()
		var stmt: CallableStatement = null
		 try{
			 				stmt  = con.prepareCall("{  ? = call zb020k01.get_lief_dat(?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,? )  }")     
			   				/* Register the output values */
				 			stmt.registerOutParameter(1, java.sql.Types.DATE)
							/* set the input values */
							stmt.setDate(2, DateUtil.toSqlDate(ordDay))
							  
							if (storeEnt.LT2== None) stmt.setObject(3, null) else stmt.setInt(3, storeEnt.LT2.get)

							if (storeEnt.bestelltag_Mo | storeEnt.foundLT14OPL != None) stmt.setInt(4, 1) else stmt.setInt(4, 0)
							if (storeEnt.lieferzeit2_Mo == None) stmt.setObject(5, null) else stmt.setInt(5, storeEnt.lieferzeit2_Mo.get)
							
							if (storeEnt.bestelltag_Di | storeEnt.foundLT14OPL != None) stmt.setInt(6, 1) else stmt.setInt(6, 0)
							if (storeEnt.lieferzeit2_Di == None) stmt.setObject(7, null) else stmt.setInt(7, storeEnt.lieferzeit2_Di.get)

							if (storeEnt.bestelltag_Mi | storeEnt.foundLT14OPL != None) stmt.setInt(8, 1) else stmt.setInt(8, 0)
							if (storeEnt.lieferzeit2_Mi == None) stmt.setObject(9, null) else stmt.setInt(9, storeEnt.lieferzeit2_Mi.get)

							if (storeEnt.bestelltag_Do | storeEnt.foundLT14OPL != None) stmt.setInt(10, 1) else stmt.setInt(10, 0)
							if (storeEnt.lieferzeit2_Do == None) stmt.setObject(11, null) else stmt.setInt(11, storeEnt.lieferzeit2_Do.get)
							
							if (storeEnt.bestelltag_Fr | storeEnt.foundLT14OPL != None) stmt.setInt(12, 1) else stmt.setInt(12, 0)
							if (storeEnt.lieferzeit2_Fr == None) stmt.setObject(13, null) else stmt.setInt(13, storeEnt.lieferzeit2_Fr.get)
							
							if (storeEnt.bestelltag_Sa | storeEnt.foundLT14OPL != None) stmt.setInt(14, 1) else stmt.setInt(14, 0)
							if (storeEnt.lieferzeit2_Sa == None) stmt.setObject(15, null) else stmt.setInt(15, storeEnt.lieferzeit2_Sa.get)

							if (storeEnt.bestelltag_So | storeEnt.foundLT14OPL != None) stmt.setInt(16, 1) else stmt.setInt(16, 0)
							if (storeEnt.lieferzeit2_So == None) stmt.setObject(17, null) else stmt.setInt(17, storeEnt.lieferzeit2_So.get)

							//println("hier_lfd : " + storeEnt.hier_lfd.map(_.toInt).getOrElse(RootApp.vl_HierLfd))
							
							stmt.setInt(18, storeEnt.hier_lfd.map(_.toInt).getOrElse(RootApp.vl_HierLfd)) 
							
							if(delDay1!=null)	stmt.setDate(19, DateUtil.toSqlDate(delDay1))
							else stmt.setNull(19, java.sql.Types.DATE)
							stmt.setDate(20	, DateUtil.toSqlDate(ordDay))
							/* Execute the procedure call */
							stmt.execute();
				
				 			/* Fetch the result from the out parameters */
							var delDay2 = stmt.getDate(1)
							//log.debug("setDelDay1: delDay1:"+delDay1)
							if(delDay2 != null)	 {
							  delDay = DateUtil.toUtilDate(delDay2)
							  //println("DelDay2 : " + delDay2)
							}
							
							
		    }catch {
		    	case sqlE:SQLException => { 
				log.error("setDelDay1() for a given filter criteria is failed:" ,sqlE)
				throw sqlE
		    	}
		    	case e:Exception => {
		 		log.error("setDelDay1() for a given filter criteria is failed:" ,e)
				throw e
		    	}
	     	}finally {
	     		if (stmt != null) stmt.close()
	     		con.close()
	     	}//end of finally
	     	delDay
  } // end of setDelDay1 
  
  
   //to save NoHolidayShift StaTUS
  def isNoHolidayShift(modelEnty: OSDefinitionFilterEntity): Boolean = {
    val con = RootApp.datasource.getConnection
    var prst: PreparedStatement = null
    val holiday_kz = if (modelEnty.noHolidayShift) 1 else 0
    var result = false
    try {
      prst = con.prepareStatement(updateNoHolidayShift)
      prst.setInt(1, holiday_kz)
      prst.setInt(2, modelEnty.defId)
      prst.executeUpdate()
      result = true
    } catch {
      case sql: SQLException =>
        log.error("error occured in updateStatusAndKeyForStore", sql); throw sql
      case e: Exception => log.error("error occured in updateStatusAndKeyForStore", e); throw e

    } finally {
      prst.close()
      con.close()
    }
    result
  }// end of isNoHolidayShift()

   val updateNoHolidayShift = "update ZB_BEST_SCHEMA_XD set holiday_kz = ? where BEST_SCHEMA_XD_ID = ?"

  /* SL hier lfd */
  var osgWithDefsQuery = """ 
SELECT DISTINCT osg.best_schema_grp_xd_id OSG_ID, osg.eksg_xd_id as PUAR, osg.best_schema_grp_bez as OSG_NAME 
  FROM zb_best_schema_grp_xd osg,
       zb_best_schema_xd os,
       zb_best_schema_grp_vl_xd osgh,
       zb_eksg_xd puar,
       zb_vl sl
WHERE osg.best_schema_grp_xd_id = os.best_schema_grp_xd_id
   AND osg.eksg_xd_id = puar.eksg_xd_id
   AND osg.best_schema_grp_xd_id = osgh.best_schema_grp_xd_id
   AND osgh.vl_id = sl.vl_id
   AND (trunc(?)  BETWEEN os.gueltig_ab AND os.gueltig_bis OR trunc(?) < os.gueltig_ab)
   AND puar.eksg = ?
   AND sl.hier_lfd IN ( ? )
"""

  var osgWithoutDefsQuery = """
SELECT DISTINCT osg.best_schema_grp_xd_id OSG_ID, osg.eksg_xd_id as PUAR, osg.best_schema_grp_bez as OSG_NAME from 
                         ZB_BEST_SCHEMA_GRP_XD  osg, 
                         ZB_BEST_SCHEMA_GRP_VL_XD  osgh,
                         zb_eksg_xd puar,
                         zb_vl sl			
    WHERE osg.best_schema_grp_xd_id not in (
          select g.best_schema_grp_xd_id from ZB_BEST_SCHEMA_XD a, ZB_BEST_SCHEMA_GRP_XD g where 
          a.best_schema_grp_xd_id = g.best_schema_grp_xd_id)            
    AND osg.eksg_xd_id = puar.eksg_xd_id
    AND puar.eksg = ?      
    AND osg.best_schema_grp_xd_id = osgh.best_schema_grp_xd_id      
    AND osgh.vl_id = sl.vl_id
    AND sl.hier_lfd IN ( ? )    
"""

  var osgDefsQuery = """
select best_schema_xd_id as DEF_ID, best_schema_grp_xd_id as GROUP_ID, best_schema_bez as DEF_COMMENT, gueltig_ab as VALID_FROM, gueltig_bis VLID_TILL ,HOLIDAY_KZ HOLIDAY
    from zb_best_schema_xd where (trunc(?) between gueltig_ab and gueltig_bis or trunc(?) <= gueltig_bis) and best_schema_grp_xd_id in (
"""     

  var osgDefQuery = """
select best_schema_xd_id as DEF_ID, best_schema_grp_xd_id as GROUP_ID, best_schema_bez as DEF_COMMENT, gueltig_ab as VALID_FROM, gueltig_bis VLID_TILL ,HOLIDAY_KZ HOLIDAY
    from zb_best_schema_xd where best_schema_xd_id in (
"""

  val osScheduleQry = """"
	select osGrp.best_schema_grp_xd_id osGrpId, os.best_schema_xd_id osId, osGrpVl.best_schema_grp_vl_xd_id osGrpVlId, osGrpVl.vl_id osGrpVl,
	osGrp.best_schema_grp_bez osGrp, os.gueltig_ab osValidFrom, os.gueltig_bis osValidTo, os.best_schema_bez osComment,  osArt.art_nr artNr, osArt.var varNr, osArt.gebi_nr gebiNr,
	osSch.hier_lfd stHLfd, osSch.lieferzeit1 osDLt1, osSch.lieferzeit2 osDLt2,
	osSch.kz_bestelltag_mo od1Mo, osSch.kz_bestelltag_di od1Di, osSch.kz_bestelltag_mi od1Mi, osSch.kz_bestelltag_do od1Do, osSch.kz_bestelltag_fr od1Fr, osSch.kz_bestelltag_sa od1Sa, osSch.kz_bestelltag_so od1So,
	osSch.kz_zweite_lief_mo od2Mo, osSch.kz_zweite_lief_di od2Di, osSch.kz_zweite_lief_mi od2Mi, osSch.kz_zweite_lief_do od2Do, osSch.kz_zweite_lief_fr, osSch.kz_zweite_lief_sa od2Sa, osSch.kz_zweite_lief_so od2So
	 from  zb_eksg_xd puar, zb_best_schema_grp_vl_xd osGrpVl, zb_best_schema_grp_xd osGrp, zb_best_schema_xd os,
	 zb_best_schema_art_vl_xd osArtVl, zb_best_schema_artikel_xd osArt, zb_best_schema_hier_lief_wo_xd osSch
	 where osGrp.eksg_xd_id = puar.eksg_xd_id
	and osGrpVl.best_schema_grp_xd_id = osGrp.best_schema_grp_xd_id
	and os.best_schema_grp_xd_id=osGrp.best_schema_grp_xd_id
	and osArtVl.best_schema_grp_vl_xd_id=osGrpVl.best_schema_grp_vl_xd_id
	and osArtVl.best_schema_artikel_xd_id = osArt.best_schema_artikel_xd_id
	and osSch.best_schema_xd_id=os.best_schema_xd_id
  	and puar.eksg = ?
  	and os.best_schema_grp_xd_id = ?
  	and os.best_schema_xd_id = ?    
  """

  val osStoresQry = """
	select distinct st.bkz stNr, osSch.best_schema_hier_lief_wo_xd_id schedId, os.best_schema_xd_id osId, osSch.hier_lfd stHLfd, osSch.lieferzeit1 osDLt1, osSch.lieferzeit2 osDLt2,
	 osSch.kz_bestelltag_mo od1Mo, osSch.kz_bestelltag_di od1Di, osSch.kz_bestelltag_mi od1Mi, osSch.kz_bestelltag_do od1Do, osSch.kz_bestelltag_fr od1Fr, osSch.kz_bestelltag_sa od1Sa, osSch.kz_bestelltag_so od1So,
	 osSch.kz_zweite_lief_mo od2Mo, osSch.kz_zweite_lief_di od2Di, osSch.kz_zweite_lief_mi od2Mi, osSch.kz_zweite_lief_do od2Do, osSch.kz_zweite_lief_fr od2Fr, osSch.kz_zweite_lief_sa od2Sa, osSch.kz_zweite_lief_so od2So,
     osSch.lieferzeit1_mo lt1Mo, osSch.lieferzeit1_di lt1Di, osSch.lieferzeit1_mi lt1Mi, osSch.lieferzeit1_do lt1Do, osSch.lieferzeit1_fr lt1Fr, osSch.lieferzeit1_sa lt1Sa, osSch.lieferzeit1_so lt1So,
     osSch.lieferzeit2_mo lt2Mo, osSch.lieferzeit2_di lt2Di, osSch.lieferzeit2_mi lt2Mi, osSch.lieferzeit2_do lt2Do, osSch.lieferzeit2_fr lt2Fr, osSch.lieferzeit2_sa lt2Sa, osSch.lieferzeit2_so lt2So
	from  zb_best_schema_xd os, zb_best_schema_hier_lief_wo_xd osSch, rt_bkz2 st
	where osSch.best_schema_xd_id = os.best_schema_xd_id
    and os.best_schema_xd_id = ? and osSch.export_kz <> 2
    and st.hier_lfd(+) = osSch.hier_lfd AND 
  osSch.hier_lfd  NOT IN
    (SELECT zbm.hier_lfd FROM zb_bkz_maintenance zbm WHERE is_closed=1 and TRUNC(sysdate) BETWEEN zbm.gueltig_ab
                                         AND zbm.gueltig_bis
    )
   """
    


  val osArticlesQry =
    """
   select distinct osArt.art_nr artNr, osArt.var varNr, osArt.gebi_nr gebiNr, art.art_bez, art.sorten_text, osArt.GUELTIG_AB validFrom, osArt.GUELTIG_BIS validTill,
    osGrpVl.best_schema_grp_vl_xd_id osGrpVlId, osArt.best_schema_artikel_xd_id osArtId, osartvl.best_schema_art_vl_xd_id osArtVlId, 
    os.best_schema_xd_id osId, art.groessen_text sizetext 
    from  zb_best_schema_grp_vl_xd osGrpVl, zb_best_schema_grp_xd osGrp, zb_best_schema_xd os,
    zb_best_schema_art_vl_xd osArtVl, zb_best_schema_artikel_xd osArt, zb_artikel_view art 
    where osGrpVl.best_schema_grp_xd_id = osGrp.best_schema_grp_xd_id
    and os.best_schema_grp_xd_id=osGrp.best_schema_grp_xd_id
    and osArtVl.best_schema_grp_vl_xd_id=osGrpVl.best_schema_grp_vl_xd_id
    and osArtVl.best_schema_artikel_xd_id = osArt.best_schema_artikel_xd_id
    and os.best_schema_xd_id=osArt.best_schema_xd_id
   and art.art_nr=osArt.art_nr
   and art.var=osart.var
   and art.gebi_nr=osart.gebi_nr 
  and trunc(?) between art.maj_gueltig_ab and art.maj_gueltig_bis
  and trunc(?) between art.mam_gueltig_ab and art.mam_gueltig_bis
  and trunc(?) between art.max_gueltig_ab and art.max_gueltig_bis
  and trunc(?) between osArt.gueltig_ab and osArt.gueltig_bis
  and trunc(?) between osArtVl.gueltig_ab and osArtVl.gueltig_bis
  and os.best_schema_xd_id = ?
  and osartvl.export_kz <> 2
   """
    
  val osArticlesMissingInMD =
    """
  select osart.art_nr, osart.var, osart.gebi_nr  from zb_best_schema_artikel_xd osart, zb_best_schema_art_vl_xd osArtVl where 1=1
  and not exists ( select 1 from zb_artikel_view art
  where art.art_nr=osArt.art_nr
  and art.var=osart.var
  and art.gebi_nr=osart.gebi_nr
  and trunc(?) between art.maj_gueltig_ab and art.maj_gueltig_bis
  and trunc(?) between art.mam_gueltig_ab and art.mam_gueltig_bis
  and trunc(?) between art.max_gueltig_ab and art.max_gueltig_bis)
  and trunc(?) between osArt.gueltig_ab and osArt.gueltig_bis
  and trunc(?) between osArtVl.gueltig_ab and osArtVl.gueltig_bis
  and osart.best_schema_artikel_xd_id=osartvl.best_schema_artikel_xd_id
  and osart.best_schema_xd_id = ?
  and osartvl.export_kz <> 2
   """    
   
  val osDefArtCount = """  
	   select count(*) as art_count from  zb_best_schema_xd os,
	    zb_best_schema_art_vl_xd osArtVl, zb_best_schema_artikel_xd osArt
	    where os.best_schema_xd_id = osart.best_schema_xd_id
	    and osart.best_schema_artikel_xd_id = osartvl.best_schema_artikel_xd_id
	    and (trunc(sysdate) between osArt.gueltig_ab and osArt.gueltig_bis or trunc(sysdate) < osArt.gueltig_ab) 
	    and (trunc(sysdate) between osArtVl.gueltig_ab and osArtVl.gueltig_bis or trunc(sysdate) < osArtVl.gueltig_ab)
	    and os.best_schema_xd_id = ?  
    """
    

  val osSechduleInsertQry = """
	insert into zb_best_schema_hier_lief_wo_xd (BEST_SCHEMA_HIER_LIEF_WO_XD_ID,LIEFERZEIT1,LIEFERZEIT2,
	KZ_BESTELLTAG_MO,KZ_BESTELLTAG_DI,KZ_BESTELLTAG_MI,KZ_BESTELLTAG_DO,KZ_BESTELLTAG_FR,KZ_BESTELLTAG_SA,KZ_BESTELLTAG_SO,
	KZ_ZWEITE_LIEF_MO,KZ_ZWEITE_LIEF_DI,KZ_ZWEITE_LIEF_MI,KZ_ZWEITE_LIEF_DO,KZ_ZWEITE_LIEF_FR,KZ_ZWEITE_LIEF_SA,KZ_ZWEITE_LIEF_SO,
	HIER_LFD,BEST_SCHEMA_XD_ID,ERST_PERS_NR,ERST_DAT,AEND_PERS_NR,LETZ_AEND_DAT,
	LIEFERZEIT1_MO,LIEFERZEIT1_DI,LIEFERZEIT1_MI,LIEFERZEIT1_DO,LIEFERZEIT1_FR,LIEFERZEIT1_SA,LIEFERZEIT1_SO,
	LIEFERZEIT2_MO,LIEFERZEIT2_DI,LIEFERZEIT2_MI,LIEFERZEIT2_DO,LIEFERZEIT2_FR,LIEFERZEIT2_SA,LIEFERZEIT2_SO, EXPORT_KZ)
	 values(
	 ?,--HAS_SEQ01.nextval(BEST_SCHEMA_HIER_LIEF_WO_XD_ID)
	 ?,--1 LIEFERZEIT1
	 ?,--2 LIEFERZEIT2,
	 ?,--3 KZ_BESTELLTAG_MO,
	 ?,--4 KZ_BESTELLTAG_DI,
	 ?,--5 KZ_BESTELLTAG_MI,
	 ?,--6 KZ_BESTELLTAG_DO,
	 ?,--7 KZ_BESTELLTAG_FR,
	 ?,--8 KZ_BESTELLTAG_SA,
	 ?,--9 KZ_BESTELLTAG_SO,
	 ?,--10 KZ_ZWEITE_LIEF_MO,
	 ?,--11 KZ_ZWEITE_LIEF_DI,
	 ?,--12 KZ_ZWEITE_LIEF_MI,
	 ?,--13 KZ_ZWEITE_LIEF_DO,
	 ?,--14 KZ_ZWEITE_LIEF_FR,
	 ?,--15 KZ_ZWEITE_LIEF_SA,
	 ?,--16 KZ_ZWEITE_LIEF_SO,
	 ?,--17 HIER_LFD,
	 ?,--18 BEST_SCHEMA_XD_ID,
	 ?,--19 ERST_PERS_NR,
	 ?,--20 ERST_DAT,
	 ?,--21 AEND_PERS_NR,
	 ?,--22 LETZ_AEND_DAT,
	 ?,--23 LIEFERZEIT1_MO,
	 ?,--24 LIEFERZEIT1_DI,
	 ?,--25 LIEFERZEIT1_MI,
	 ?,--26 LIEFERZEIT1_DO,
	 ?,--27 LIEFERZEIT1_FR,
	 ?,--28 LIEFERZEIT1_SA,
	 ?,--29 LIEFERZEIT1_SO,
	 ?,--30 LIEFERZEIT2_MO,
	 ?,--31 LIEFERZEIT2_DI,
	 ?,--32 LIEFERZEIT2_MI,
	 ?,--33 LIEFERZEIT2_DO,
	 ?,--34 LIEFERZEIT2_FR,
	 ?,--35 LIEFERZEIT2_SA,
	 ?,--36 LIEFERZEIT2_SO,
     0 --37 EXPORT_KZ
    )    
"""

  val osScheduleUpdateQry = """
  UPDATE zb_best_schema_hier_lief_wo_xd
  set LIEFERZEIT1=?, --1
  LIEFERZEIT2=?,     --2
	KZ_BESTELLTAG_MO=?,KZ_BESTELLTAG_DI=?,KZ_BESTELLTAG_MI=?,KZ_BESTELLTAG_DO=?,KZ_BESTELLTAG_FR=?,KZ_BESTELLTAG_SA=?,KZ_BESTELLTAG_SO=?,--3 to 9
	KZ_ZWEITE_LIEF_MO=?,KZ_ZWEITE_LIEF_DI=?,KZ_ZWEITE_LIEF_MI=?,KZ_ZWEITE_LIEF_DO=?,KZ_ZWEITE_LIEF_FR=?,KZ_ZWEITE_LIEF_SA=?,KZ_ZWEITE_LIEF_SO=?,--10 to 16
    AEND_PERS_NR=?,LETZ_AEND_DAT=?,--17 to 18
	LIEFERZEIT1_MO=?,LIEFERZEIT1_DI=?,LIEFERZEIT1_MI=?,LIEFERZEIT1_DO=?,LIEFERZEIT1_FR=?,LIEFERZEIT1_SA=?,LIEFERZEIT1_SO=?,--19 to 25
	LIEFERZEIT2_MO=?,LIEFERZEIT2_DI=?,LIEFERZEIT2_MI=?,LIEFERZEIT2_DO=?,LIEFERZEIT2_FR=?,LIEFERZEIT2_SA=?,LIEFERZEIT2_SO=?, --26 to 32
    EXPORT_KZ = 0 --export flag set to 0
  WHERE best_schema_hier_lief_wo_xd_id=?
  """

  val osScheduleDeleteQry = """
   DELETE FROM zb_best_schema_hier_lief_wo_xd 
   WHERE best_schema_hier_lief_wo_xd_id=? 
 """

  val osArtGrpVLInsertQry = """
	insert into zb_best_schema_grp_vl_xd (BEST_SCHEMA_GRP_VL_XD_ID,BEST_SCHEMA_GRP_XD_ID,VL_ID,ERST_PERS_NR,ERST_DAT,AEND_PERS_NR,LETZ_AEND_DAT) 
	values (
	HBQ_SEQ01.nextval,--1 BEST_SCHEMA_GRP_VL_XD_ID
	?,--2 BEST_SCHEMA_GRP_XD_ID
	?,--3 VL_ID
	?,--4 ERST_PERS_NR
	?,--5 ERST_DAT
	?,--6 AEND_PERS_NR
	? --7 LETZ_AEND_DAT
	)
 """
  val osArtVLInsertQry = """
	insert into zb_best_schema_art_vl_xd (BEST_SCHEMA_ART_VL_XD_ID,BEST_SCHEMA_GRP_VL_XD_ID,BEST_SCHEMA_ARTIKEL_XD_ID,
	ERST_PERS_NR,ERST_DAT,AEND_PERS_NR,LETZ_AEND_DAT,GUELTIG_AB,GUELTIG_BIS,EXPORT_KZ) 
	values (
	HAR_SEQ01.nextval,--1 BEST_SCHEMA_ART_VL_XD_ID
	?,--2 BEST_SCHEMA_GRP_VL_XD_ID
	?,--3 BEST_SCHEMA_ARTIKEL_XD_ID
	?,--4 ERST_PERS_NR
	?,--5 ERST_DAT
	?,--6 AEND_PERS_NR
	?,--7 LETZ_AEND_DAT
	?,--8 GUELTIG_AB
	?,--9 GUELTIG_BIS
	? --10 EXPORT_KZ
	)
 """
  val osArtInsertQry = """
	insert into zb_best_schema_artikel_xd (BEST_SCHEMA_ARTIKEL_XD_ID,ART_NR,VAR,GEBI_NR,BEST_SCHEMA_XD_ID,ERST_PERS_NR,ERST_DAT,AEND_PERS_NR,LETZ_AEND_DAT,GUELTIG_AB,GUELTIG_BIS) 
	values (
	?,--1 HAQ_SEQ01.nextval(BEST_SCHEMA_ARTIKEL_XD_ID)
	?,--2 ART_NR
	?,--3 VAR
	?,--4 GBI_NR
	?,--5 BEST_SCHEMA_XD_ID
	?,--6 ERST_PERS_NR
	?,--7 ERST_DAT
	?,--8 AEND_PERS_NR
	?,--9 LETZ_AEND_DAT
	?,--10 GUELTIG_AB
	? --11 GUELTIG_BIS
	)   
	   
 """
//  val osArtGrpVLDeleteQry = "delete from zb_best_schema_grp_vl_xd where BEST_SCHEMA_ART_VL_XD_ID = ?"

  val osArtVLDeleteQry = "delete from zb_best_schema_art_vl_xd where BEST_SCHEMA_ARTIKEL_XD_ID = ?"

  val osArtDeleteQry = "delete from zb_best_schema_artikel_xd where BEST_SCHEMA_ARTIKEL_XD_ID = ?"

  val artUpdateExportKzQry = """ update zb_best_schema_art_vl_xd set export_kz = ? where best_schema_artikel_xd_id in(
  	select best_schema_artikel_xd_id from zb_best_schema_artikel_xd where 
  	trunc(sysdate + 1) between gueltig_ab and gueltig_bis and export_kz <> 2
	and best_schema_xd_id = ?) """
  
    
  val osSchedUpdExportKzQry = "update zb_best_schema_hier_lief_wo_xd set export_kz=? where best_schema_hier_lief_wo_xd_id=? "
  val osAllSchedUpdExportKzQry = "update zb_best_schema_hier_lief_wo_xd set export_kz=? where best_schema_xd_id=? "
  val osForArticleQuery = """
	  select  pa.eksg puar, osgrp.best_schema_grp_xd_id grpid, osgrp.best_schema_grp_bez grpname, os.best_schema_xd_id osid, os.best_schema_bez osbez, os.gueltig_ab validfrom, os.gueltig_bis validto
	   , os.holiday_kz holidayshift from  zb_eksg_xd pa, zb_best_schema_grp_xd osgrp, zb_best_schema_xd os, zb_best_schema_artikel_xd osart
	  where pa.eksg_xd_id=osgrp.eksg_xd_id
	  and os.best_schema_grp_xd_id=osGrp.best_schema_grp_xd_id
	  and os.best_schema_xd_id = osart.best_schema_xd_id
      and (trunc(sysdate+1) between osArt.gueltig_ab and osArt.gueltig_bis or trunc(sysdate) < osArt.gueltig_ab)
	  and osArt.art_nr = ?
	  and osArt.var = ?
	  and osArt.gebi_nr = ?    
	  and rownum = 1
	  order by osArt.gueltig_ab
  """
  val OSGInsertQuery = """
      insert into ZB_BEST_SCHEMA_GRP_XD (BEST_SCHEMA_GRP_XD_ID, BEST_SCHEMA_GRP_BEZ, EKSG_XD_ID, ERST_PERS_NR, ERST_DAT, AEND_PERS_NR, LETZ_AEND_DAT) 
       values ( ?,?, (select eksg_xd_id from zb_eksg_xd where eksg = ?),?,trunc(sysdate),?, sysdate)
  """
  val OSGVLInsertOsgQuery = """insert into ZB_BEST_SCHEMA_GRP_VL_XD (BEST_SCHEMA_GRP_VL_XD_ID, BEST_SCHEMA_GRP_XD_ID, VL_ID, ERST_PERS_NR, ERST_DAT, AEND_PERS_NR, LETZ_AEND_DAT) 
    values (HBQ_SEQ01.nextval, ?, ?, ?, trunc(sysdate), ?, sysdate)
  """
  val OSDefInsertQuery = """
    insert into ZB_BEST_SCHEMA_XD (BEST_SCHEMA_XD_ID,  GUELTIG_AB, GUELTIG_BIS, BEST_SCHEMA_BEZ, EXPORT_KZ, BEST_SCHEMA_GRP_XD_ID, ERST_PERS_NR, ERST_DAT, AEND_PERS_NR, LETZ_AEND_DAT,HOLIDAY_KZ)  
    values (?, ?, ?, ?, 0, ?, ?, trunc(sysdate), ?, sysdate,?)
    
  """
    
  val checkForOSArticleQry = "";
  
   val artInfoQry = """
                        select 
						art.art_bez as artDesc 
    					,art.sg_nummer  sgNr
    					,art.gebi content_bundle 
						,art.sorten_text sorttext
			            ,art.groessen_text sizetext 
		  				,ZB150K01.getSubsysNr(art.art_nr, art.var, art.gebi_nr, ?, vl.hier_lfd)  subsys 
						from zb_artikel_view  art, zb_vl vl 
						where  1=1
						and rownum  = 1 
		  			and vl.kz_aktiv = 1 and vl.sub_in_hier_lfd is null 
						and art.art_nr  = ?
						and art.var     = ?
						and art.gebi_nr = ?
    					and trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
          				and trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
          				and trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
	  				"""

  val overlappingValidityCheck = """
		select a.best_schema_xd_id, a.art_nr, a.var, a.gebi_nr, a.gueltig_ab, a.gueltig_bis 
		from zb_best_schema_artikel_xd a, zb_best_schema_artikel_xd b
		where a.art_nr=b.art_nr
		and (a.gueltig_ab < b.gueltig_ab and a.gueltig_bis > b.gueltig_bis
		OR (a.gueltig_ab between b.gueltig_ab and b.gueltig_bis
		      OR a.gueltig_bis between b.gueltig_ab and b.gueltig_bis))
          and a.gueltig_bis > trunc(sysdate)
		      and a.art_nr=b.art_nr
		      and a.var=b.var
		      and a.gebi_nr=b.gebi_nr
		      group by a.best_schema_xd_id, a.art_nr, a.var, a.gebi_nr , a.gueltig_ab, a.gueltig_bis
		      having count(a.art_nr) > 1
		      order by a.art_nr    
    """

  val overlappingValidityCheck4Puar = """
    select a.best_schema_xd_id, a.art_nr, a.var, a.gebi_nr, a.gueltig_ab, a.gueltig_bis 
    from zb_best_schema_artikel_xd a, zb_best_schema_artikel_xd b, zb_best_schema_xd c, zb_best_schema_grp_xd d
    where a.art_nr=b.art_nr
    and (a.gueltig_ab < b.gueltig_ab and a.gueltig_bis > b.gueltig_bis
    OR (a.gueltig_ab between b.gueltig_ab and b.gueltig_bis
          OR a.gueltig_bis between b.gueltig_ab and b.gueltig_bis))
          and a.gueltig_bis > trunc(sysdate)
          and a.art_nr=b.art_nr
          and a.var=b.var
          and a.gebi_nr=b.gebi_nr
          and b.best_schema_xd_id = c.best_schema_xd_id
          and c.best_schema_grp_xd_id  = d.best_schema_grp_xd_id
          and d.eksg_xd_id = ?
          group by a.best_schema_xd_id, a.art_nr, a.var, a.gebi_nr , a.gueltig_ab, a.gueltig_bis
          having count(a.art_nr) > 1
          order by a.art_nr
"""

}//end of class