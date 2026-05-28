package net.metrosystems.ufm.orderschema.osstoregroupmaintenance.entity

import java.sql.Connection
import java.sql.ResultSet
import java.sql.SQLException
import java.sql.Types

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.orderschema.entity.OSGroupDefEntity
import net.metrosystems.ufm.orderschema.entity.OSStoreEntity
import net.metrosystems.ufm.ordermaintenance.entity.OMUtilGlue
import java.util.Date
import net.metrosystems.base.util.DateUtil
import java.sql.PreparedStatement

@serializable
class OSMaintenanceGroupGlue(userID: String) extends DBGlue[OSGroupDefEntity] {

  log.debug("call OSGroupGlue")

  def defaultMapping = (rs: ResultSet) => new OSGroupDefEntity( None
                                                              , Option(rs.getInt("bkz_grp_xd_id"))
                                                              , rs.getString("bkz_grp_bez")
                                                              , rs.getString("bkz_grp_kommentar") 
                                                              , _groupType = rs.getString("BKZ_GRP_TYP") match {
																    case null | "" =>  ""
																    case RootAppConstants.STATUS_ILAND => RootAppConstants.ISLAND_TYP_UI
																    case _ => ""
																  }
                                                              )
  
  def load(id: Int) = loadAll.head
  def loadAll = loadGroups
  def save() = {}
  def update(entity: OSGroupDefEntity) = {}
  def save(entity: OSGroupDefEntity) = {} 

  lazy val stMDMap = RootApp.proxyMD.getStoreInfoMap().values.map { st => (st.stNr, st.stHierLfd) } toMap
 

  /**
   * To Delete/Update/Delete the given list of Groups including GroupStores based on the given state change type
   */
  def doSync(liGroup: ListBuffer[OSGroupDefEntity]): Boolean = {
    
    log.debug("OSMaintenanceGroupGlue - doSync")
    
    val allToBeAdded = liGroup filter(_.changeType == StateChangeType.ADD )
    val allToBeUpdate = liGroup filter(_.changeType == StateChangeType.UPDATE )
    val allToBeDeleted = liGroup filter(_.changeType == StateChangeType.DELETE )
    val allNone = liGroup filter(_.changeType == StateChangeType.NONE )
    
    var isSuccess = false
    
    val con = RootApp.datasource.getConnection()
    try {
   	    var bInsertStoreGroup = true
      
	    /* check if additional Store is added */  
		for (eleStores <- liGroup) (
		    if (eleStores.isChaildAdded() && eleStores._groupID != None){
		    	insertOSMGStoreDef(eleStores, con)
		    	bInsertStoreGroup = false
		    }
		)

		/* check if Store has been deleted */
	    for (eleStores <- liGroup) (
	    	if (eleStores.isChaildDeleted() && eleStores._groupID != None){
	   	      deleteOSMGroupStoreDefID(eleStores, con)
	   	    }
	    )

	    /* add new Group Information 
	     * in case of first created Master, Master ID will be selected 
	     */

	    for( gde <- allToBeAdded){
	      
	      /* 1. avoid creating sequence Numbers 
	       * 2. setting Master Entry */
	      if (bInsertStoreGroup) {
	        insertOSMGroup(gde, con)
	        bInsertStoreGroup = false
	      }
	      
	      /* add all Child Information */
	      if(gde.isChaildAdded()) { 
	        insertOSMGStoreDef( gde , con) 
	      }      
	      
	      isSuccess = true
	    }
    
		/* update Group Information */
	    for( gde <- allToBeUpdate){
	      updateMaintGroup(gde, con)
	      if(gde.isChaildAdded()) { insertOSMGStoreDef( gde , con) }   
	      isSuccess = true
	    }
    
	    for( gde <- allToBeDeleted){
	      deleteOSMGroupID(gde.groupID.get, con)
	      isSuccess = true
	    } 
    
	   // if(!con.getAutoCommit()) con.commit()
	    isSuccess = true
    } catch {
      case e: Exception => {
        isSuccess = false
        log.error("Data sync operation of OSMGroup is failed:" ,e)
       // con.rollback()
        throw e
      }
    } finally {
      //do finally operations
      if (con != null) con.close()
    } //end of try

    isSuccess
    
    }  
  
  /**
   * **************************************************************
   * To load all the Groups without related GroupStores
   */
  def loadGroups(): List[OSGroupDefEntity] = {
    
    val con = RootApp.datasource.getConnection()
    var liResult: List[OSGroupDefEntity] = Nil
    try {

      val stmnt = con.prepareStatement("select BKZ_GRP_XD_ID,BKZ_GRP_BEZ,BKZ_GRP_KOMMENTAR, BKZ_GRP_TYP from zb_bkz_grp_xd")
      val rs = stmnt.executeQuery()
      while (rs.next()) {

        liResult ::= defaultMapping(rs)

      } //end of while

      if (rs != null) rs.close()
     // if(!con.getAutoCommit()) con.commit()
      
    } catch {
      case sqlE: SQLException => {
        log.error("LoadGroups is failed:" ,sqlE)
       // con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("LoadGroups is failed:" ,e)
       // con.rollback()
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try

    liResult
  } //end of loadGroups   
  
  
  /**
   * **************************************************************
   * To load all the Groups related to given project, order date and order type.
   */
  def loadGroups(projId:Int, ordDate:Date, ordType:String): List[OSGroupDefEntity] = {
    
    val con = RootApp.datasource.getConnection()
    var liResult: List[OSGroupDefEntity] = Nil
    try {
      val stmnt = con.prepareStatement(sbStGrpsForProjectsAndType)
      
      stmnt.setInt(1, projId)
      stmnt.setDate(2, DateUtil.toSqlDate(ordDate))
      stmnt.setString(3, ordType)
      
      log.info("projId, ordDate, ordType:[ " + projId + ", " + ordDate + "," + ordType + " ]" + " Qry:" +  sbStGrpsForProjectsAndType)
      
      val rs = stmnt.executeQuery()
      while (rs.next()) {
        liResult ::= defaultMapping(rs)
      } //end of while

      if (rs != null) rs.close()
      //if(!con.getAutoCommit()) con.commit()
      
    } catch {
      case sqlE: SQLException => {
        log.error("LoadGroups is failed:" ,sqlE)
        //con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("LoadGroups is failed:" ,e)
       // con.rollback()
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try

    liResult
  } //end of loadGroups
    
  var sbStGrpsForProjectsAndType = """
    SELECT DISTINCT bkz_grp_xd_id, bkz_grp_bez, bkz_grp_kommentar, bkz_grp_typ
           FROM zb_bkz_grp_xd gr, zb_bestellung zb
          WHERE 1 = 1
            AND gr.bkz_grp_xd_id = zb.status
            AND zb.projekt_xd_id = ?            
            AND zb.bestell_dat   = ?
            AND zb.bestell_typ   = ?            
    """

  /**
   * **************************************************************
   * To load all the Groups without related GroupStores
   */
  def loadPrimaryKeyOfGroup(entity: OSGroupDefEntity, con: Connection): Int = {
    var primaryKeyOfOSMGroup: Int = 0
    try {

      val stmnt = con.prepareStatement("select BKZ_GRP_XD_ID from zb_bkz_grp_xd where upper(BKZ_GRP_BEZ) = ?")
      stmnt.setString(1, entity._groupName.toUpperCase())
      
      if (con == null) log.info(" ** loadPrimaryKeyOfGroup ++ closed")
      
      val rs = stmnt.executeQuery()
      rs.next()
      primaryKeyOfOSMGroup = rs.getInt("bkz_grp_xd_id")
      
    } catch {
      case sqlE: SQLException => {
        log.error("LoadGroups is failed:" ,sqlE)
       // con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("LoadGroups is failed:" ,e)
       // con.rollback()
        throw e
      }
    } finally {
       //if (con != null) con.close()
    } //end of try

    primaryKeyOfOSMGroup
  } //end of loadGroups     
  
  
  /**
   * **************************************************************
   * To get the list of all Groups including Store Details
   */
  def loadAllOSMGroups(): List[OSGroupDefEntity] = {
    var allActStores: List[OSGroupDefEntity] = List()
    try {

      allActStores = this.loadAll

      for (ele <- allActStores) {
        ele.grpStores = loadGrpStores(ele._groupID.get)
      }
    } catch {
      case sqlE: Exception => {
        log.error("Load loadGrpStores failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Load loadGrpStores failed:" ,e)
        throw e
      }
    } //end of try

    /* Check for null */
    if (allActStores == null) allActStores = List()

    allActStores
  } //end of loadAllGroups  

  /**
   * To get the list of Stores based on the given GroupID.
   */
  def loadGrpStores(grpID: Int): ListBuffer[OSStoreEntity] = {
    var grpStores: ListBuffer[OSStoreEntity] = new ListBuffer
    val con = RootApp.datasource.getConnection()
    try {

      val pstmnt1 = con.prepareStatement(sbforGrpIdEntry)
      pstmnt1.setInt(1, grpID)
      val rs1 = pstmnt1.executeQuery()

      while (rs1.next()) {

        var _isSelected = rs1.getString("isSelected")
        val bkz_grp_zuord_xd_id = rs1.getInt("BKZ_GRP_ZUORD_XD_ID")
        val BKZ_GRP_XD_ID = Option(rs1.getInt("BKZ_GRP_XD_ID"))
        val bkz = rs1.getInt("BKZ")
        var BKZ_NAME = rs1.getString("BKZ_NAME")

        /* To set the heir lfd of a store if not exists in DB */
        val dbHierLfd = rs1.getInt("HIER_LFD")
        val HIER_LFD  = dbHierLfd match {
          case x if ( x <= 0 ) => stMDMap.getOrElse(bkz, 0) 
          case _               => dbHierLfd        
        }//end of match.

        var isSelected = false
        if (_isSelected != null && _isSelected.trim().equals("1")) isSelected = true

        grpStores += (OSStoreEntity(isSelected, bkz_grp_zuord_xd_id, BKZ_GRP_XD_ID, Option(bkz), BKZ_NAME, Option(HIER_LFD)))

      } //end of while
      if (rs1 != null) rs1.close()

      /* Commit the transaction */
      //if(!con.getAutoCommit()) con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("Load for a given Group ID [" + grpID + "] is failed:" ,sqlE)
        log.error("  OrderSchema - Load Store Details - Query Exceptions: " + sbforGrpIdEntry)
       // con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("Load for a given Group ID  [" + grpID + "] is failed:" ,e)
        log.error("  OrderSchema - Load Store Details - Exceptions: " + sbforGrpIdEntry)
        //con.rollback()
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try		

    grpStores
  } //en of loadCutOffTimes 

  /* Query to get the cutoff times with SL entry */
  var sbforGrpIdEntry = """
SELECT decode(a.bkz_grp_xd_id, null, '0', '1') isSelected
     , a.bkz_grp_zuord_xd_id 
     , a.bkz_grp_xd_id  
     , b.bkz 
     , b.bname 	BKZ_NAME
     , a.hier_lfd 
  FROM zb_bkz_grp_zuord_xd a,
       zb_rt_bkz2_view b
 WHERE a.hier_lfd (+) = b.hier_lfd
   AND TRUNC(sysdate) BETWEEN gueltig_ab AND gueltig_bis
   and kz_wws not in ( 899, 0)
   and b.bkz != c02k01.C02P02_GET_PAR_N('ZB', 'SIEBEL_STORE',555 )
   and a.bkz_grp_xd_id (+) = ?
"""



  /**
   * INSERT new GROUP Record to DB
   */
  def insertOSMGroup(parent: OSGroupDefEntity, con: Connection): Boolean = {
    var result = false
    var insertQuery: String = ""
    try {
      insertQuery = getOSMGroupInsertQuery(parent).toString()
      val pstmt = con.prepareStatement(insertQuery)
      insertQuery

      pstmt.execute()
      
     
      /* New created Groups don t have a GROUP_ID 
       * if childs maintained we have to get the ID
       */
      if (parent._groupID==None) {
        parent._groupID = Option(loadPrimaryKeyOfGroup(parent ,con))
      }

      
            // LOG change in ZB_T_MELDUNGEN
      val log_message = "OSMGroup " + parent._groupName + " has been added by User: " + userID
//      insertZB_T_Meldungen( con, "OSMG_ADD", log_message )
      
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Save Group is failed: Query:" + insertQuery ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Save Group is failed: Query:" + insertQuery ,e)
        throw e
      }
    } finally {
      log.error("Save Group:" + parent._groupID + " status:" + result)
    } //end of try

    result
  } //end of insertMaintGroup --saveCuttOffTimes    
  
  

  /* Query to add/insert the new PUAR */
  def getOSMGroupInsertQuery(parent: OSGroupDefEntity): StringBuffer = {

    /* Note: The puar number must be exists in RT_C_EKSG table */

    var sbInsertGroupQuery: StringBuffer = new StringBuffer("INSERT INTO ZB_BKZ_GRP_XD (BKZ_GRP_XD_ID, BKZ_GRP_BEZ, BKZ_GRP_KOMMENTAR, BKZ_GRP_TYP, ERST_PERS_NR, ERST_DAT, AEND_PERS_NR, LETZ_AEND_DAT) values (")
      .append("haw_seq01.nextval, ")
      .append("'").append(parent._groupName.toString().toUpperCase()).append("' , ")
      .append("'").append(parent._comment.toUpperCase()).append("' , ")
      .append("'").append(parent.getDBGroupType).append("' , ")
      .append("'").append(userID).append("' , ")
      .append(" sysdate ").append(", ")
      .append("'").append(userID).append("' , ")
      .append(" sysdate ").append(" ) ")

    sbInsertGroupQuery
  } //end of getGROUPInsertQuery   

  
//  /**
//   * INSERT new Group Store Record to DB
//   */
//  def insertMaintGroupStores(parent: OSStoreEntity, con: Connection): Boolean = {
//    var result = false
//    var insertQuery: String = ""
//    try {
//      insertQuery = getGroupStoreInsertQuery(parent).toString()
//      val pstmt = con.prepareStatement(insertQuery)
//      insertQuery
//
//      pstmt.execute()
//      
//      // LOG change in ZB_T_MELDUNGEN
//      val log_message = "OSMGroupStore " + parent.bkz + " has been added by User: " + userID
////      insertZB_T_Meldungen( con, "OSMG_STORE", log_message)
//      
//      result = true
//    } catch {
//      case sqlE: SQLException => {
//        log.error("Save Group is failed: Query:" + insertQuery ,sqlE)
//        throw sqlE
//      }
//      case e: Throwable => {
//        log.error("Save Group is failed: Query:" + insertQuery ,e)
//        throw e
//      }
//    } finally {
//      log.error("Save Group:" + parent.bkz_assign_id + " status:" + result)
//    } //end of try
//
//    result
//  } //end of insertMaintGroupStores     
  
  
//  def getGroupStoreInsertQuery(parent: OSStoreEntity): StringBuffer = {
//
//    var sbInsertGroupStoreQuery: StringBuffer = new StringBuffer("INSERT INTO ZB_BKZ_GRP_ZUORD_XD (BKZ_GRP_ZUORD_XD_ID, BKZ_GRP_XD_ID, HIER_LFD, ERST_PERS_NR, ERST_DAT, AEND_PERS_NR, LETZ_AEND_DAT) values (")
//      .append("hax_seq01.nextval, ")
//      .append(parent.bkz_group_id.get).append(", ")
//      .append(parent.hier_lfd).append(", ")
//      .append("'").append(userID).append("' , ")
//      .append(" sysdate ").append(", ")
//      .append("'").append(userID).append("' , ")
//      .append(" sysdate ").append(" ) ")
//      
//    sbInsertGroupStoreQuery
//  } //end of getGROUPInsertQuery   
//  
  
  /**
   * To update the given PUAR to DB
   */
  def updateMaintGroup(entity: OSGroupDefEntity, con: Connection): Boolean = {
    var result = false
    
    val sdf = RootApp.dateFormat
    try {
      val pstmt = con.prepareStatement(sbOSMGroupUpdateQuery)

      pstmt.setString(1, entity._groupName.toString().toUpperCase()) // MaintGroupName
      pstmt.setString(2, entity._comment.toUpperCase()) // MaintGroupComment
      pstmt.setString(3, entity.getDBGroupType) // MaintGroupComment
      pstmt.setString(4, userID) // aend_pers_nr 
      pstmt.setInt(5, entity._groupID.get) // PKY

      pstmt.executeUpdate()
      
      // LOG change in ZB_T_MELDUNGEN
      val log_message = "OSMGroupID " + entity._groupID.get + " OSMGroup Name " + entity._groupName.toString().toUpperCase() + " changed by User " + userID
//      insertZB_T_Meldungen( con, "OSMG_UPD", log_message)
      

      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Update OSMaintGroup is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Update OSMaintGroup is failed:" ,e)
        throw e
      }
    } finally {
      log.info("Update OSMaintGroupID:" + entity._groupID.get + " status:" + result)
    } //end of try

    result
  } //updateMaintGroup

  /* Query to update the cutoff times */
  var sbOSMGroupUpdateQuery = """ 
UPDATE ZB_BKZ_GRP_XD SET 
BKZ_GRP_BEZ = ?
 , BKZ_GRP_KOMMENTAR = ?
 , BKZ_GRP_TYP = ?
 , AEND_PERS_NR = ?
 , LETZ_AEND_DAT = sysdate
WHERE BKZ_GRP_XD_ID = ?
"""
    
  /**
   * **************************************************************
   * To delete the given GroupID in DB
   * @return true if operation is success, false otherwise
   */
  def deleteOSMGroupID(BKZ_GRP_XD_ID: Int, con: Connection): Boolean = {
    var result = false
    //val con = RootApp.datasource.getConnection()
    log.info(" Delete request for PUAR ID:" + BKZ_GRP_XD_ID)
    try {
      val pstmt = con.prepareStatement("delete ZB_BKZ_GRP_XD where BKZ_GRP_XD_ID = ? ")

      pstmt.setInt(1, BKZ_GRP_XD_ID)
      result = pstmt.execute()
      
//      insertZB_T_Meldungen(con, "OSMG_DEL", "Record deleted for OSMGroupID : " + BKZ_GRP_XD_ID)

      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Delete Maintenance Group ID is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Delete Maintenance Group ID is failed:" ,e)
        throw e
      }
    } finally {
      log.info("Delete BKZ_GRP_XD_ID:" + BKZ_GRP_XD_ID + " status:" + result)
    } //end of try

    result
  } //end of deletePurchaseArea  

  /**
   * **************************************************************
   * To delete the given GroupID in DB
   * @return true if operation is success, false otherwise
   */
//  def deleteOSMGroupStoreDefID(liGroupStoreDefID: ListBuffer[Int], con: Connection): Boolean = {
  def deleteOSMGroupStoreDefID(parent: OSGroupDefEntity, con: Connection): Boolean = {
    var result = false
    val childs = parent.grpStores
	val allToDeleteStore = childs filter(_.changeType == StateChangeType.DELETE )
    val liGroupStoreDefID = allToDeleteStore.map(_.bkz_assign_id).mkString(",")
    try {
      var childID = 0
      var delStmt = "DELETE FROM zb_bkz_grp_zuord_xd WHERE BKZ_GRP_ZUORD_XD_ID IN("+liGroupStoreDefID+")"
      val pstmt = con.prepareStatement(delStmt)
      
//      for (chaildId <- liGroupStoreDefID) {
        /* Note: -1 is used to identify the parent deleted status */
//          pstmt.setString(1, liGroupStoreDefID)
          result = pstmt.execute()
  		  val logMessage = "User:"+userID+" Group Id:" + parent._groupID.get + " Deleted Stores(BKZ) :" + allToDeleteStore.map(_.bkz.get).mkString(",")
		  UFMUtils.log2db(RootAppConstants.STORE_GROUP, logMessage, RootAppConstants.DB_LEVEL_INF, null)

//          if (chaildId.bkz_assign_id > 0) 
//          	insertZB_T_Meldungen(con, "OSMG_STORE_DEL", "Record deleted for OSMGroupStoreID with bkz_group_id " + chaildId.bkz_group_id.get + " and hier_lfd " + chaildId.hier_lfd.get + "by User: " + userID)         
//      } //end of for.

      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Delete OSMGroupStoreDef is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Delete OSMGroupStoreDef is failed:" ,e)
        throw e
      }
    } finally {
//      log.debug("Delete OSMGroupStoreDef" + liGroupStoreDefID + " Status:" + result)
    } //end of try

    result
  } //end of deleteGroupStoreDefID  

  /**
   * To save the cutoff times for a given PuarchaseAreaEntity
   */
  def insertOSMGStoreDef(parent: OSGroupDefEntity, con: Connection): Boolean = {
    var result = false
    try {
      var parentID = parent._groupID.get
      /* Get ID from DB, parent is saved before the chaild is inserted.*/
      val chailds = parent.grpStores
      (chailds == null || chailds.size <= 0) match {
        case true => result = true
        case false => {
          val pstmt = con.prepareStatement(sbSaveOSMGStoreDef)
          for (chaild <- chailds) {
            if (chaild.getChangeType == StateChangeType.ADD) {
              pstmt.setInt(1, parentID)
              chaild.bkz match {
                case (i: Option[Int]) => pstmt.setInt(2, i.get)
                case _ => pstmt.setNull(2, Types.NULL)
              }
              pstmt.setInt(3, parentID)
              chaild.bkz match {
                case (i: Option[Int]) => pstmt.setInt(4, i.get)
                case _ => pstmt.setNull(4, Types.NULL)
              }
              log.debug("Statement: " + sbSaveOSMGStoreDef)
              pstmt.addBatch()
            } //end of add change type check.
          } //end of for.			
          pstmt.executeBatch()
          val logMessage = "User:" + userID + " Group Id:" + parentID + " Added Stores(BKZ) :" + chailds.map(_.bkz.get).mkString(",")
          UFMUtils.log2db(RootAppConstants.STORE_GROUP, logMessage, RootAppConstants.DB_LEVEL_INF, null)
          result = true
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("Save OSMGStoreDef is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Save OSMGStoreDef is failed:" ,e)
        throw e
      }
    } finally {
      log.info("Save OSMGStoreDef for OSMGroup:" + parent._groupID.get + " status:" + result)
    } //end of try

    result
  }//end of insertOSMGStoreDef

  def getIslandStores():ListBuffer[Int] = {
    log.debug("getIslandStores - OSMaintStoreGroup")
    val con = RootApp.datasource.getConnection()
    try {
   	  new OMUtilGlue().getIslandStores(con).map(_._2)   
    } catch {
      case e: Exception => {
        log.error("Data sync operation of OSMGroup is failed:" ,e)
        //con.rollback()
        throw e
      }
    } finally {
      //do finally operations
      if (con != null) con.close()
    } //end of try
  }

   def getDisabledSts(stgOpt: Option[Int]):ListBuffer[Int] = {
    log.debug("getDisableSts - OSMaintStoreGroup")
    val con = RootApp.datasource.getConnection()
    try {
   	  new OMUtilGlue().getDisabledSts(stgOpt, con)   
    
    } catch {
      case e: Exception => {
        log.error("getDisableSts is failed:" ,e)
       // con.rollback()
        throw e
      }
    } finally {
      //do finally operations
      if (con != null) con.close()
    } //end of try
  }

  /** Check if any Orders for article - store combination for Add and Delete Supplier/ Stock orders */
  def stGrpRecordsExists(stGrpId: Option[Int]): Boolean = {
    var result = false
    if (stGrpId.isEmpty) true
    else {
      val con = RootApp.datasource.getConnection()
      var ordCount = 0
      var pStmt: PreparedStatement = null
      var rs: ResultSet = null
      try {
        log.debug("canDelStGrpQry" + canDelStGrpCurrentDtQry)
        pStmt = con.prepareStatement(canDelStGrpCurrentDtQry)
        pStmt.setInt(1, stGrpId.get)
        rs = pStmt.executeQuery()
        while (rs.next()) {
          ordCount = rs.getInt("noOfRec")
        } //end of while
        result =  (ordCount > 0)
        result match {
          case true => /* Do Nothing */
          case false => {
            log.debug("canDelStGrpHistoryQry" + canDelStGrpHistoryQry)
            pStmt = con.prepareStatement(canDelStGrpHistoryQry)
	        pStmt.setInt(1, stGrpId.get)
	        rs = pStmt.executeQuery()
	        while (rs.next()) {
	          ordCount = rs.getInt("noOfRec")
	        } //end of while
            result =  (ordCount > 0)
          }
        }
      } catch {
        case sqlE: SQLException => {
          log.error("canDelStoreGrop()  failed:" ,sqlE)
          throw sqlE
        }
        case e: Exception => {
          log.error("canDelStoreGrop()  failed:" ,e)
          throw e
        }
      } finally {
        if (pStmt != null) pStmt.close()
        if (rs != null) rs.close()
        if (con != null) con.close()
      } //end of finally
      log.info("canDelStoreGrop() for store group id:" + stGrpId + " result:" + result)
      result
    }
  }//end of isStoreGropExistsInBBXD
   
     var canDelStGrpCurrentDtQry = """       
       SELECT count(*) noOfRec
           FROM zb_bkz_grp_xd gr, zb_bestellung zb
          WHERE 1 = 1
            AND gr.bkz_grp_xd_id = zb.status
            AND bestell_typ = 'BBSU'
            AND bestell_dat = sysdate
            and projekt_xd_id  = ?       
       """
       
     var canDelStGrpHistoryQry = """       
       SELECT count(*) noOfRec
           FROM zb_bkz_grp_xd gr 
                ,zb_bestellung ord
                ,zb_bkz_verteilung zbv
                ,zb_bestellung dist                
          WHERE 1 = 1
            and ord.bestell_typ='BBSU'
            and ord.tid= zbv.tid_lief 
            
            and dist.bestell_typ='BBST'
            and dist.tid       = zbv.tid
            and zbv.akt_menge_1  > 0
            AND to_char(gr.bkz_grp_xd_id) = ord.status
            and gr.bkz_grp_xd_id = ?       
       """
     
     var test  = """
       select count(*) from  zb_bestellung 
where 1=1 
and bestell_dat = trunc(sysdate) 
and bestell_typ='BBSU'
and status = ?
     """

var sbSaveOSMGStoreDef = """  
INSERT INTO ZB_BKZ_GRP_ZUORD_XD           
  select HAX_SEQ01.nextval
  , ? 
  , ( SELECT hier_lfd FROM zb_rt_bkz2_view WHERE trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis AND NVL(kz_schliessung, 0) = 0 AND NVL(kz_bkz_art, 0) = 0 AND bkz = ? )  
  , 'UFMADMIN', sysdate, 'UFMADMIN', sysdate
  FROM dual 
 where not exists (select 1
                     from zb_bkz_grp_zuord_xd
                    where bkz_grp_xd_id = ?
                      and hier_lfd = ( SELECT hier_lfd FROM zb_rt_bkz2_view WHERE trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis AND NVL(kz_schliessung, 0) = 0 AND NVL(kz_bkz_art, 0) = 0 AND bkz = ? )
                  ) 
""".replaceAll("UFMADMIN", userID)    
  


  log.debug("leave OSGroupGlue")
}