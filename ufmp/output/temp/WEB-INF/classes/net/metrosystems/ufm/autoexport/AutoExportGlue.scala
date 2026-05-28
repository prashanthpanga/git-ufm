package net.metrosystems.ufm.autoexport

import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.util.Date
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import java.sql.CallableStatement
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.supplierassignment.entity.SAExportEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignSelectedEntity

@serializable
class AutoExportGlue extends DBGlue[AutoExportEntity] {

  def defaultMapping = (rs: ResultSet) => null

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: AutoExportEntity) = {}
  def update(entity: AutoExportEntity) = {}
  def loadAll = _load("", Nil)

  /*
  Auto Export of bbxd is called
  */
  def getAutoExportDetails(): ListBuffer[AutoExportEntity] = {
    val con = RootApp.datasource.getConnection()
    var autoExportEntityList = new ListBuffer[AutoExportEntity]
    var autoExportEntity: AutoExportEntity = null
    var pStmt: PreparedStatement = null
    var proMap = new HashMap[(Long, Date, Date, Int), AutoExportEntity]()
    try {
      pStmt = con.prepareStatement(autoExportQuery)
      val rs = pStmt.executeQuery()
      while (rs.next()) {
        val proId = rs.getLong("proId")
        val ordDate = rs.getDate("ordDate")
        val delDay1 = rs.getDate("delDate1")
        val delDay2 = rs.getDate("delDate2")
        val AUTOEXP_PORT1_STATUS = rs.getInt("AUTOEXP_PORT1_STATUS")
        val AUTOEXP_PORT2_STATUS = rs.getInt("AUTOEXP_PORT2_STATUS")
        val port1 = if (rs.getString("port1") != null) rs.getString("port1") else rs.getString("puarport1")
        val port2 = if (rs.getString("port2") != null) rs.getString("port2") else rs.getString("puarport2")

        if (rs.getDate("delDate1") != null && !proMap.contains((proId, ordDate, delDay1, 1))) {
          autoExportEntity = new AutoExportEntity(true, rs.getString("proId"), rs.getString("proName"), 1,
            rs.getInt("puar"), rs.getInt("slHierNo"), RootApp.vl, rs.getDate("ordDate"), rs.getDate("delDate1"),
            null, "BBXD", "NOTIFY_MODE", "SUPPLIER_ASSIGNMENT_VIEW", false, false, null, AUTOEXP_PORT1_STATUS, port1, rs.getBoolean("isAutoExport"), rs.getInt("proType"))
          autoExportEntity.isSplitAllowed = rs.getBoolean("isSplitAllowed")
          autoExportEntity.pushThrough = rs.getBoolean("PushThrough")
          //autoExportEntityList.+=(autoExportEntity)
          proMap.+=((proId, ordDate, delDay1, 1) -> autoExportEntity) //doubt
        }
        if (rs.getDate("delDate2") != null && !proMap.contains((proId, ordDate, delDay2, 2))) {
          autoExportEntity = new AutoExportEntity(true, rs.getString("proId"), rs.getString("proName"), 2,
            rs.getInt("puar"), rs.getInt("slHierNo"), RootApp.vl, rs.getDate("ordDate"),
            rs.getDate("delDate2"), null, "BBXD", "NOTIFY_MODE", "SUPPLIER_ASSIGNMENT_VIEW", false, false, null, AUTOEXP_PORT2_STATUS, port2, rs.getBoolean("isAutoExport"), rs.getInt("proType"))
          autoExportEntity.isSplitAllowed = rs.getBoolean("isSplitAllowed")
          autoExportEntity.pushThrough = rs.getBoolean("PushThrough")
          //autoExportEntityList.+=(autoExportEntity)
          proMap.+=((proId, ordDate, delDay2, 2) -> autoExportEntity)
        }
      }
      autoExportEntityList.++=(proMap.values)
      //getAutoExportDetails4DelDayDc(autoExportEntityList, con) //get delivery date of DC
      //getAutoExportDetails4storeGroupID(autoExportEntityList, con) //get store group
    } catch {
      case e: Exception => log.error("Error at getAutoExportDetails() ", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()

    }
    autoExportEntityList
  }

  //dsd orders to export

  def getDsdOrders4Exp(): ListBuffer[( Date, Int, Int, Int, Int, String)] = {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var dsdOrders = new ListBuffer[( Date, Int, Int, Int, Int, String)]()
    try {
      pStmt = con.prepareStatement(dsdExportQuery)
      var cot: String = ""
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val cot1 = if (rs.getString("COT1") != null) rs.getString("COT1") else rs.getString("PCOT1")
        val cot2 = if (rs.getString("COT2") != null) rs.getString("COT2") else rs.getString("PCOT2")
        if (rs.getInt("CUTOFF") == 1) cot = cot1 else cot = cot2
        dsdOrders.+=((rs.getDate("DELDAY"), rs.getInt("SID"), rs.getInt("PRO_ID"), rs.getInt("CUTOFF"), rs.getInt("EKSG"), cot))
      }
    } catch {
      case e: Exception => log.error("Error at getDsdOrders4Exp ", e)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      if (con != null) con.close
    }
    dsdOrders
  }

  //
  def getAutoExpEntites4Project(autoExpEntity: AutoExportEntity): ListBuffer[AutoExportEntity] = {
    val con = RootApp.datasource.getConnection()
    var entityList = ListBuffer[AutoExportEntity]()
    try {
      //getDelDayDc4BBXDPro(autoExpEntity)
      entityList = if (autoExpEntity.isBBXD) getStrGrpEntites4AutoExp(autoExpEntity, con) else ListBuffer(autoExpEntity)
    } catch {
      case e: Exception => log.error("Error at getAutoExpEntites4Project ", e)
    } finally {
      if (con != null) con.close
    }
    entityList
  }

  /* To get the exported status for that order date and delivery date and project 
  	 * Based on the status, export button is either enabled or disabled.
  	 */
  def chkSTASProEligible4EXP(orderDay: java.util.Date, delDaySID: Date, cutoffTime: Int, projId: Int): Boolean = {
    val con = RootApp.datasource.getConnection()
    val pstmt = con.prepareStatement(checkSTASProEligible4ExpQuery)

    var proCanExport: Boolean = false
    try {
      pstmt.setDate(1, DateUtil.toSqlDate(orderDay))
      pstmt.setDate(2, DateUtil.toSqlDate(delDaySID))
      pstmt.setString(3, "STAS")
      pstmt.setInt(4, cutoffTime)
      //IM20718794 added validity check for project and project article
      //pstmt.setDate(5, DateUtil.toSqlDate(orderDay))
      //pstmt.setDate(6, DateUtil.toSqlDate(orderDay))
      pstmt.setInt(5, projId)
      /* Execute the Query */
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        val cnt = rs.getInt("cnt")
        if (cnt > 0) proCanExport = true
      } //end of while

    } catch {
      case e: Exception =>
        log.error("Error occured during export status check: ", e)
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    proCanExport
  } // end of chkExpStatus
  
    
  def UpdateAutoExpDSDStatus(proID:Int,delDay: java.util.Date,str:Int, cutOff:Int):Int={
    var con: Connection = null
    var pstmt: PreparedStatement =null
    var updated:Int =0
    try {
       con = RootApp.datasource.getConnection()
       pstmt= con.prepareStatement(updateAutoExpoDSDStatus) 
       pstmt.setInt(1,proID)
       pstmt.setInt(2,str)
       pstmt.setInt(3,cutOff)
       pstmt.setDate(4,DateUtil.toSqlDate(delDay))
       updated= pstmt.executeUpdate()
       
    } catch {
      case sqlE: SQLException => {
        log.error("UpdateAutoExpDSDStatus() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("UpdateAutoExpDSDStatus() operation is failed ")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    updated
   }
  
  /*
  getting information of DelDayDc for automatic export  
*/
  def setDelDayDc4BBXDPro(autoExpEntity: AutoExportEntity) {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(autoDelDayDcQry)
      pStmt.setDate(1, DateUtil.toSqlDate((autoExpEntity.ordDate)))
      pStmt.setDate(2, DateUtil.toSqlDate((autoExpEntity.ordDate)))
      pStmt.setString(3, autoExpEntity.proId)
      pStmt.setDate(4, DateUtil.toSqlDate((autoExpEntity.delDate)))
      val rs = pStmt.executeQuery()
      while (rs.next()) {
        autoExpEntity.corrDcDelDay = rs.getDate("DEL_DAY_DC")
      }
    } catch {
      case e: Exception => log.error("Error at setDelDayDc4BBXDPro ", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close
    }
  }

  /*
  getting Store ids of the dsd assortment for automatic export  
*/
  def getStrlfdForDsdAssort(autoExpEntity: AutoExportEntity): ListBuffer[(Int, Int, String, Int, Int)] = {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var strIdList = ListBuffer[(Int, Int, String, Int, Int)]()
    try {
      pStmt = con.prepareStatement(StrLfdsforDsdAssort)

      pStmt.setString(1, autoExpEntity.proId)
      pStmt.setDate(2, DateUtil.toSqlDate((autoExpEntity.delDate)))
      val rs = pStmt.executeQuery()
      while (rs.next()) {
        strIdList.+=((rs.getInt("bkz"), rs.getInt("hier_lfd"), rs.getString("st_name"), rs.getInt("lief_nr"), rs.getInt("bestell_nr")))
      }
    } catch {
      case e: Exception => log.error("Error at setDelDayDc4BBXDPro ", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close
    }
    strIdList
  }

  def getStrlfdForDsdAssortForSQ(proId: String, delDate: Date, strNum: Int, cutOff:Int): ListBuffer[(Int, Int, String, Int, Long)] = {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var strIdList = ListBuffer[(Int, Int, String, Int, Long)]()
    try {
      pStmt = con.prepareStatement(StrLfdsforDsdAssortForSQ)
      pStmt.setString(1, proId)
      pStmt.setDate(2, DateUtil.toSqlDate((delDate)))
      pStmt.setInt(3, strNum)
      pStmt.setInt(4, cutOff)
      val rs = pStmt.executeQuery()
      while (rs.next()) {
        strIdList.+=((rs.getInt("bkz"), rs.getInt("hier_lfd"), rs.getString("st_name"), rs.getInt("lief_nr"), rs.getLong("bestell_nr")))
      }
    } catch {
      case e: Exception => log.error("Error at setDelDayDc4BBXDPro ", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close
    }
    strIdList
  }

  /* 
 *   getting information of storeGroup for automatic export  
*/
  def getStrGrpEntites4AutoExp(autoExpEntity: AutoExportEntity, con: Connection): ListBuffer[AutoExportEntity] = {
    val autoExportGroupIDList = new ListBuffer[AutoExportEntity]
    var pStmt: PreparedStatement = null
    try {
      if (autoExpEntity.isSplitAllowed) {
        pStmt = con.prepareStatement(storeGroupIDQry)
        pStmt.setString(1, autoExpEntity.proId)
        pStmt.setDate(2, DateUtil.toSqlDate((autoExpEntity.ordDate)))
        pStmt.setDate(3, DateUtil.toSqlDate((autoExpEntity.delDate)))
        pStmt.setInt(4, autoExpEntity.cutOff)

        val rs = pStmt.executeQuery()
        while (rs.next()) {
          autoExpEntity.storeGroupID = rs.getString("storeGrpId")
          autoExportGroupIDList.+=(new AutoExportEntity(autoExpEntity.isSA, autoExpEntity.proId, autoExpEntity.proName, autoExpEntity.cutOff,

            autoExpEntity.puar, autoExpEntity.slHierNo, autoExpEntity.slNo, autoExpEntity.ordDate, autoExpEntity.delDate,

            autoExpEntity.corrDcDelDay, autoExpEntity.ordType, autoExpEntity.mode, autoExpEntity.view, autoExpEntity.articlesWithQuantitiesEnabled, autoExpEntity.storesWithQuantitiesEnabled, autoExpEntity.storeGroupID, autoExpEntity.AutoExport_flagStatus, autoExpEntity.cot, autoExpEntity.isAutoExport, autoExpEntity.proType))

        }
      } else autoExportGroupIDList.+=(autoExpEntity)

    } catch {
      case e: Exception => log.error("Error at getStrGrpEntites4AutoExp", e)
    } finally {
      if (pStmt != null) pStmt.close()
    }
    return autoExportGroupIDList
  } /* 
 *  getting information of getStatus for automatic export  
*/
  def getOrdStatusOfPro4Export(autoExpEntity: AutoExportEntity): (Boolean, Boolean) = {
    val con = RootApp.datasource.getConnection()
    var isNewSuppOrdExist = false
    var isNewStocDistExist = false
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(getStatusQry(autoExpEntity))
      pStmt.setDate(1, DateUtil.toSqlDate((autoExpEntity.ordDate)))
      pStmt.setDate(2, DateUtil.toSqlDate((autoExpEntity.delDate)))
      pStmt.setInt(3, autoExpEntity.cutOff)
      pStmt.setString(4, autoExpEntity.proId)
      if (autoExpEntity.storeGroupID != null) pStmt.setString(5, autoExpEntity.storeGroupID)
      val rs = pStmt.executeQuery()
      if (rs.next()) {
        if (rs.getInt(1) > 0) isNewSuppOrdExist = true
      }
      if (!isNewSuppOrdExist) isNewStocDistExist = getPreOrderStatus(autoExpEntity, con)
    } catch {
      case e: Exception => log.error("Error at getAutoExportDetails4Status ", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
    (isNewSuppOrdExist, isNewStocDistExist)
  }
 
     /*To get IntraDayEntities*/
  def getIntrDayEntities(filterEty:StockAssignSelectedEntity):ListBuffer[SAExportEntity]={
      var con:Connection = null
      var pstmt: PreparedStatement = null
      var rs: ResultSet = null
      var saExportlist = new ListBuffer[SAExportEntity]()
     try {
       con=RootApp.datasource.getConnection()
      log.debug(intraDeldayQuery+"Query for IntraDay Entities")
      pstmt = con.prepareStatement(intraDeldayQuery)  
      pstmt.setInt(1, filterEty.puar)
      pstmt.setDate(2, DateUtil.toSqlDate(filterEty.orderDay))
      pstmt.setDate(3, DateUtil.toSqlDate(filterEty.deliveryDaySID))
      pstmt.setInt(4,filterEty.projektID)
      rs = pstmt.executeQuery()
      while (rs.next()) {
       saExportlist+=(new SAExportEntity(rs.getString("ord_typ"),
           rs.getString("dist_typ"),
           rs.getInt("art_nr"),
           rs.getInt("var"),
           rs.getInt("gebi_nr"),
           rs.getInt("lager_lief_nr")
           ,0,rs.getString("status_export_store"),
           rs.getString("status_export_mdls"),
           rs.getInt("suppNo"),
           rs.getFloat("soll_menge"),
           rs.getFloat("akt_menge"),
           rs.getInt("PROJEKTARTIKEL_XD_ID")
           ,rs.getInt("suppNo"),
           rs.getLong("tid"),
           rs.getLong("tid_lief"),
           rs.getInt("projekt_xd_id"),
          if( rs.getInt("IBC_KZ")==1)true else false,
           rs.getDate("bestell_dat"),
           rs.getDate("liefer_dat")
           ))  
      }   
    } catch {
      case sqlE: SQLException => {
        log.error("getIntrDayEntities failed due to ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getIntrDayEntities failed")
        throw e
      }
    } finally {
      log.debug("getIntrDayEntities finally block")
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    saExportlist
  }
  
  // get intraday entities for SA BBXD
   def getIntrDayEntities4SA(autoExpEntity: AutoExportEntity):ListBuffer[SAExportEntity]={
      var con:Connection = null
     var pstmt: PreparedStatement = null
     var rs: ResultSet = null
    var saExportlist = new ListBuffer[SAExportEntity]()
     try {
       con=RootApp.datasource.getConnection()
      pstmt = con.prepareStatement(intraDeldayQuery4SA)
      log.debug(intraDeldayQuery+"Query for IntraDay Entities")
      pstmt.setInt(1, autoExpEntity.puar)
      pstmt.setDate(2, DateUtil.toSqlDate(autoExpEntity.ordDate))
      pstmt.setDate(3, DateUtil.toSqlDate(autoExpEntity.delDate))
      pstmt.setInt(4,autoExpEntity.proId.toInt)
      rs = pstmt.executeQuery()
      while (rs.next()) {
       saExportlist+=(new SAExportEntity(rs.getString("ord_typ"),
           rs.getString("dist_typ"),
           rs.getInt("art_nr"),
           rs.getInt("var"),
           rs.getInt("gebi_nr"),
           rs.getInt("lager_lief_nr")
           ,0,rs.getString("status_export_store"),
           rs.getString("status_export_mdls"),
           rs.getInt("suppNo"),
           rs.getFloat("soll_menge"),
           rs.getFloat("akt_menge"),
           rs.getInt("PROJEKTARTIKEL_XD_ID")
           ,rs.getInt("suppNo"),
           rs.getLong("tid"),
           rs.getLong("tid_lief"),
           rs.getInt("projekt_xd_id"),//
          if( rs.getInt("IBC_KZ")==1)true else false,
           rs.getDate("bestell_dat"),
           rs.getDate("liefer_dat")
           ))  
      }
     
    } catch {
      case sqlE: SQLException => {
        log.error("getIntrDayEntities4SA failed due to ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getIntrDayEntities4SA failed")
        throw e
      }
    } finally {
      log.debug("getIntrDayEntities4SA finally block")
       if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    saExportlist
  }
  
  
  
   /**
   * deallow_unexp_stk_ibc messages to table
   */
  def deallow_unexp_stk_ibc(orderDay:java.util.Date,delDate:java.util.Date,proArtId:Int,dcNo:Int) = {
    var cStmt: CallableStatement = null
     val con = RootApp.datasource.getConnection()     
     try{
    cStmt = con.prepareCall("{call zb150k01.deallow_unexp_stk_ibc(?,?,?,?)}")
    cStmt.setDate(1, DateUtil.toSqlDate(orderDay))
    cStmt.setDate(2, DateUtil.toSqlDate(delDate))
    cStmt.setInt(3, proArtId)
    cStmt.setInt(4, dcNo)
    cStmt.execute()
     }
    catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (cStmt != null) cStmt.close()
      if (con != null) con.close()
    } //end of finally
  }
     
  /** Operation to Update IBC Details Information in save process  */

  def updateIBC(saArtEnty: ListBuffer[SAExportEntity]): Int = {
    var result = 0
    val con = RootApp.datasource.getConnection()
    val pstmt: PreparedStatement = con.prepareStatement(UpdateProArtQuery)
     log.debug("Query for update quantity to 0:" + UpdateProArtQuery)
    try {
      saArtEnty.foreach(suplEle => {
        pstmt.setString(1, "AutoExport")
        /** where Clause  */
        pstmt.setInt(2,suplEle.projArtId ) 
        pstmt.setLong(3,suplEle.tid) 
        pstmt.setLong(4,suplEle.tid_lief)
        pstmt.addBatch()
      })
      pstmt.executeBatch()
    } catch {
      case sqlE: SQLException => {
        log.error("updateIBC operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateIBC operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of finally
    result
  } //end of updateOrderQty
  def getPreOrderStatus(autoExportEntity: AutoExportEntity, con: Connection): Boolean = {
    log.debug("getPreOrderStatus for assortment:" + autoExportEntity.proName)

    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var newOrdResult = false
    var newExpResult = false
    try {
      pStmt = con.prepareStatement(getPreNewDistStatusQry(autoExportEntity))
      pStmt.setString(1, RootAppConstants.BBST_TYP)
      pStmt.setInt(2, autoExportEntity.proId.toInt)
      pStmt.setDate(3, DateUtil.toSqlDate(autoExportEntity.ordDate))
      pStmt.setDate(4, DateUtil.toSqlDate(autoExportEntity.delDate))
      pStmt.setString(5, RootAppConstants.STATUS_NEW)
      pStmt.setString(6, RootAppConstants.STATUS_NEW)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        newOrdResult = if (rs.getInt(1) > 0) true else false
      }
      pStmt = con.prepareStatement(getPreExpDistStatusQry(autoExportEntity))
      pStmt.setString(1, RootAppConstants.BBST_TYP)
      pStmt.setInt(2, autoExportEntity.proId.toInt)
      pStmt.setDate(3, DateUtil.toSqlDate(autoExportEntity.ordDate))
      pStmt.setDate(4, DateUtil.toSqlDate(autoExportEntity.delDate))
      pStmt.setString(5, RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORT_PREPARED)
      pStmt.setString(6, RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORTED)
      pStmt.setString(7, RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORT_PREPARED)
      pStmt.setString(8, RootAppConstants.STATUS_STORE_ORDER_PRE_ORDER_EXPORTED)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        newExpResult = if (rs.getInt(1) > 0) true else false
      }

    } catch {
      case sqlE: SQLException => {
        log.error("getPreOrderStatus() operation isfailed" + autoExportEntity.proName)
        throw sqlE
      }
      case e: Exception => {
        log.error("getPreOrderStatus() operation is failed" + autoExportEntity.proName)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    if (newOrdResult && !newExpResult) true else false
  }

  /**  Messages Write in The Table*/

  def writeInMesgTable(messageType: String, message: String, priority: String, sqlError: String) = {
    val con = RootApp.datasource.getConnection()
    var stmt: CallableStatement = null
    try {
      stmt = con.prepareCall("{call ZB010K01.log_msg(?,?,?,?)}")
      log.debug("Write InMesg Table" + message)
      stmt.setString(1, messageType);
      stmt.setString(2, message);
      stmt.setString(3, priority);
      stmt.setString(4, sqlError);
      stmt.execute();
    } catch {
      case sqlE: SQLException => {
        log.error("writeInMesgTable() operation isfailed"); throw sqlE
      }
      case e: Exception => {
        log.error("writeInMesgTable() operation has failed of SCGlue", e)
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    }
  }
  
  
  def chkExpStatus(orderDay: java.util.Date, delDaySID: java.util.Date, cutoffTime: String, projId: Int, exportType:Int): Boolean = {
    val con = RootApp.datasource.getConnection()
    
    val pstmt = con.prepareStatement(checkExpStatusQry)
    
    var isExported: Boolean = false
    try {
      
      pstmt.setInt (1, exportType)  //12 -MDLS check 13- Store check
      pstmt.setInt (2, 0)  //Store check
      
      pstmt.setDate(3, DateUtil.toSqlDate(orderDay))
      pstmt.setDate(4, DateUtil.toSqlDate(delDaySID))
      pstmt.setInt (5, cutoffTime.toInt)
      pstmt.setInt (6, projId)
      pstmt.setInt (7, RootApp.vl_HierLfd)
      
        /* Execute the Query */
      val rs = pstmt.executeQuery()

      while (rs.next()) {
          val cnt = rs.getInt("cnt")
        if (cnt > 0) isExported = true
      } //end of while

    } catch {
      case e: Exception =>
        log.error("Error occured during export status check: " ,e)
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }

      isExported
  }// end of chkExpStatus

  def getPreNewDistStatusQry(autoexportEntity: AutoExportEntity) = {
    val cutoffOne = "1"
    val cutofTwo = "2"
    val cuttoffCond = if (autoexportEntity.cutOff.equals(cutoffOne) || autoexportEntity.cutOff.equals(cutofTwo)) "AND distributionOrder.erste_zweite_lief_kz =" + autoexportEntity.cutOff else ""
    """ SELECT COUNT(*) FROM (             
       SELECT distributionArticle.tid
       FROM 
       ZB_BKZ_VERTEILUNG distributionArticle, 
       ZB_BESTELLUNG distributionOrder, 
       ZB_PROJEKTARTIKEL_XD projectArticle,
         zb_bestellung stoc
       WHERE 
       distributionOrder.tid = distributionArticle.tid 
         AND distributionArticle.tid_lief = stoc.tid
         AND stoc.bestell_typ = 'STOC'
       AND projectArticle.projektartikel_xd_id = distributionArticle.projektartikel_xd_id 
       AND distributionOrder.bestell_typ = ?
       AND projectArticle.projekt_xd_id = ?
       AND TRUNC(distributionOrder.bestell_dat) = TRUNC(?) 
       AND TRUNC(distributionOrder.liefer_dat) = TRUNC(?) """ + cuttoffCond + """
       AND (distributionArticle.status_export_store IN (?) 
       AND distributionArticle.status_export_mdls IN (?))
       )"""
  }

  def getPreExpDistStatusQry(autoexportEntity: AutoExportEntity) = {
    val cutoffOne = "1"
    val cutofTwo = "2"
    val cuttoffCond = if (autoexportEntity.cutOff.equals(cutoffOne) || autoexportEntity.cutOff.equals(cutofTwo)) "AND distributionOrder.erste_zweite_lief_kz =" + autoexportEntity.cutOff else ""
    """ SELECT COUNT(*) FROM (             
       SELECT distributionArticle.tid
       FROM 
       ZB_BKZ_VERTEILUNG distributionArticle, 
       ZB_BESTELLUNG distributionOrder, 
       ZB_PROJEKTARTIKEL_XD projectArticle,
         zb_bestellung stoc
       WHERE 
       distributionOrder.tid = distributionArticle.tid
         AND distributionArticle.tid_lief = stoc.tid
         AND stoc.bestell_typ = 'STOC'
       AND projectArticle.projektartikel_xd_id = distributionArticle.projektartikel_xd_id 
       AND distributionOrder.bestell_typ = ?
       AND projectArticle.projekt_xd_id = ?
       AND TRUNC(distributionOrder.bestell_dat) = TRUNC(?) 
       AND TRUNC(distributionOrder.liefer_dat) = TRUNC(?) """ + cuttoffCond + """
       AND (distributionArticle.status_export_store IN (?, ?) 
       OR distributionArticle.status_export_mdls IN (?, ?))
       )"""
  }

  /* query for quantity check*/
  def getStatusQry(enty: AutoExportEntity) = {
    val stGrpClause = if (enty.storeGroupID != null) " and best.status = ? " else " and best.status is Null "
    """ select  count(best.bestell_status) 
              from zb_bestellung  best, zb_bkz_verteilung bkz
                where   bkz.tid_lief = best.tid
              and  best.bestell_dat = ?
              and best.liefer_dat = ?
              and erste_zweite_lief_kz=?
              and  best.projekt_xd_id = ?  
              and best.bestell_typ = 'BBSU' 
              and best.bestell_status in('NOTIFIED','NEW')
              """ + stGrpClause + """
              and ( bkz.akt_menge_1 + bkz.akt_menge_2+bkz.akt_menge_3+bkz.akt_menge_4) > 0 """
  }
  /*query to fectch storeGroupID*/
  val storeGroupIDQry = """SELECT DISTINCT  zb.status storeGrpId 
           FROM zb_bkz_grp_xd gr, zb_bestellung zb 
          WHERE 1 = 1 
            AND gr.bkz_grp_xd_id(+) = zb.status 
            AND projekt_xd_id = ? 
            AND bestell_dat   = ? 
            AND liefer_dat = ? 
            AND erste_zweite_lief_kz=? 
            AND bestell_typ   = 'BBSU' """

  /*query to fetch delievey days*/
  val autoDelDayDcQry = """
SELECT distinct  DEL_DAY_DC from ZB_ASSORTMENT_FILTER_VIEW 
    where  trunc(?) between valid_from and valid_until
          and order_date = ?
          and PROJEKT_XD_ID = ?           
         and DELIVERY_DAY_STORE=?
      order by DEL_DAY_DC
"""
  /*  query to fetch export details*/
  val autoExportQuery = """SELECT distinct p.projekt_name as proName, 
     l.projekt_xd_id  as proId,
     l.hier_lfd as slHierNo,
     l.order_date as ordDate,
     l.liefertag_1 as delDate1,
     l.liefertag_2 as delDate2,
      puar.eksg as puar ,
      p.is_split_allowed as isSplitAllowed ,
      p.PORT1 as port1,
      p.PORT2 as port2,
      p.IS_AUTO_EXP_ALLOWED as isAutoExport,
      p.kz_sortiment_typ as proType,
      p.AUTOEXP_PORT1_STATUS as AUTOEXP_PORT1_STATUS,
      p.AUTOEXP_PORT2_STATUS as AUTOEXP_PORT2_STATUS,
      puarbest.port1 puarport1,
      puarbest.port2 puarport2,
      p.PUSH_THROUGH PushThrough
      
      FROM zb_t_liefertage l, zb_projekte_xd p,zb_eksg_xd puar , zb_eksg_best_ende_xd puarBest  
      WHERE TRUNC(order_date) = TRUNC(SYSDATE)
and l.projekt_xd_id = p.projekt_xd_id
and puar.eksg_xd_id = puarBest.eksg_xd_id
and puar.eksg_xd_id = l.eksg
and p.is_auto_exp_allowed = 1
and puarbest.hier_lfd_markt is null
ORDER BY order_date DESC, l.projekt_xd_id
"""
  /*  query to fetch DSD orders to Export */
  val dsdExportQuery = """
      SELECT distinct B.BESTELL_NR AS ORDNO,B.LIEFER_DAT as delday,B.ERSTE_ZWEITE_LIEF_KZ as cutoff,B.HIER_LFD AS SID, P.PROJEKT_XD_ID AS PRO_ID, P.COT1, P.COT2, EK.EKSG, E.BEST_ENDE_ZEIT1 AS PCOT1,E.BEST_ENDE_ZEIT2 AS PCOT2
  FROM ZB_BESTELLUNG B, zb_lief_bestellung zlb, ZB_PROJEKTE_XD P, ZB_EKSG_BEST_ENDE_XD E,ZB_EKSG_XD EK
 WHERE b.tid=zlb.tid and B.BESTELL_TYP = 'DSD' and p.KZ_SORTIMENT_TYP=4 and B.BESTELL_STATUS <> 'EXP' and B.PROJEKT_XD_ID is not NULL and NVL(B.erst_pers_nr,'NEW') !='PRE_ORDER'
   AND TRUNC(B.BESTELL_DAT) = TRUNC(SYSDATE)
   AND B.PROJEKT_XD_ID = P.projekt_xd_id
   AND B.EKSG_XD_ID = E.EKSG_XD_ID
  and B.EKSG_XD_ID =ek.eksg_xd_id
  and zlb.soll_menge is not null and 
  zlb.soll_menge >0   
  """
  
  
  val updateAutoExpoDSDStatus= """
     update ZB_BESTELLUNG set BESTELL_STATUS='EPR' where BESTELL_NR in (select distinct zb.bestell_nr from zb_bestellung zb, zb_lief_bestellung
 zlb where zb.tid= zlb.tid and zb.bestell_dat=trunc(sysdate) and zb.bestell_typ='DSD' and zb.bestell_status in ('NEW','IWO','RUN','NOTIFIED')
 and zb.projekt_xd_id is not null and zb.kommentar is not null 
 and zb.projekt_xd_id=?
 and zb.hier_lfd=?
 and zb.erste_zweite_lief_kz=?
 and zb.liefer_dat=?
 and zlb.soll_menge is not null and zlb.soll_menge>0
 )"""
  
  val checkSTASProEligible4ExpQuery = """select 1 as cnt from dual where exists (
      select null from  ZB_BKZ_VERTEILUNG zbv, zb_bestellung zb
--      ,zb_projekte_xd zpx, zb_projektartikel_xd zpart
                 where zb.tid = zbv.tid
                 and zb.bestell_dat = trunc(?)
                 and zb.liefer_dat = trunc(?)
                 and zb.bestell_typ = ?
      and zb.erste_zweite_lief_kz = ?
--              and zpart.art_nr = zbv.art_nr
--              and zpart.var    = zbv.var
--              and zpart.gebi_nr = zbv.gebi_nr
--             and zpart.PROJEKT_XD_ID = zpx.PROJEKT_XD_ID
--      and zpart.projektartikel_xd_id=zbv.projektartikel_xd_id
--      and trunc(?) between zpart.gueltig_ab and zpart.gueltig_bis
--      and trunc(?) between zpx.zeitr_von and zpx.zeitr_bis
              and zb.projekt_xd_id = ?
     and (NVL(zbv.STATUS_EXPORT_MDLS,'NEW') in ('NEW'))
                 and ((zbv.akt_menge_1 > 0 or zbv.akt_menge_2 > 0 or zbv.akt_menge_3 > 0 or zbv.akt_menge_4 > 0) or(zbv.soll_menge_1 > 0
                 or zbv.soll_menge_2 > 0 or zbv.soll_menge_3 > 0 or zbv.soll_menge_4 > 0)))"""
  
  
  val check2STASProEligible4ExpQuery = """
      select zbv.tid from  ZB_BKZ_VERTEILUNG zbv, zb_bestellung zb,zb_projekte_xd zpx, zb_projektartikel_xd zpart
    where zb.tid = zbv.tid
    and zb.bestell_dat = trunc( ? )
    and zb.liefer_dat = trunc( ?)
    and zb.bestell_typ = ?
      and zb.erste_zweite_lief_kz = ?
    and zpart.art_nr = zbv.art_nr
    and zpart.var    = zbv.var
    and zpart.gebi_nr = zbv.gebi_nr
    and zpart.PROJEKT_XD_ID = zpx.PROJEKT_XD_ID 
      and zpart.projektartikel_xd_id=zbv.projektartikel_xd_id
      and trunc(?) between zpart.gueltig_ab and zpart.gueltig_bis
      and trunc(?) between zpx.zeitr_von and zpx.zeitr_bis
    and zpx.projekt_xd_id = ?
     and (nvl(zbv.STATUS_EXPORT_STORE,'NEW') in ('NEW') or NVL(zbv.STATUS_EXPORT_MDLS,'NEW') in ('NEW'))
    and ((zbv.akt_menge_1 > 0 or zbv.akt_menge_2 > 0 or zbv.akt_menge_3 > 0 or zbv.akt_menge_4 > 0) or(zbv.soll_menge_1 > 0
    or zbv.soll_menge_2 > 0 or zbv.soll_menge_3 > 0 or zbv.soll_menge_4 > 0))  
      """

  val StrLfdsforDsdAssort = """select distinct rt2.bkz,zb.hier_lfd,zb.lief_nr,zb.bestell_nr, bname st_name from zb_bestellung zb,zb_lief_bestellung zlb,rt_bkz2 rt2 
  where zb.tid=zlb.tid and 
  zb.bestell_typ='DSD' 
  and zb.bestell_dat=trunc(sysdate) 
  AND rt2.hier_lfd=ZB.HIER_LFD 
   and TRUNC( sysdate ) BETWEEN rt2.GUELTIG_AB AND rt2.GUELTIG_BIS 
  and zb.projekt_xd_id=? 
  and zb.liefer_dat=?
  and zb.bestell_status ='IWO'
  and zlb.soll_menge>0 """

  val StrLfdsforDsdAssortForSQ = """select distinct rt2.bkz,zb.hier_lfd,zb.lief_nr,zb.bestell_nr, bname st_name from zb_bestellung zb,zb_lief_bestellung zlb,rt_bkz2 rt2 
  where zb.tid=zlb.tid and 
  zb.bestell_typ='DSD' 
  and zb.bestell_dat=trunc(sysdate) 
  AND rt2.hier_lfd=ZB.HIER_LFD 
   and TRUNC( sysdate ) BETWEEN rt2.GUELTIG_AB AND rt2.GUELTIG_BIS 
  and zb.projekt_xd_id=? 
  and zb.liefer_dat=?
  and zb.hier_lfd=?
  and zb.erste_zweite_lief_kz=?
  and zb.bestell_status  in('IWO','RUN','NEW','NOTIFIED','EPR')
  and zlb.soll_menge>0 """

   var checkExpStatusQry = """ 
    select 1 as cnt from dual where exists (
      select null from  zb_t_export_steuerung_xd
       where exp_typ in (?, ?) 
             and trunc(bestell_dat) = trunc( ? )
             and trunc(liefer_dat)  = trunc( ? )    
               and ERSTE_ZWEITE_LIEF_KZ  = ?
               and PROJECT_XD_ID = ?
               and vl_hier_lfd = ?   
      )  
    """  
    val UpdateProArtQuery = """
    update zb_bkz_verteilung set akt_menge_1=0, aend_pers_nr =?,
          letz_aend_dat =sysdate   where PROJEKTARTIKEL_XD_ID=? and  tid=? and tid_lief=?
    """
  /* To get the Intra day  Entities*/
  
val intraDeldayQuery = """
    SELECT distinct s.bestell_typ as ord_typ,s.projekt_xd_id, sa.PROJEKTARTIKEL_XD_ID, pro.IBC_KZ,s.lief_nr as suppNo,s.eksg_xd_id,
       s.bestell_dat,s.liefer_dat, o.bestell_typ as dist_typ, sa.tid, sa.tid_lief,sa.art_nr, sa.var, sa.gebi_nr,
       NVL (soll_menge_1 + soll_menge_2 + soll_menge_3 + soll_menge_4, 0) soll_menge,
       NVL (akt_menge_1 + akt_menge_2 + akt_menge_3 + akt_menge_4, 0) akt_menge,
       sa.status_export_store,sa.status_export_mdls, sa.markt_bestell_nr_1,sa.markt_bestell_pos_1,s.lager_lief_nr
      FROM zb_bestellung s, zb_bkz_verteilung sa,zb_bestellung o, zb_projektartikel_xd pro,zb_eksg_xd eksg
     WHERE s.tid = sa.tid and o.tid = sa.tid_lief
    and pro.PROJEKTARTIKEL_XD_ID=sa.PROJEKTARTIKEL_XD_ID
    and eksg.eksg_xd_id=s.eksg_xd_id
    and sa.status_export_mdls  NOT in ('EXP','EPR')
   and sa.status_export_store  NOT in ('EXP','EPR')
   and eksg.eksg=? -- eksg
   and s.bestell_typ='STAS'
   and o.bestell_typ='STOC'
   and s.bestell_dat =trunc(?)-- order date
   and s.liefer_dat=trunc(?) -- deldate
   and s.projekt_xd_id=? -- projId
   and pro.IBC_KZ=1
   and akt_menge_1>0
   """
val intraDeldayQuery4SA = """
    SELECT distinct s.bestell_typ as ord_typ,s.projekt_xd_id, sa.PROJEKTARTIKEL_XD_ID, pro.IBC_KZ,s.lief_nr as suppNo,s.eksg_xd_id,
       s.bestell_dat,s.liefer_dat, o.bestell_typ as dist_typ, sa.tid, sa.tid_lief,sa.art_nr, sa.var, sa.gebi_nr,
       NVL (soll_menge_1 + soll_menge_2 + soll_menge_3 + soll_menge_4, 0) soll_menge,
       NVL (akt_menge_1 + akt_menge_2 + akt_menge_3 + akt_menge_4, 0) akt_menge,
       sa.status_export_store,sa.status_export_mdls, sa.markt_bestell_nr_1,sa.markt_bestell_pos_1,s.lager_lief_nr
      FROM zb_bestellung s, zb_bkz_verteilung sa,zb_bestellung o, zb_projektartikel_xd pro,zb_eksg_xd eksg
     WHERE s.tid = sa.tid and o.tid = sa.tid_lief
    and pro.PROJEKTARTIKEL_XD_ID=sa.PROJEKTARTIKEL_XD_ID
    and eksg.eksg_xd_id=s.eksg_xd_id
    and sa.status_export_mdls  NOT in ('EXP','EPR')
   and sa.status_export_store  NOT in ('EXP','EPR')
   and eksg.eksg=? -- eksg
   and s.bestell_dat =trunc(?)-- order date
   and s.liefer_dat=trunc(?) -- deldate
   and s.projekt_xd_id=? -- projId
   and pro.IBC_KZ=1
   and akt_menge_1>0
   """

}