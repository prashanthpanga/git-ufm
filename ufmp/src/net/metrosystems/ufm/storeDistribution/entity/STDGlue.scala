package net.metrosystems.ufm.storeDistribution.entity

import java.sql.ResultSet
import net.metrosystems.base.persistence.DBGlue
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.RootApp
import java.sql.Connection
import net.metrosystems.base.util.UFMLogger.log
import java.sql.SQLException
import java.sql.PreparedStatement
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil
import java.util.Date
import scala.collection.JavaConverters._
import net.metrosystems.base.util.StateChangeType

@serializable
class STDGlue(userID: String) extends DBGlue[STDPanelEntityP] {

  def defaultMapping = (rs: ResultSet) => STDPanelEntityP(rs.getInt("EKSG"), STDPanelEntity(
    rs.getInt("SID"),
    rs.getString("BKZ_BEZ"),
    rs.getInt("HIER_LFD"),
    rs.getFloat("SHARE_VALUE"),
    rs.getInt(0),
    rs.getFloat(0)))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: STDPanelEntityP) = {}
  def update(entity: STDPanelEntityP) = {}
  def loadAll = _load("", Nil)

  val trimmedUserId = UFMUtils.trim(userID, 12)

  def insertOrUpdateStoreList(entyList: ListBuffer[STDPanelEntityP]): Int = {
    log.info("insertOrUpdateStoreList() method called...")
    var result = 0
    val con = RootApp.datasource.getConnection()
    try {

      entyList.foreach(enty => {

        if (enty.StoreInfoEntity.id == 0)
          result = insertStoreRecords(enty, con)
        else {
          if (enty.changeType == StateChangeType.UPDATE)
            result = update_storeShares(enty, con)
        }
      })

    } catch {
      case sqlE: SQLException => {
        log.error("insertOrUpdateStoreList  is failed in store exclusion glue ", sqlE)
        log.error(sqlE.getMessage(), sqlE)
        con.rollback()
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertOrUpdateStoreList  is failed in store exclusion glue", e)
        log.error(e.getMessage(), e)
        con.rollback()
        result = -1
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
    result
  }

  def insertStoreRecords(enty: STDPanelEntityP, con: Connection): (Int) = {
    log.debug(" insertStore() called... ")
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      //inserting all store records based on puar
      log.debug(" insertStore_Query => " + instert_store_ids)
      pstmt = con.prepareStatement(instert_store_ids)

      pstmt.setInt(1, enty.puar) //bkz
      pstmt.setInt(2, enty.StoreInfoEntity.hier_lfd)
      pstmt.setFloat(3, enty.StoreInfoEntity.share)
      pstmt.setString(4, trimmedUserId) //created person
      pstmt.setTimestamp(5, DateUtil.utilDateToSqlTimestamp(new Date())) //creation date
      pstmt.setString(6, trimmedUserId) //modified user
      pstmt.setTimestamp(7, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date

      /** To execute the query to insert a record*/
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("insertStore  is failed ", sqlE)
        log.error(sqlE.getMessage(), sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertStore  is failed ", e)
        log.error(e.getMessage(), e)
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    (result)
  } //end of insertStore

  def deleteStore(delList: ListBuffer[STDPanelEntityP]): (Int) = {
    log.debug(" DeleteStore   method called... ")
    val con = RootApp.datasource.getConnection()
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(deleteStoreQry)
    log.debug(" deleting stores  :" + deleteStoreQry)
    try {
      delList.foreach { deLst =>
        pstmt.setInt(1, deLst.puar)
        pstmt.setInt(2, deLst.StoreInfoEntity.hier_lfd)
        pstmt.addBatch()
      }
      pstmt.executeBatch()
      log.debug(" deleting stores successfully  done ..  ")
      result = 1

    } catch {
      case sqlE: SQLException => {
        log.error("deleteStore  is failed ", sqlE)
        log.error(sqlE.getMessage(), sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("deleteStore  is failed ", e)
        log.error(e.getMessage(), e)
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    (result)
  }

  /** Updating Project Article in zb_projektartikel_xd table */
  def update_storeShares(enty1: STDPanelEntityP, con: Connection): Int = {
    log.debug(" Update Store values  method called... ")
    var pstmt: PreparedStatement = null
    var result = 0
    try {
      pstmt = con.prepareStatement(update_query)
      log.debug("   updating store share values  => " + update_query)

      pstmt.setFloat(1, enty1.StoreInfoEntity.share) // new price update
      pstmt.setString(2, trimmedUserId) //modified use
      /** where Clause  */
      pstmt.setInt(3, enty1.StoreInfoEntity.id)
      pstmt.setInt(4, enty1.puar)
      pstmt.setInt(5, enty1.StoreInfoEntity.hier_lfd)
      result = pstmt.executeUpdate()

    } catch {
      case sqlE: SQLException => {
        log.error("UpdateStore SQL operation is failed", sqlE)
        log.error(sqlE.getMessage(), sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("UpdateStore() operation is failed", e)
        log.error(e.getMessage(), e)
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of UpdateStore

  def getStoreRecords(puar: Int): (ListBuffer[STDPanelEntityP], Boolean) = {
    log.debug("  Loading All store based on selected puar  method called... ")
    var flag = false
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val dbStoreList = new ListBuffer[STDPanelEntityP]()
    log.debug(" Loading All store based on selected puar :" + STDPanelEntityP)
    try {
      pStmt = con.prepareStatement(getAllStoreRecords)
      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        dbStoreList.append(STDPanelEntityP(rs.getInt("EKSG"), STDPanelEntity(
          0,
          "",
          rs.getInt("HIER_LFD"),
          rs.getFloat("SHARE_VALUE"),
          rs.getInt("ID"),
          0)))
        flag = true;
      } //end of while
      flag
    } catch {
      case sqlE: SQLException => {
        log.error("CheckSidforDsd() operation is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("CheckSidforDsd() operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of try
    (dbStoreList, flag)

  } //end of loadGroups

  val instert_store_ids = """insert into zb_store_pct_dist(ID, EKSG, HIER_LFD, SHARE_VALUE, ERST_PERS_NR, ERST_DAT, AEND_PERS_NR, LETZ_AEND_DAT)
values(zb_store_pct_dist_seq.nextval, ?,?,?,?,?,?,?) """

  val deleteStoreQry = """ DELETE from zb_store_pct_dist where EKSG=? and  HIER_LFD=?  """

  val update_query = """  update zb_store_pct_dist d
   set d.SHARE_VALUE = ?
       ,d.AEND_PERS_NR = ?
       ,d.LETZ_AEND_DAT = trunc(sysdate)
where 1 = 1 
   and d.ID = ?
   and d.EKSG  = ?
   and d.HIER_LFD = ? """

  val getAllStoreRecords = """ select d.EKSG, d.HIER_LFD, d.SHARE_VALUE, d.ID
  from zb_store_pct_dist d  where d.EKSG = ? """
}