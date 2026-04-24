package net.metrosystems.ufm.preorderingDistribution.entity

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
@serializable
class PreOrderExportGlue extends DBGlue[PreOrderExportEntity] {
def defaultMapping = (rs: ResultSet) => null

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: PreOrderExportEntity) = {}
  def update(entity: PreOrderExportEntity) = {}
  def loadAll = _load("", Nil)
  
  
  /* 
 *  getting information of getStatus for automatic export  
*/
  def getOrdStatusOfPro4Export(preOrdExpEntity: PreOrderExportEntity): (Boolean, Boolean) = {
    val con = RootApp.datasource.getConnection()
    var isNewSuppOrdExist = false
    var isNewStocDistExist = false
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(getStatusQry(preOrdExpEntity))
      pStmt.setDate(1, DateUtil.toSqlDate((preOrdExpEntity.ordDate)))
      pStmt.setDate(2, DateUtil.toSqlDate((preOrdExpEntity.delDate)))
      pStmt.setInt(3, preOrdExpEntity.cutOff)
      pStmt.setString(4, preOrdExpEntity.proId)
      pStmt.setInt(5, preOrdExpEntity.preOrderID)
      //if (autoExpEntity.storeGroupID != null) pStmt.setString(5, autoExpEntity.storeGroupID)
      val rs = pStmt.executeQuery()
      if (rs.next()) {
        if (rs.getInt(1) > 0) isNewSuppOrdExist = true
      }
      if (!isNewSuppOrdExist) isNewStocDistExist = getPreOrderStatus(preOrdExpEntity, con)
    } catch {
      case e: Exception => log.error("Error at getAutoExportDetails4Status ", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
    (isNewSuppOrdExist, isNewStocDistExist)
  }
  
  
  
   def getPreOrderStatus(preOrdExpEntity: PreOrderExportEntity, con: Connection): Boolean = {
    log.debug("getPreOrderStatus for assortment:" + preOrdExpEntity.proName)

    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var newOrdResult = false
    var newExpResult = false
    try {
      pStmt = con.prepareStatement(getPreNewDistStatusQry(preOrdExpEntity))
      pStmt.setString(1, RootAppConstants.BBST_TYP)
      pStmt.setInt(2, preOrdExpEntity.proId.toInt)
      pStmt.setDate(3, DateUtil.toSqlDate(preOrdExpEntity.ordDate))
      pStmt.setDate(4, DateUtil.toSqlDate(preOrdExpEntity.delDate))
      pStmt.setString(5, RootAppConstants.STATUS_NEW)
      pStmt.setString(6, RootAppConstants.STATUS_NEW)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        newOrdResult = if (rs.getInt(1) > 0) true else false
      }
      pStmt = con.prepareStatement(getPreExpDistStatusQry(preOrdExpEntity))
      pStmt.setString(1, RootAppConstants.BBST_TYP)
      pStmt.setInt(2, preOrdExpEntity.proId.toInt)
      pStmt.setDate(3, DateUtil.toSqlDate(preOrdExpEntity.ordDate))
      pStmt.setDate(4, DateUtil.toSqlDate(preOrdExpEntity.delDate))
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
        log.error("getPreOrderStatus() operation isfailed" + preOrdExpEntity.proName)
        throw sqlE
      }
      case e: Exception => {
        log.error("getPreOrderStatus() operation is failed" + preOrdExpEntity.proName)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    if (newOrdResult && !newExpResult) true else false
  }
  
    def getStrlfdForDsdAssortForSQ(proId: String, delDate: Date, strNum: Int, cutOff:Int, preOrderId:Int): ListBuffer[(Int, Int, String, Int, Long)] = {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var strIdList = ListBuffer[(Int, Int, String, Int, Long)]()
    try {
      pStmt = con.prepareStatement(StrLfdsforDsdAssortForSQ)
      pStmt.setString(1, proId)
      pStmt.setDate(2, DateUtil.toSqlDate((delDate)))
      pStmt.setInt(3, strNum)
      pStmt.setInt(4, cutOff)
      pStmt.setInt(5, preOrderId)
      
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
  
  /* query for quantity check*/
  def getStatusQry(enty: PreOrderExportEntity) = {
   // val stGrpClause = if (enty.storeGroupID != null) " and best.status = ? " else " and best.status is Null "
    """ select  count(best.bestell_status) 
              from zb_bestellung  best, zb_bkz_verteilung bkz
                where   bkz.tid_lief = best.tid
              and  best.bestell_dat = ?
              and best.liefer_dat = ?
              and erste_zweite_lief_kz=?
              and  best.projekt_xd_id = ?  
              and best.bestell_typ = 'RUSU' 
              and best.bestell_status in('NOTIFIED','NEW')
             
              and ( bkz.akt_menge_1 + bkz.akt_menge_2+bkz.akt_menge_3+bkz.akt_menge_4) > 0
              and best.markt_bestell_xd_id =?
               """
  }
  
   def getPreNewDistStatusQry(autoexportEntity: PreOrderExportEntity) = {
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
   
   def getPreExpDistStatusQry(autoexportEntity: PreOrderExportEntity) = {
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
   
   val StrLfdsforDsdAssortForSQ = """select distinct rt2.bkz,zb.hier_lfd,zb.lief_nr,zb.bestell_nr, bname st_name from zb_bestellung zb,zb_lief_bestellung zlb,rt_bkz2 rt2 
  where zb.tid=zlb.tid and 
  zb.bestell_typ='DSD' 
  AND rt2.hier_lfd=ZB.HIER_LFD 
   and TRUNC( sysdate ) BETWEEN rt2.GUELTIG_AB AND rt2.GUELTIG_BIS 
  and zb.projekt_xd_id=? 
  and zb.liefer_dat=?
  and zb.hier_lfd=?
  and zb.erste_zweite_lief_kz=?
  and zb.bestell_status  in('IWO','RUN','NEW','NOTIFIED','EPR')
  and zlb.soll_menge>0 and zb.markt_bestell_xd_id=? """
}