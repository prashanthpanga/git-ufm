package net.metrosystems.ufm.storetourmaintenance.entity

import net.metrosystems.base.persistence.DBGlue
import java.sql.ResultSet
import net.metrosystems.ufm.common.util.UFMUtils
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootApp
import java.sql.PreparedStatement
import java.sql.SQLException
import net.metrosystems.base.util.UFMLogger.log
import java.sql.Connection
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.DateUtil._
import java.util.Date
import net.metrosystems.base.util.StateChangeType
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.common.masterdata.StoreInfoEntity
import net.metrosystems.ufm.common.masterdata.StoreInfoGlue
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.web.RootAppConstants

@serializable
class STMGlue(userID: String) extends DBGlue[STMPanelEntity] {

  def defaultMapping = (rs: ResultSet) => STMPanelEntity(
    rs.getInt("SID"),
    rs.getString("BKZ_BEZ"),
    rs.getInt("HIER_LFD"),
    rs.getBoolean("Tour1"),
    rs.getBoolean("Tour2"),
    rs.getBoolean("Tour3"),
    rs.getBoolean("Tour4"),
    rs.getInt(0),
    rs.getDate("GUELTIG_AB"),
    rs.getDate("GUELTIG_BIS"))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: STMPanelEntity) = {}
  def update(entity: STMPanelEntity) = {}
  def loadAll = _load("", Nil)

  val trimmedUserId = UFMUtils.trim(userID, 12)

  val nextDate = DateUtil.getNextDayDate(today)

  /** Adding and Removing of Stores based on proxyMD Store_ids....  **/
  def getStoresList(selFLEnty: STMFilterEntity): ListBuffer[STMPanelEntity] = {
    log.debug("Adding and Removing of Stores based on proxyMD Store_ids  is  triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Adding and Removing of Stores based on proxyMD Stores process started")
    try {
      /** Getting All the store list from storeInfoGlue/proxyMD....  **/
      var allStores: ListBuffer[STMPanelEntity] = RootApp.proxyMD.getStoreInfoMap().values.toList
        .map(ele => storeInfoList(ele)).sortBy(_.storeid).to[ListBuffer]
      // load all store tours from DB
      val dbList = loadDBStores(selFLEnty)
      //store articles list with quantity info
      var stQtyLst = getStoreQtyWishLst(selFLEnty)

      val (commonLst, delLst) = dbList.partition(ele => allStores.map(_.hier_lfd).contains(ele.hier_lfd))
      val addList = allStores.filterNot(ele => dbList.map(_.hier_lfd).contains(ele.hier_lfd))
      val finalStoreList = ((commonLst ++ addList).map(store => {
        val qtyList = stQtyLst.filter(_.hier_lfd == store.hier_lfd)
        allStores.find(_.hier_lfd == store.hier_lfd) match {
          case Some(st) =>
            store.copy(storeid = st.storeid, store_desc = st.store_desc, articleQtyList = qtyList)
          case None => store.copy(articleQtyList = qtyList)
        }
      }))

      delLst.foreach(deleteStore(_, selFLEnty.puar))
      log.info(s"${RootAppConstants.TRANS_END} Adding and Removing of Stores based on proxyMD Stores process ended")
      finalStoreList.sortBy(_.storeid)
    } catch {
      case sqlE: SQLException => {
        log.error("Getting store info from proxyMD/StoreInfoGlue or from Db failed", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Getting store info from proxyMD/StoreInfoGlue or from Db failed", e)
        throw e
      }
    }
  }

  def loadDBStores(selFlty: STMFilterEntity): ListBuffer[STMPanelEntity] = {
    log.debug("  Loading All store based on selected puar  method called... ")
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    val dbStoreList = new ListBuffer[STMPanelEntity]()
    log.debug(" Loading All store based on selected puar :" + STMPanelEntity)
    try {
      pstmt = con.prepareStatement(getAllStoreRecords)
      pstmt.setInt(1, selFlty.puar)
      pstmt.setDate(2, DateUtil.toSqlDate(nextDate))
      rs = pstmt.executeQuery()
      while (rs.next()) {
        dbStoreList.append(STMPanelEntity(
          0,
          "",
          rs.getInt("HIER_LFD"),
          if (rs.getInt("TOUR1") == 0) false else true,
          if (rs.getInt("TOUR2") == 0) false else true,
          if (rs.getInt("TOUR3") == 0) false else true,
          if (rs.getInt("TOUR4") == 0) false else true,
          rs.getInt("ID"),
          if (rs.getDate("GUELTIG_AB") != null) DateUtil.toUtilDate(rs.getDate("GUELTIG_AB")) else null,
          if (rs.getDate("GUELTIG_BIS") != null) DateUtil.toUtilDate(rs.getDate("GUELTIG_BIS")) else null))
      } //end of while
    } catch {
      case sqlE: SQLException => {
        log.error("Loading storeInfo from Database based on puar selection  failed: ", sqlE)
      }
      case e: Exception => {
        log.error("Loading storeInfo from Database based on puar selection failed: ", e)
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of try
    dbStoreList
  } //end of loadGroups

  def insertOrUpdateStoreList(selFlty: STMFilterEntity, entyList: ListBuffer[STMPanelEntity]): Int = {
    log.info("insertOrUpdateStoreList() method called...")
    var result = 0
    var result1 = 0
    val con = RootApp.datasource.getConnection()
    val currentDay = DateUtil.getCurrentDate()
    val previousDate = DateUtil.getPriviousDayDate(today)
    try {
      con.setAutoCommit(false)
      //val resultedList = calculate(entyList)
      entyList.foreach(enty => {
        //if (enty.id == 0)
        if (enty.changeType == StateChangeType.ADD)
          result = insertStoreRecords(enty, selFlty, con)
        else {
          if (enty.changeType == StateChangeType.UPDATE) {
            if (enty.validFrom == nextDate) {
              result = updateStoreTourValues(enty, selFlty, con)
            } else {
              extendStoreValidity(enty, selFlty, con)
              result = insertStoreRecords(enty, selFlty, con)
              deletePreviousDayStores(enty, selFlty.puar, con)
            }
          }
        }
      })
      // update qty's in green table based on the store tour changes
      val resultedList = calculate(entyList)
      val updatedQtyList = resultedList.flatMap(_.articleQtyList)
        .filter(_.getChangeType == StateChangeType.UPDATE)
      result1 = updateStoreQtyWishes(updatedQtyList, selFlty,con)
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("insertOrUpdateStoreList  is failed in store tour maintenance glue ", sqlE)
        log.error(sqlE.getMessage(), sqlE)
        con.rollback()
        result = -1
        result1 = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertOrUpdateStoreList  is failed in store tour maintenance glue", e)
        log.error(e.getMessage(), e)
        con.rollback()
        result = -1
        result1 = -1
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
    result
  }

  def insertStoreRecords(enty: STMPanelEntity, selFlty: STMFilterEntity, con: Connection): (Int) = {
    log.debug(" insertStore() called... ")
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      //inserting all store records based on puar
      log.debug(" insertStore_Query => " + instertStoreIds)
      pstmt = con.prepareStatement(instertStoreIds)

      pstmt.setInt(1, selFlty.puar) //bkz
      pstmt.setInt(2, enty.hier_lfd)
      pstmt.setInt(3, if (enty.storeTour1 == false) 0 else 1)
      pstmt.setInt(4, if (enty.storeTour2 == false) 0 else 1)
      pstmt.setInt(5, if (enty.storeTour3 == false) 0 else 1)
      pstmt.setInt(6, if (enty.storeTour4 == false) 0 else 1)
      pstmt.setString(7, trimmedUserId) //created person
      pstmt.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date())) //creation date
      pstmt.setString(9, trimmedUserId) //modified user
      pstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date
      //pstmt.setDate(11, DateUtil.toSqlDate(selFlty.validFrom))
      pstmt.setDate(11, DateUtil.toSqlDate(MAX_DATE))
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

  /** Updating Store  Values in Zb_Store_Tour table */
  def updateStoreTourValues(entity: STMPanelEntity, selFlty: STMFilterEntity, con: Connection): Int = {
    log.debug(" Update Store values  method called... ")
    var pstmt: PreparedStatement = null
    var result = 0
    try {
      pstmt = con.prepareStatement(updateStoreQuery)
      log.debug("   updating store tour values  => " + updateStoreQuery)

      pstmt.setInt(1, if (entity.storeTour1 == false) 0 else 1)
      pstmt.setInt(2, if (entity.storeTour2 == false) 0 else 1)
      pstmt.setInt(3, if (entity.storeTour3 == false) 0 else 1)
      pstmt.setInt(4, if (entity.storeTour4 == false) 0 else 1)
      pstmt.setString(5, trimmedUserId) //modified use
      pstmt.setTimestamp(6, DateUtil.utilDateToSqlTimestamp(new Date()))
      pstmt.setDate(7, DateUtil.toSqlDate(entity.validFrom))
      pstmt.setDate(8, DateUtil.toSqlDate(entity.validTo))

      /** where Clause  */
      pstmt.setInt(9, entity.id)
      pstmt.setInt(10, selFlty.puar)
      pstmt.setInt(11, entity.hier_lfd)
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

  def calculate(storeList: ListBuffer[STMPanelEntity]): ListBuffer[STMPanelEntity] = {
    storeList.map(store => {
      val updatedArtList = store.articleQtyList.map(artEntity => {
        var storeQtyTupleList = ListBuffer((store.storeTour1, artEntity.Qty1),
          (store.storeTour2, artEntity.Qty2),
          (store.storeTour3, artEntity.Qty3),
          (store.storeTour4, artEntity.Qty4))
        val qtyToBeAdjusted = storeQtyTupleList.filter(ele => ele._1 == false && ele._2 > 0).map(_._2).sum
        var isAdjusted = false
        if (qtyToBeAdjusted > 0) {
          storeQtyTupleList = storeQtyTupleList.map(ele =>
            if (ele._1 == true && !isAdjusted) { isAdjusted = true; (ele._1, ele._2 + qtyToBeAdjusted) }
            else if (ele._1 == false) (ele._1, 0f)
            else ele)
          artEntity.setChangeType(StateChangeType.UPDATE)
          val resArt = artEntity.copy(Qty1 = storeQtyTupleList(0)._2, Qty2 = storeQtyTupleList(1)._2, Qty3 = storeQtyTupleList(2)._2, Qty4 = storeQtyTupleList(3)._2)
          resArt.setChangeType(StateChangeType.UPDATE)
          resArt
        } else artEntity
      })
      store.copy(articleQtyList = updatedArtList)
    })
  }

  /** Updating Store Quantity wishes Values in Green  table */
  def updateStoreQtyWishes(qtyEntityList: ListBuffer[STMStQtyEntity], selFlty: STMFilterEntity, con: Connection): Int = {
    log.debug(" Update Store values  method called... ")
    var pstmt: PreparedStatement = null
    var result = 0
    try {
      pstmt = con.prepareStatement(updateStQtyWishes)
      log.debug("   updating store Quantity wishes    => " + updateStQtyWishes)

      qtyEntityList.foreach { lst =>

        pstmt.setFloat(1, lst.Qty1)
        pstmt.setFloat(2, lst.Qty2)
        pstmt.setFloat(3, lst.Qty3)
        pstmt.setFloat(4, lst.Qty4)
        pstmt.setString(5, trimmedUserId) //modified use
        //** where Clause  *//
        pstmt.setInt(6, lst.hier_lfd)
        pstmt.setInt(7, selFlty.puar)
        pstmt.setInt(8, lst.subsys)
        pstmt.setInt(9, lst.id)
        pstmt.addBatch()

      }
      if (qtyEntityList.size > 0) pstmt.executeBatch()

    } catch {
      case sqlE: SQLException => {
        log.error("updateStQtyWishes SQL operation is failed", sqlE)
        log.error(sqlE.getMessage(), sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("updateStQtyWishes() operation is failed", e)
        log.error(e.getMessage(), e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of UpdateStore

  def deleteStore(delEnty: STMPanelEntity, puar: Int): (Int) = {
    log.debug(" DeleteStore   method called... ")
    val con = RootApp.datasource.getConnection()
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(deleteStoreQry)
    log.debug(" deleting stores  :" + deleteStoreQry)
    try {

      pstmt.setInt(1, puar)
      pstmt.setInt(2, delEnty.hier_lfd)
      pstmt.executeUpdate()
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
  } // end of delete store

  def deletePreviousDayStores(delEnty: STMPanelEntity, puar: Int, con: Connection) {
    log.debug(" DeletePreviousDayStoresValidity   method called... ")
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(DeletePreviousDayStores)
    log.debug(" DeletePreviousDayStoresValidity  :" + DeletePreviousDayStores)
    try {

      pstmt.setInt(1, puar)
      pstmt.setInt(2, delEnty.hier_lfd)
      pstmt.executeUpdate()
      log.debug(" deletingPreviousDaystores successfully  done ..  ")

    } catch {
      case sqlE: SQLException => {
        log.error("deletePreviousDayStores  is failed ", sqlE)
        log.error(sqlE.getMessage(), sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("deletePreviousDayStores  is failed ", e)
        log.error(e.getMessage(), e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
  } // end of delete store

  def getStoreQtyWishLst(selFlty: STMFilterEntity): (ListBuffer[STMStQtyEntity]) = {
    log.debug(" Loading store quantity wishes based on puar  from green table method called.....")
    var flag = false
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    val StWishList = new ListBuffer[STMStQtyEntity]()
    log.debug(" Loading store quantity wishes based on puar  from green table method called.....:" + STMPanelEntity)
    try {
      pstmt = con.prepareStatement(getStoreWishRecords)
      pstmt.setInt(1, selFlty.puar)
      //pstmt.setInt(2,enty.hier_lfd)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        StWishList.append(STMStQtyEntity(
          rs.getInt("EKSG"),
          rs.getInt("HIER_LFD"),
          rs.getInt("SUBSYS_ART_NR"),
          rs.getInt("markt_best_temp_xd_id"),
          rs.getInt("soll_menge"),
          rs.getInt("soll_menge_2"),
          rs.getInt("soll_menge_3"),
          rs.getInt("soll_menge_4")))
      } //end of while
    } catch {
      case sqlE: SQLException => {
        log.error("getting store Wishes from green table operation is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("getting store Wishes from green table operation is failed:", e)
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of try
    (StWishList)

  } //end of loadGroups

  /* this field will be enable in future for future valid stores */

  def extendStoreValidity(enty: STMPanelEntity, selFlty: STMFilterEntity, con: Connection) = {
    log.debug(" extendStoreValidity method called... ")
    var pstmt: PreparedStatement = null
    var result = 0
    try {
      pstmt = con.prepareStatement(extendStrQuery)
      log.debug("   extendStoreValidity  => " + extendStrQuery)
      //val prevDate = DateUtil.getPriviousDayDate(selFlty.validFrom)
      pstmt.setDate(1, DateUtil.toSqlDate(new Date()))
      pstmt.setString(2, trimmedUserId)
      pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
      /* where clause*/
      /** where Clause  */
      pstmt.setInt(4, enty.id)
      pstmt.setInt(5, selFlty.puar)
      pstmt.setInt(6, enty.hier_lfd)
      result = pstmt.executeUpdate()

    } catch {
      case sqlE: SQLException => {
        log.error("extendStoreValidity SQL operation is failed", sqlE)
        log.error(sqlE.getMessage(), sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("extendStoreValidity() operation is failed", e)
        log.error(e.getMessage(), e)
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    }
  } //end of store extend validity 

  val storeInfoList = (stInfoEnty: StoreInfoEntity) => STMPanelEntity(stInfoEnty.stNr,
    stInfoEnty.stName,
    stInfoEnty.stHierLfd,
    true,
    false,
    false,
    false,
    0,
    nextDate,
    infiniteUtilDate)

  val getAllStoreRecords = """ select t.EKSG, t.HIER_LFD, t.TOUR1, t.TOUR2, t.TOUR3, t.TOUR4, t.ID, t.gueltig_ab, t.gueltig_bis
from zb_store_tour t where t.EKSG = ? AND ? between t.gueltig_ab and t.gueltig_bis"""

  val instertStoreIds = """insert into zb_store_tour(ID, EKSG, HIER_LFD, TOUR1, TOUR2, TOUR3, TOUR4, ERST_PERS_NR, ERST_DAT, AEND_PERS_NR, LETZ_AEND_DAT,GUELTIG_AB,GUELTIG_BIS)
values(tour_seq_id.nextval,?,?,?,?,?,?,?,?,?,?,trunc(sysdate+1),?) """

  val updateStoreQuery = """  update zb_store_tour t
   set t.TOUR1 = ?,
       t.TOUR2 = ?,
       t.TOUR3 = ?,
       t.TOUR4 = ?,
       t.AEND_PERS_NR = ?,
       t.LETZ_AEND_DAT = ?,
       gueltig_ab=?,
       gueltig_bis=? 
  where 1 = 1 
       and t.ID = ?
       and t.EKSG  = ?
       and t.HIER_LFD = ? """

  val deleteStoreQry = """ DELETE from zb_store_tour where EKSG=? and  HIER_LFD=?  """

  val extendStrQuery = """  update zb_store_tour st 
                            set st.gueltig_bis = ? ,
                                st.aend_pers_nr =? , 
                                st.letz_aend_dat= ?  
                              where 1 = 1 
                              AND st.ID= ? 
                              AND st.EKSG= ? 
                              AND st.HIER_LFD= ?"""

  val getStoreWishRecords = """ SELECT DISTINCT a.markt_best_temp_xd_id, eksg, hier_lfd, b.subsys_art_nr, soll_menge, soll_menge_2,
                                  soll_menge_3, soll_menge_4
                                  FROM zb_t_markt_best_temp_xd a, zb_t_markt_best_temp_art_xd b
                                  WHERE TRUNC (a.bestell_dat) > TRUNC (SYSDATE)
                                  AND a.markt_best_temp_xd_id = b.markt_best_temp_xd_id
                                  and A.EKSG=? """

  val updateStQtyWishes = """ update zb_t_markt_best_temp_art_xd b
   set b.soll_menge=?,
       b.soll_menge_2=?,
       b.soll_menge_3=?,
       b.soll_menge_4=?,
       b.aend_pers_nr=?,
       b.letz_aend_dat=sysdate
 where b.markt_best_temp_xd_id in
      (select a.markt_best_temp_xd_id from zb_t_markt_best_temp_xd a
        where TRUNC (a.bestell_dat) > TRUNC (SYSDATE)
          and a.hier_lfd =?
          and a.eksg=?)
   and b.subsys_art_nr =?
   and b.markt_best_temp_xd_id =? """

  val DeletePreviousDayStores = """delete zb_store_tour
                  where gueltig_bis<trunc(sysdate)
                        and eksg=?
                        and hier_lfd=? """
}