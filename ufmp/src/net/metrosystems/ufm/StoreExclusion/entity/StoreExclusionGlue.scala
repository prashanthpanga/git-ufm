package net.metrosystems.ufm.StoreExclusion.entity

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
import net.metrosystems.base.util.DateUtil._
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.common.masterdata.StoreInfoGlue

@serializable
class StoreExclusionGlue(userID: String) extends DBGlue[StoreMaintEntity] {

  def defaultMapping = (rs: ResultSet) => StoreMaintEntity(

    Option(rs.getInt("bkz")),
    rs.getString("bkz_desc"),
    Option(rs.getInt("hier_lfd")),
    rs.getBoolean("isClosed"))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: StoreMaintEntity) = {}
  def update(entity: StoreMaintEntity) = {}
  def loadAll = _load("", Nil)

  val trimmedUserId = UFMUtils.trim(userID, 12)


  def loadAllStores(): ListBuffer[StoreMaintEntity] = {
    var grpStores = HashMap[Int, StoreMaintEntity]()
    var dbStores: ListBuffer[StoreMaintEntity] = new ListBuffer

    val con = RootApp.datasource.getConnection()
    try {

      val storeMD = new StoreInfoGlue().getAllStoresInfoMap()
      storeMD.foreach(ele => grpStores += (ele._2.stNr -> StoreMaintEntity(Option(ele._2.stNr), ele._2.stName, Option(ele._2.stHierLfd)))) // end of foreach

      val st = con.createStatement()
      var rs = st.executeQuery("SELECT  bkz bkz, bkz_bez bkz_desc, hier_lfd hierlfd, is_closed  isClosed , EXCLUDE_STORE_EXP  FROM zb_bkz_maintenance where trunc(sysdate+1) between gueltig_ab and gueltig_bis")

      while (rs.next) {
        if (grpStores.contains(rs.getInt("bkz"))) {
          val x = grpStores.get(rs.getInt("bkz")).get
          x.isClosed = rs.getBoolean("isClosed"); 
          x.isClosedForStoreExport = rs.getBoolean("EXCLUDE_STORE_EXP");
        }

      }

    } catch {
      case sqlE: SQLException => {
         log.error("insertOrUpdateStoreList  is failed in store exclusion glue ", sqlE)
        log.error(sqlE.getMessage(), sqlE)
        throw sqlE
      }
      case e: Throwable => {
         log.error("insertOrUpdateStoreList  is failed in store exclusion glue ", e)
        log.error(e.getMessage(), e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } 

    ListBuffer().++=(grpStores.values)
  } //en of loadAllStores 

  def insertOrUpdateStoreList(entyList: ListBuffer[StoreMaintEntity]): Int = {
    log.info("insertOrUpdateStoreList() method called...")
    var result = 0
    val con = RootApp.datasource.getConnection()
    try {
      con.setAutoCommit(false)
      entyList.foreach(enty => {

        var ftlist = getStoreRecords(enty.bkz.get, con)
        var flag = false
        
        if (ftlist.isEmpty || ftlist.size == 0)
          result = insertStore(enty, con)
        else {
          ftlist.foreach { ele =>
            if (ele.ValidFrom.compareTo(today) > 0) {
              deleteStore(ele.id, con)    //deleting future valid records
            } else if (ele.ValidFrom.compareTo(today) <= 0) {
              if(ele.ValidFrom.compareTo(today) <= 0 && ele.validTill.compareTo(today)==0 && ele.isClosed.equals(enty.isClosed)){
                  extendStoreValidity(ele,enty, con)  //extending validity to avoid duplicate records in case of multiple actions performed
                  flag=true
              }
                else
                  UpdateStore(ele, con)
            }

          }
          if(!flag)
          result = insertStore(enty, con) // inserting a new record
        }
       
      })
      con.commit()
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

  def getStoreRecords(bkz: Int, con: Connection): ListBuffer[StoreFlatEntity] = {

    log.debug(" getStoreRecords() called... ")
    var stlist = HashMap[Int, StoreFlatEntity]()
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(getStrQuery)
      pstmt.setInt(1, bkz) //bkz

      var rs = pstmt.executeQuery()

      while (rs.next) {

        stlist += (rs.getInt("stId") -> StoreFlatEntity(rs.getInt("stId"), Option(rs.getInt("bkz")), rs.getString("bkz_desc"), Option(rs.getInt("hierlfd")), rs.getBoolean("isClosed"),rs.getBoolean("EXCLUDE_STORE_EXP"), rs.getDate("validFrom"), rs.getDate("validTill")))

      }

    } catch {
      case sqlE: SQLException => {
        log.error("getStoreRecords  is failed ", sqlE)
        log.error(sqlE.getMessage(), sqlE)

        throw sqlE
      }
      case e: Throwable => {
        log.error("getStoreRecords  is failed ", e)
        log.error(e.getMessage(), e)

        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }

    ListBuffer().++=(stlist.values)
    
  }

  def deleteStore(id: Int, con: Connection): (Int) = {
    var result = 0
    var pstmt: PreparedStatement = null

    try {

      pstmt = con.prepareStatement(deleteStoreQry)
      pstmt.setInt(1, id)

      result = pstmt.executeUpdate()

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
  
  def insertStore(enty: StoreMaintEntity, con: Connection): (Int) = {
    log.debug(" insertStore() called... ")
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      //get projektartikel_xd_id sequence Id
      log.debug(" insertStore_Query => " + insertStore_Query)
      pstmt = con.prepareStatement(insertStore_Query)

      pstmt.setInt(1, enty.bkz.get) //bkz
      pstmt.setString(2, enty.bkz_desc) //info
      pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date())) //creation date
      pstmt.setString(4, trimmedUserId) //modified user
      pstmt.setInt(5, enty.hier_lfd.get)
      pstmt.setBoolean(6, enty.isClosed)
      pstmt.setBoolean(7, enty.isClosedForStoreExport)
      pstmt.setDate(8, DateUtil.toSqlDate(MAX_DATE))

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

  def extendStoreValidity(entity: StoreFlatEntity, mainEnty : StoreMaintEntity, con: Connection) = {
    log.debug(" extendStoreValidity method called... ")
    var pstmt: PreparedStatement = null
    var result = 0
    try {
      pstmt = con.prepareStatement(extendStrQuery)
      log.debug("   extendStoreValidity  => " + extendStrQuery)

       pstmt.setDate(1, DateUtil.toSqlDate(MAX_DATE))
      pstmt.setString(2, trimmedUserId)
      pstmt.setBoolean(3, mainEnty.isClosedForStoreExport)
      pstmt.setLong(4, entity.id)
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
    } //end of finally
    result
  } //end of extendStoreValidity
  
  /** Updating Project Article in zb_projektartikel_xd table */
  def UpdateStore(entity: StoreFlatEntity, con: Connection) = {
    log.debug(" UpdateStore method called... ")
    var pstmt: PreparedStatement = null
    var result = 0
    try {
      pstmt = con.prepareStatement(UpdateStrQuery)
      log.debug("   UpdateStrQuery  => " + UpdateStrQuery)

      pstmt.setString(1, trimmedUserId)
      pstmt.setLong(2, entity.id)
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

  val insertStore_Query = """
             insert into zb_bkz_maintenance (bkz_id, bkz, bkz_bez , erst_dat , aend_pers_nr , hier_lfd , is_closed,EXCLUDE_STORE_EXP, gueltig_ab , gueltig_bis,letz_aend_dat)
values (ZB2_SEQ.nextval , ? ,? ,? ,? ,? ,? ,?, trunc(sysdate+1), ?,sysdate) """

  val UpdateStrQuery = """  update zb_bkz_maintenance set gueltig_bis = trunc(sysdate) , aend_pers_nr =? , letz_aend_dat= sysdate where  bkz_id= ? """

  val getStrQuery = """  select bkz_id stId, bkz bkz, bkz_bez bkz_desc, hier_lfd hierlfd, is_closed  isClosed, EXCLUDE_STORE_EXP , gueltig_ab validFrom, gueltig_bis validTill from  zb_bkz_maintenance  where  bkz= ? and trunc(gueltig_bis) >= trunc(sysdate)  """

  val deleteStoreQry = """ DELETE from zb_bkz_maintenance where bkz_id=? """
  
  val extendStrQuery = """  update zb_bkz_maintenance set gueltig_bis = ? , aend_pers_nr =? , letz_aend_dat= sysdate , EXCLUDE_STORE_EXP =? where  bkz_id= ? """
  
  
}