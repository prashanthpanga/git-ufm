package net.metrosystems.ufm.supplierassignment.entity

import java.sql.CallableStatement
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import scala.annotation.serializable
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import scala.math.BigDecimal.double2bigDecimal
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArtDCStoreTreeEntity
import net.metrosystems.ufm.common.util.MRPUtils
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.common.util.BUBPUtilGlue
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import net.metrosystems.ufm.dsd.entity.DSDOrdEntity
import net.metrosystems.ufm.dsd.entity.DSDOrdGlue
import net.metrosystems.ufm.dsd.entity.DSDOrdSelFilterEntity
import net.metrosystems.ufm.suppliercommunication.email.Message
import net.metrosystems.base.util.DateUtil.toSqlDate
import java.math.BigDecimal
import java.util.Date



@serializable
class SACUDGlue(filterEnty: SASelFilterEntity) extends DBGlue[SAFlatEntity] {

  def defaultMapping = (rs: ResultSet) => {
    new SAFlatEntity(rs.getString("ordType"), rs.getString("salesType"),
      rs.getInt("art"), rs.getInt("var"), rs.getInt("gebi"), rs.getInt("subSys"),
      rs.getFloat("dcMoq"), rs.getBoolean("dcOrdFactaddor"), rs.getInt("dcNo"), rs.getLong("ordNo"), rs.getString("expMdls"), rs.getString("expStore"), rs.getDate("ordDate"), rs.getDate("delDate"), rs.getInt("suppNo"),
      rs.getFloat("soll_menge_1"), // rs.getFloat("soll_menge_2"), rs.getFloat("soll_menge_3"), rs.getFloat("soll_menge_4"),
      rs.getFloat("akt_menge_1"), //rs.getFloat("akt_menge_2"), rs.getFloat("akt_menge_3"), rs.getFloat("akt_menge_4"), 
      rs.getInt("projArtId"), rs.getLong("stOrdNr1"), rs.getLong("stOrdPosNr1"), rs.getInt("stHierLfd"), rs.getInt("sid"), rs.getString("stName"),
      rs.getLong("tid"), rs.getLong("tid_lief"), rs.getString("dsdRef"))
  } // end of  defaultMapping() 

  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head

  def save() = {}
  def save(entitiy: SAFlatEntity) = {}
  def update(entity: SAFlatEntity) = {}

  val dcMD = RootApp.proxyMD.getDCInfoMap()
  lazy val proSlID = getProSlId
  var utilGlue: Option[SAUtilGlue] = None
  val bubpUtilGlue = new BUBPUtilGlue() //UFM-457
  
  /**
   * To do the data sync operation of a given list of articles
   */
  def doSync4ArtLevel(articleList: ListBuffer[SAArticleEntity]): Int = {
    var retResult = 0
    val con = RootApp.datasource.getConnection()
    try {
      /** To maintain the sync operation of a save in a single transaction */
      con.setAutoCommit(false)
      retResult = updateSAEntities(articleList, con)
      /** Commit the total transaction */
      con.commit()
    } catch {
      case sqlE: SQLException => {
        retResult = -1
        log.error("doSync4ArtLevel operation is failed for SA")
        con.rollback()
        throw sqlE
      }
      case e: Exception => {
        retResult = -1
        log.error("Data sync operation of Articles is failed for SA")
        con.rollback()
        throw e
      }
    } finally {
      /** do finally operations */
      if (con != null) con.close()
    } //end of try
    retResult
  } //end of doSync

  /**Update the SA article information*/
  def updateSAEntities(articleList: ListBuffer[SAArticleEntity], con: Connection): Int = {
    var result = 0
    try {
      if (!articleList.isEmpty) {
        //ufm-449
     val ibc_kz_CheckList= articleList.filter(ele=>ele.isIBCChanged)   
     if(!ibc_kz_CheckList.isEmpty){
      val noOfRecords= updateIBC(ibc_kz_CheckList,con)
       log.debug("number of records updated for IBC flag : " + noOfRecords)      
     }   
   articleList.filter(ele => ele.getChangeType == StateChangeType.UPDATE || ele.getPriceChangeType == StateChangeType.UPDATE).foreach(artEnty => {
          artEnty.dcList.filter(_.getChangeType == StateChangeType.UPDATE).foreach(dcEnty => {
            dcEnty.stores.filter(_.getChangeType == StateChangeType.UPDATE).foreach(stEnty => {

              val suplist = stEnty.supplierList.filter(ele => ele.getChangeType == StateChangeType.UPDATE)
              val stockUpdlist = stEnty.stockList.filter(_.getChangeType == StateChangeType.UPDATE)
              val stockAddlist = stEnty.stockList.filter(_.getChangeType == StateChangeType.ADD)

              if (!stockAddlist.isEmpty) addNewStockOrders(stockAddlist, artEnty, stEnty, dcEnty, con)
              if (!suplist.isEmpty) result = updateOrderQty(suplist, artEnty.proArtId, con)
              if (!stockUpdlist.isEmpty) result = updateOrderQty(stockUpdlist, artEnty.proArtId, con)
            })
            val dcStockList = dcEnty.stockList.filter(ele => (ele.getChangeType == StateChangeType.UPDATE | ele.getChangeType == StateChangeType.ADD))
            val fixedChangedList = dcEnty.stores.filter(_.isStFixedChange)

            /* To update the remaining quantity for both existing and newly added order */
            if (dcStockList.size > 0) updateRemQty(dcStockList, artEnty.proArtId, con)
            if (fixedChangedList.size > 0) updateStoreFixedValue(fixedChangedList, artEnty.proArtId, con)
            /*** Need to Change verteil_kz in zb_bkz_verteilung for store **/
          })

          artEnty.supplierList.filter(ele => (ele.getChangeType == StateChangeType.UPDATE || artEnty.getChangeType == StateChangeType.UPDATE) && ele._is_Bubp_Chng).foreach(supEnty => {
            /**If multiple DC's exists, then price should be updated for each DC */
            artEnty.dcList.foreach(dcEle => {
              val suppOption = dcEle.supplierList.filter(_.supplierNo == supEnty.supplierNo).headOption
              /* To update the BUBP  in euros for the existing order */
              suppOption match {
                case Some(x) => result = updateBUBP(supEnty, artEnty, con, suppOption.get.tid_lief)
                case _ =>
                /**Nothing*/
              }

            })

          })
        })
        
        
        
      }
    } catch {
      case sqlE: SQLException => {
        log.error("updateSAEntities operation is failed for SA ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateSAEntities operation is failed for SA ")
        result = -1
        throw e
      }
    }
    result
  } //end of saveSupplierAssignments

  /**SA save operation at store level*/
  def doSync4StoreLevel(artEnty: SAArticleEntity): Int = {
    var retResult = 0
    val con = RootApp.datasource.getConnection()
    val artList = ListBuffer[SAArticleEntity]().+=(artEnty)
    try {
      /** To maintain the sync operation of a save in a single transaction */
      con.setAutoCommit(false)
      retResult = updateSAEntities(artList, con)
      /** Commit the total transaction */
      con.commit()
    } catch {
      case sqlE: SQLException => {
        retResult = -1
        log.error("doSync4StoreLevel operation is failed for SA")
        con.rollback()
        throw sqlE
      }
      case e: Exception => {
        retResult = -1
        log.error("doSync4StoreLevel operation of store is failed for SA")
        con.rollback()
        throw e
      }
    } finally {
      /** do finally operations */
      if (con != null) con.close()
    } //end of try
    retResult
  } //end of doSync4StoreLevel

  /**Supplier delete operation either at article/DC level*/
  def doDeleteSuplr(suplTid: Long, supNo: Int, proArtId: Int, artilceEnty: SAArticleEntity = null, saDCEnty: SADCEntity = null): Int = {
    var retResult = 0
    val suplrTidslist = ListBuffer[Long]()
    val con = RootApp.datasource.getConnection()
    val storesList = ListBuffer[SAStoreEntity]()
    try {
      /** To maintain the delete operation of a supplier in a single transaction */
      con.setAutoCommit(false)
      utilGlue = Some(new SAUtilGlue(con))
      val paxdSupList = utilGlue.get.getPaxdSupplierList()
      if (artilceEnty != null) {
        artilceEnty.dcList.foreach(dcEnty => {
          filterEnty.storesWithQuant.booleanValue match {
            case true =>
              storesList.++=(dcEnty.dbStores); storesList.++=(dcEnty.stores)
            case _ => storesList.++=(dcEnty.stores)
          }
          if (!suplrTidslist.isEmpty) suplrTidslist.clear
          if (paxdSupList.contains(supNo) || (filterEnty.assortType ==RootAppConstants.BBXDDSD)) {
            getOrderbySuplr(supNo, dcEnty.dcNo, con).foreach(suplele => {
              suplrTidslist.+=(suplele._2)
            })
          } else dcEnty.supplierList.foreach(ele => { if (ele.supplierNo == supNo) suplrTidslist.+=(ele.tid_lief) })
          if(suplrTidslist.size > 0) retResult = delSuplr(suplrTidslist, proArtId, storesList, con)
        })
      } else if (saDCEnty != null) {
        filterEnty.storesWithQuant.booleanValue match {
          case true =>
            storesList.++=(saDCEnty.dbStores); storesList.++=(saDCEnty.stores)
          case _ => storesList.++=(saDCEnty.stores)
        }
        if (paxdSupList.contains(supNo)) {
          getOrderbySuplr(supNo, saDCEnty.dcNo, con).foreach(suplele => {
            suplrTidslist.+=(suplele._2)
          })
          if(suplrTidslist.size > 0) retResult = delSuplr(suplrTidslist, proArtId, storesList, con)
        } else retResult = delSuplr(suplrTidslist.+=(suplTid), proArtId, storesList, con)
      }
      /** Commit the total transaction */
      con.commit()
    } catch {
      case sqlE: SQLException => {
        retResult = -1
        log.error("doDeleteSuplr operation is failed for SA")
        con.rollback()
        throw sqlE
      }
      case e: Exception => {
        retResult = -1
        log.error("doDeleteSuplr operation of store is failed for SA")
        con.rollback()
        throw e
      }
    } finally {
      /** do finally operations */
      if (utilGlue != None) utilGlue.get.closeStatements; utilGlue = None
      if (con != null) con.close()
    } //end of try
    retResult
  } //end of doDeleteSuplr

  /**Supplier delete operation either at article/DC level*/
  def delSuplr(suplTid: ListBuffer[Long], proArtId: Int, stores: ListBuffer[SAStoreEntity], con: Connection): Int = {
    var retResult = 0
    try {
      /** Operation To Delete the Order Price Information for the supplier */
      retResult = delPriceDtls(suplTid, proArtId, con)
      stores.foreach(stEle => {
        val ordersInfo = getNoOfOrdersExists(con, stEle.tid, proArtId) //after store import redesign uncomment this method
        //val ordersInfo = getLagacyOrdersExists(con, stEle.tid, proArtId, suplTid)
        /**If any Orders Exists then directly insert new records otherwise need to fill tid_lief in zb_bkz_verteilung for store and article combination*/
        if (retResult > 0 && !ordersInfo.isEmpty && ordersInfo.size == 1) retResult = updateSuplrDelDistDtls(suplTid, stEle.tid, proArtId, con)
        /** Operation To Delete the Order Distribution Information for the supplier */
        // if (retResult > 0 && !ordersInfo.isEmpty &&  ordersInfo.size  > 1) after store import  redesign need to uncomment the condition
        else if (retResult > 0 && !ordersInfo.isEmpty && ordersInfo.size > 1) retResult = delDistDtls(stEle.tid, suplTid, proArtId, con)
      })
    } catch {
      case sqlE: SQLException => {
        retResult = -1
        log.error("delSuplr operation is failed for SA")
        throw sqlE
      }
      case e: Exception => {
        retResult = -1
        log.error("delSuplr operation is failed for SA")
        throw e
      }
    } finally {
      /** do finally operations */
    } //end of try
    retResult
  } //end of delSuplr

  /**To Delete Price details from zb_lief_bestellung */
  def delPriceDtls(suplTid: ListBuffer[Long], proArtId: Int, con: Connection): Int = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(delPriceQry)
    try {
      log.debug("deleting Price Dtls for the selected suppliers: " + suplTid)
      /**  Delete the Price Information for the each supplier */
      suplTid.foreach(suplEle => {
        pstmt.setLong(1, suplEle) //tid
        pstmt.setInt(2, proArtId) //Project Art ID
        pstmt.addBatch()
      })
      pstmt.executeBatch()
      result = 1
    } catch {
      case sqlE: SQLException => {
        log.error("delPriceDtls operation is failed for SA")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("delPriceDtls operation is failed for SA")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of delPriceDtls

  /**To Delete Store Distribution details from zb_bkz_verteilung */
  def delDistDtls_RA(strTid: Long, suplTid: ListBuffer[Long], proArtId: Int, con: Connection): Int = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(delDistQry)
    try {
      log.debug("deleting Distribution Dtls for the selected suppliers: " + suplTid)
      /**  Delete the Distribution Information for the each supplier */
      suplTid.foreach(suplEle => {
        pstmt.setLong(1, strTid) //tid
        pstmt.setLong(2, suplEle) //tid_lief
        pstmt.setInt(3, proArtId) //Project Art ID
        pstmt.addBatch()
      })
      pstmt.executeBatch()
      result = 1
    } catch {
      case sqlE: SQLException => {
        log.error("delDistDtls_RA operation is failed for SA")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("delDistDtls_RA operation is failed for SA")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of delDistDtls

  /**To Delete Store Distribution details from zb_bkz_verteilung */
  def delDistDtls(strTid: Long, suplTid: ListBuffer[Long], proArtId: Int, con: Connection): Int = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(delDistQry)
    try {
      log.debug("deleting Distribution Dtls for the selected suppliers: " + suplTid)
      /**  Delete the Distribution Information for the each supplier */
      suplTid.foreach(suplEle => {
        pstmt.setLong(1, strTid) //tid
        pstmt.setLong(2, suplEle) //tid_lief
        pstmt.setInt(3, proArtId) //Project Art ID
        pstmt.addBatch()
      })
      pstmt.executeBatch()
      result = 1
    } catch {
      case sqlE: SQLException => {
        log.error("delDistDtls operation is failed for SA")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("delDistDtls operation is failed for SA")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of delDistDtls

  /** Operation to Update Distribution Details Information when supplier order is deleted  */

  def updateSuplrDelDistDtls(suplTidList: ListBuffer[Long], strTid: Long, proArtId: Int, con: Connection): Int = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(updateDistQry4Del.trim())
    try {
      log.debug("update distribution details for the selected supplier:" + updateDistQry4Del)
      suplTidList.foreach(suplTid => {
        pstmt.setNull(1, java.sql.Types.INTEGER)
        pstmt.setInt(2, 0)
        pstmt.setInt(3, 0)
        pstmt.setInt(4, 0)
        pstmt.setInt(5, 0)
        pstmt.setNull(6, java.sql.Types.INTEGER) //export_nummer need to know about this 0
        pstmt.setString(7, null) //STATUS_EXPORT_STORE status
        pstmt.setString(8, null) //STATUS_EXPORT_MDLS status
        // pstmt.setString(9, UFMUtils.trim(filterEnty.userID, 12))
        pstmt.setString(9, UFMUtils.trim(filterEnty.userID, 12))
        //Re design end
        pstmt.setLong(10, strTid)
        pstmt.setInt(11, proArtId)
        pstmt.setLong(12, suplTid)
        pstmt.addBatch()
      })
      pstmt.executeBatch()
      result = 1
    } catch {
      case sqlE: SQLException => {
        log.error("updateSuplrDelDistDtls operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateSuplrDelDistDtls operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of updateSuplrDelDistDtls

  /**To Delete Stock Distribution details from zb_bkz_verteilung */
  def delStockDistDtls(suplTid: Long, stores: ListBuffer[SAStoreEntity], proArtId: Int, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      log.debug("deleting Distribution Dtls for the selected Stock order: " + suplTid)
      stores.foreach(store => {
        val ordersInfo = getNoOfOrdersExists(con, store.tid, proArtId)
        /**If any Orders Exists then directly insert new records otherwise need to fill tid_lief in zb_bkz_verteilung for store and article combination*/
        if (!ordersInfo.isEmpty && ordersInfo.size > 1) {
          pstmt = con.prepareStatement(delStockDistQry)
          /**  Delete the Stock Distribution Information for the each store */
          pstmt.setLong(1, store.tid) //tid
          pstmt.setLong(2, suplTid) //tid_lief
          pstmt.setInt(3, proArtId) //Project Art ID	
          pstmt.executeUpdate()
        } else if (!ordersInfo.isEmpty && ordersInfo.size == 1) {
          updateStockDelDistDtls(suplTid, store.tid, proArtId, con)
        }
      })
      result = 1
    } catch {
      case sqlE: SQLException => {
        log.error("delDistDtls operation is failed for SA")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("delDistDtls operation is failed for SA")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of delDistDtls

  /** Operation to Update Distribution Details Information when stock order is deleted  */

  def updateStockDelDistDtls(orderTid: Long, storeTid: Long, proArtId: Int, con: Connection): Int = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(updateDistQry4Del.trim())
    try {
      log.debug("update distribution details for the selected Stock order:" + updateDistQry4Del)
      pstmt.setNull(1, java.sql.Types.INTEGER)
      pstmt.setInt(2, 0)
      pstmt.setInt(3, 0)
      pstmt.setInt(4, 0)
      pstmt.setInt(5, 0)
      pstmt.setNull(6, java.sql.Types.INTEGER) //export_nummer need to know about this 0
      pstmt.setString(7, null) //STATUS_EXPORT_STORE status
      pstmt.setString(8, null) //STATUS_EXPORT_MDLS status
      pstmt.setString(9, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setLong(10, storeTid)
      pstmt.setInt(11, proArtId)
      pstmt.setLong(12, orderTid)
      pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("updateStockDistDtls operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateStockDistDtls operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of updateDistDtls

  /**Supplier add operation at Article/DC level*/
  def addSuplr(selSupEntities: ListBuffer[SASuppSrchRsltEntity], artilceEnty: SAArticleEntity, saDcEnty: SADCEntity = null): Int = {
    var result = 0
    var artEntity = new ListBuffer[SAArticleEntity]()
    val con = RootApp.datasource.getConnection()
    con.setAutoCommit(false)
    try {
      /** To maintain the add supplier operation in a single transaction */
      selSupEntities.foreach(supEnty => {
        if (saDcEnty == null) artilceEnty.dcList.foreach(dcEnty => {
          /** Prepare Orders for add supplier operation at Article Level */
          log.debug("add supplier operation called at Artilce Level to add supplier "+supEnty.supNo +"  for the article:" + artilceEnty.artNr)
          artEntity += artilceEnty
          if(RootApp.considerMRP)
          new MRPUtils().setBBXDORDMRPBUBPVATGST4ArtList(artEntity, supEnty.supNo, dcEnty.dcNo, DateUtil.toUtilDate(DateUtil.toSqlDate(filterEnty.deliveryDaySID)), false, con)
          prepareOrderForSuppliers(artilceEnty, dcEnty, supEnty.supNo, con)
        })
        
        
        /** Prepare Orders for add supplier operation at DC Level */
        else {
          log.debug("add supplier operation called at DC Level to add supplier "+supEnty.supNo +"  for the article:" + artilceEnty.artNr +" and for DC "+saDcEnty.dcNo)
          if(RootApp.considerMRP)
          new MRPUtils().setBBXDORDMRPBUBPVATGST4ArtList(artEntity, supEnty.supNo, saDcEnty.dcNo, DateUtil.toUtilDate(DateUtil.toSqlDate(filterEnty.deliveryDaySID)), false, con)
          prepareOrderForSuppliers(artilceEnty, saDcEnty, supEnty.supNo, con)}
      })
      /** Commit the total transaction */
     con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("addSuplr operation is failed for SA ")
        result = -1
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("addSuplr operation is failed for SA ")
        result = -1
        con.rollback()
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of finally
    result
  } //end of addSuplr

  /**Prepare Order for suplier at Article/DC level*/
  def prepareOrderForSuppliers(articleEntity: SAArticleEntity, saDcEntity: SADCEntity, supNr: Int, con: Connection, isBBXDDSD:Boolean=false) = {
    var result = 0
    try {
      val storesList = ListBuffer[SAStoreEntity]()
      filterEnty.storesWithQuant.booleanValue match {
        case true =>
          storesList.++=(saDcEntity.dbStores); storesList.++=(saDcEntity.stores)
        case _ => storesList.++=(saDcEntity.stores)
      }
      utilGlue = Some(new SAUtilGlue(con))
      val paxdSupList = utilGlue.get.getPaxdSupplierList()
      /** Check the Orders Information for the supplier  */
      result = paxdSupList.contains(supNr) || (filterEnty.assortType ==RootAppConstants.BBXDDSD || isBBXDDSD) match {
        case true => getPaxdOrders(supNr, articleEntity, saDcEntity.dcNo, storesList, con)
        case false => getOrderbyNewSuplr(supNr, articleEntity, saDcEntity.dcNo, storesList, con)
      }
        /** Update the Store Orders Distribution Information for the articles  */
        storesList.foreach(stEle => {
          val ordersInfo = getExistingOrdersList(con, stEle.tid, articleEntity.proArtId, stEle.id)
          /**If No Orders Exists then directly insert new records otherwise need to fill tid_lief in zb_bkz_verteilung for store and article combination*/
          if (ordersInfo.contains(stEle.id)) {
            val supEnty = SAOrderEntity(); supEnty.tid_=(stEle.tid); supEnty.tid_lief_=(stEle.id)
            updateOrderQty(ListBuffer(supEnty), articleEntity.proArtId, con)
          } else if (ordersInfo.contains(0)) updateDistDtls(stEle, articleEntity.proArtId, con)
          else insertDistDtls(stEle, articleEntity, saDcEntity.dcMoq, saDcEntity.dcOrderFactor, con)

        })
    } catch {
      case sqlE: SQLException => {
        log.error("prepareSuplrOrders operation is failed for SA ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("prepareSuplrOrders operation is failed for SA ")
        result = -1
        throw e
      }
    } finally {
      if (utilGlue != None) utilGlue.get.closeStatements; utilGlue = None
    } //end of finally
  } //end of prepareSuplrOrders

  /** Operation to Check the Orders Information for the supplier  */
  def getOrderbySuplr(suppNo: Int, dcNo: Int, con: Connection) = {
    val resultOrdList = ListBuffer[(Long, Long)]()
    val pstmt: PreparedStatement = con.prepareStatement(getSuppQry)
    try {
      if (suppNo != 0) {
        log.debug("Getting OrderNos for the selected Supplier:" + suppNo)
        pstmt.setDate(1, DateUtil.toSqlDate(filterEnty.orderDay)) //OrderDay
        pstmt.setDate(2, DateUtil.toSqlDate(filterEnty.deliveryDaySID)) //DeliveryDay
        pstmt.setInt(3, filterEnty.projektID) //ProjectID
        pstmt.setInt(4, suppNo) //supplierNo
        pstmt.setInt(5, dcNo) //DcNo 
        pstmt.setString(6, RootAppConstants.BBSU_TYP) //OrderType

        val rs = pstmt.executeQuery()
        while (rs.next()) {
          resultOrdList.+=((rs.getLong("ordNo"), rs.getLong("tid")))
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getOrderbySuplr operation is failed for SA articles")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getOrderbySuplr operation is failed for SA articles")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    resultOrdList
  } //end of getOrderbySuplr

  /** Operation to Check the Orders Information for the supplier  */
  def getOrderbyNewSuplr(suppNo: Int, articleEntity: SAArticleEntity, dcNo: Int, storesList: ListBuffer[SAStoreEntity], con: Connection): Int = {
    val resultOrdList = ListBuffer[(Long, Long)]()
    var pstmt = con.prepareStatement(getSuppQry)
    var result = 0
    try {
      if (suppNo != 0) {
        log.debug("Getting OrderNos for the selected Supplier:" + suppNo)
        pstmt.setDate(1, DateUtil.toSqlDate(filterEnty.orderDay)) //OrderDay
        pstmt.setDate(2, DateUtil.toSqlDate(filterEnty.deliveryDaySID)) //DeliveryDay
        pstmt.setInt(3, filterEnty.projektID) //ProjectID
        pstmt.setInt(4, suppNo) //supplierNo
        pstmt.setInt(5, dcNo) //DcNo
        pstmt.setString(6, RootAppConstants.BBSU_TYP) //OrderType
        val rs = pstmt.executeQuery()
        while (rs.next()) {
          resultOrdList.+=((rs.getLong("ordNo"), rs.getLong("tid")))
          storesList.foreach(_.id = rs.getInt("tid"))
        }
        if (resultOrdList.isEmpty) insertNewOrdForSuplr(storesList, dcNo, suppNo, con)
        
        /** Insert the Price Orders Information for the suppliers  */
        var art2insert = storesList.head  /** only 1 entry needed in zb_lief_bestellung   **/
          
        pstmt = con.prepareStatement(artQry)
        pstmt.setInt(1, art2insert.id) //tid
        pstmt.setInt(2, articleEntity.artNr) //artNr
        pstmt.setInt(3, articleEntity.varNr) //varNr
        pstmt.setInt(4, articleEntity.gebiNr) //gebiNr
        val rs1 = pstmt.executeQuery()
        if(!rs1.next())
        result = insertPriceDtls(ListBuffer[SAStoreEntity]().+=(storesList.head), articleEntity, con)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getOrderbyNewSuplr operation is failed for SA articles")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getOrderbyNewSuplr operation is failed for SA articles")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of getOrderbyNewSuplr

  def getPaxdOrders(suppNo: Int, articleEntity: SAArticleEntity, dcNo: Int, storesList: ListBuffer[SAStoreEntity], con: Connection): Int = {
    var result = 0
    try {
      storesList.foreach(stEle => getPaxdOrderbySuplr(suppNo, dcNo, stEle, con))
      /** Insert the Price Orders Information for the suppliers  */
      result = insertPriceDtls(storesList, articleEntity, con)
    } catch {
      case sqlE: SQLException => {
        log.error("getPaxdOrders operation is failed for SA articles")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getPaxdOrders operation is failed for SA articles")
        throw e
      }
    }
    result
  } //end of getPaxdOrders

  /** Operation to Check the Orders Information for the supplier  */
  def getPaxdOrderbySuplr(suppNo: Int, dcNo: Int, strEnty: SAStoreEntity, con: Connection) = {
    val resultList = ListBuffer[Int]()
    val pstmt = con.prepareStatement(getPaxdSuplrOrderNoQry)
    try {
      if (suppNo != 0) {
        log.debug("Getting OrderNos for the selected Supplier:" + suppNo)
        pstmt.setDate(1, DateUtil.toSqlDate(filterEnty.orderDay)) //OrderDay
        pstmt.setDate(2, DateUtil.toSqlDate(filterEnty.deliveryDaySID)) //DeliveryDay
        pstmt.setInt(3, filterEnty.projektID) //ProjectID
        pstmt.setString(4, filterEnty.cutOffTime) //cutOffTime
        pstmt.setInt(5, suppNo) //supplierNo
        pstmt.setInt(6, dcNo) //DcNo
        pstmt.setInt(7, strEnty.storeHierLfd) //StrHierLfd
        val rs = pstmt.executeQuery()
        while (rs.next()) {
          resultList.+=(rs.getInt("tid"))
          strEnty.id = rs.getInt("tid")
        }
        if (resultList.isEmpty) insertNewOrdForPaxdSuplr(strEnty, dcNo, suppNo, con)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getPaxdOrderbySuplr operation is failed for SA articles")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getPaxdOrderbySuplr operation is failed for SA articles")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
  } //end of getPaxdOrderbySuplr

  /** Operation to Check the Store Orders Distribution Information prepared by AUTO  */
  def getStoreDisbforSelArticle(saDcEnty: SADCEntity, projArtId: Int, con: Connection) = {
    var OrdNums = ""
    val result = ListBuffer[String]()
    var rs: java.sql.ResultSet = null
    var pstmt: PreparedStatement = con.prepareStatement(getStoreDisbQry(OrdNums))
    try {
      if (projArtId != 0) {
        log.debug("Getting StoreDisbDtls for the selected article:" + projArtId)
        saDcEnty.stores.foreach(stEle => {
          OrdNums += (stEle.tid + ",")
        })
        if (OrdNums.size > 0) OrdNums = OrdNums.dropRight(1)
        pstmt = con.prepareStatement(getStoreDisbQry(OrdNums))
        pstmt.setInt(1, projArtId) //project Art ID
        rs = pstmt.executeQuery()
        while (rs.next()) {
          result.+=(rs.getString("tid"))
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getStoreDisbforSelArticle operation is failed for SA articles")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getStoreDisbforSelArticle operation is failed for SA articles")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of finally
    result
  } //end of getStoreDisbforSelArticle
  

  /** Operation to Prepare a New Orders Information for the PAXD Supplier  */

  def insertNewOrdForPaxdSuplr(stEnty: SAStoreEntity, dcNr: Int, suppNo: Int, con: Connection) = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(insertNewSuplrOrdQry)
    try {
      log.debug("inserting new order for the selected supplier : " + insertNewSuplrOrdQry)
      val tid = getTid(con)
      stEnty.id = tid
      //OrderNr generation has modified as part of 181000 BBXD_DSD assortment demand
      val orderNr = if(filterEnty.assortType== RootAppConstants.BBXDDSD) getNewOrderNumber(stEnty.storeHierLfd,dcNr: Int, suppNo: Int,filterEnty.projektID, con: Connection) 
      else getOrdNr(newOrdNrQuery, con)
      pstmt.setInt(1, tid)
      pstmt.setLong(2, orderNr)
      pstmt.setString(3, RootAppConstants.BBSU_TYP)
      pstmt.setDate(4, DateUtil.toSqlDate(filterEnty.orderDay))
      pstmt.setDate(5, DateUtil.toSqlDate(DateUtil.dateFormat.parse(filterEnty.deliveryDaySID)))
      pstmt.setInt(6, filterEnty.cutOffTime.toInt)
      pstmt.setLong(7, suppNo)
      pstmt.setInt(8, dcNr)
      pstmt.setString(9, "NEW")
      pstmt.setInt(10, filterEnty.projektID)
      pstmt.setString(11, "OPEN")
      pstmt.setString(12, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setString(13, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setString(15, stEnty.storeHierLfd.toString())

      filterEnty.storeGroupID.isDefined match {
        case true => pstmt.setString(14, filterEnty.storeGroupID.get.toString)
        case false => pstmt.setString(14, null)
      }

      pstmt.execute()
    } catch {
      case sqlE: SQLException => {
        log.error("insertNewOrdForSuplr operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertNewOrdForSuplr operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally

  } //end of insertNewOrdForPaxdSuplr

  /** Operation to Prepare a New Orders Information for the Supplier  */

  def insertNewOrdForSuplr(storeList: ListBuffer[SAStoreEntity], dcNr: Int, suppNo: Int, con: Connection) = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(insertNewSuplrOrdQry)
    try {
      log.debug("inserting new order for the selected supplier : " + insertNewSuplrOrdQry)
      val tid = getTid(con)
      val puar =  filterEnty.puar
      val eksg_xd_id = getEksg_xd_Id(puar,con)
      pstmt.setInt(1, tid)
      pstmt.setLong(2, getOrdNr(newOrdNrQuery, con))
      pstmt.setString(3, RootAppConstants.BBSU_TYP)
      pstmt.setDate(4, DateUtil.toSqlDate(filterEnty.orderDay))
      pstmt.setDate(5, DateUtil.toSqlDate(DateUtil.dateFormat.parse(filterEnty.deliveryDaySID)))
      pstmt.setInt(6, filterEnty.cutOffTime.toInt)
      pstmt.setLong(7, suppNo)
      pstmt.setInt(8, dcNr)
      pstmt.setString(9, "NEW")
      pstmt.setInt(10, filterEnty.projektID)
      pstmt.setString(11, "OPEN")
      pstmt.setString(12, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setString(13, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setString(15, null)
      pstmt.setInt(16, eksg_xd_id)

      filterEnty.storeGroupID.isDefined match {
        case true => pstmt.setString(14, filterEnty.storeGroupID.get.toString)
        case false => pstmt.setString(14, null)
      }

      pstmt.execute()
      storeList.foreach(_.id = tid)
    } catch {
      case sqlE: SQLException => {
        log.error("insertNewOrdForSuplr operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertNewOrdForSuplr operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally

  } //end of insertNewOrdForSuplr

  /**
   * Generate new order number
   */
  def getOrdNr(qry: String, con: Connection): Long = {
    var seq: Long = -1
    val pstmt: PreparedStatement = con.prepareStatement(qry)
    try {
      if (con != null) {
        var rs = pstmt.executeQuery()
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
      if (pstmt != null) pstmt.close()
    } //end of try
    seq
  } //end of getOrdNr

  /** Operation to Prepare Order Price Details Information for the Supplier  */

  def insertPriceDtls(storesList: ListBuffer[SAStoreEntity], artilceEnty: SAArticleEntity, con: Connection): Int = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(insertSuplrPriceQry)
    try {
      log.debug("inserting price details for the selected supplier :" + insertSuplrPriceQry)
      storesList.foreach(stEle => {
        pstmt.setInt(1, stEle.id)
        pstmt.setInt(2, artilceEnty.artNr)
        pstmt.setInt(3, artilceEnty.varNr)
        pstmt.setInt(4, artilceEnty.gebiNr)
        pstmt.setString(5, UFMUtils.trim(filterEnty.userID, 12))
        pstmt.setString(6, UFMUtils.trim(filterEnty.userID, 12))
        pstmt.setInt(7, artilceEnty.proArtId)
        pstmt.setFloat(8, artilceEnty.mrp) //mrp
        pstmt.setFloat(9, artilceEnty.vat) //vat
        pstmt.setInt(10, artilceEnty.EK_MWST)
        pstmt.setString(11, artilceEnty.hsn)
        pstmt.setFloat(12, artilceEnty.cGST)
        pstmt.setFloat(13, artilceEnty.sGST)
        pstmt.setFloat(14, artilceEnty.iGST)
        pstmt.setFloat(15, artilceEnty.cess)
        pstmt.addBatch()
      })
      pstmt.executeBatch()
      result = 1
    } catch {
      case sqlE: SQLException => {
        log.error("insertPriceDtls operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertPriceDtls operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of insertPriceDtls

  /** Operation to Prepare Order Distribution Details Information for the Normal Supplier/ PAXD Supplier  */

  def insertDistDtls(saStrEnty: SAStoreEntity, articleEnty: SAArticleEntity, dcMoq: Float, dcMultiple: Boolean, con: Connection): Int = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(insertDistQry)
    try {
      log.debug("inserting distribution details for the selected supplier:" + insertDistQry)

      pstmt.setLong(1, saStrEnty.tid)
      pstmt.setInt(2, saStrEnty.id)
      pstmt.setInt(3, articleEnty.artNr)
      pstmt.setInt(4, articleEnty.varNr)
      pstmt.setInt(5, articleEnty.gebiNr)
      pstmt.setInt(6, articleEnty.subSys)
      pstmt.setFloat(7, saStrEnty.soll_menge_1)
      pstmt.setFloat(8, 0)
      pstmt.setFloat(9, 0)
      pstmt.setFloat(10, 0)
      if (filterEnty.isFromOI) pstmt.setFloat(11, saStrEnty.OIQty) else pstmt.setFloat(11, 0)
      pstmt.setFloat(12, 0)
      pstmt.setFloat(13, 0)
      pstmt.setFloat(14, 0)
      pstmt.setFloat(15, dcMoq)
      pstmt.setBoolean(16, dcMultiple) //vielfach_kz if 1 means multiple of MOQ is allowed.
      pstmt.setInt(17, 0) //gesperrt no use.
      pstmt.setBoolean(18, saStrEnty.fixed) //verteil_kz  if 1 means it is fixed store
      pstmt.setInt(19, 1) //export_nummer need to know about this 0
      pstmt.setString(20, "NEW") //STATUS_EXPORT_STORE status
      pstmt.setString(21, "NEW") //STATUS_EXPORT_MDLS status
      pstmt.setString(22, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setString(23, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setInt(24, articleEnty.proArtId)
      pstmt.setLong(25, saStrEnty.stOrdNr1)
      pstmt.setLong(26, saStrEnty.stOrdPos1)
      pstmt.executeUpdate()

    } catch {
      case sqlE: SQLException => {
        log.error("insertDistDtls operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertDistDtls operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of insertDistDtls

  /** Operation to Update Distribution Details Information Prepared by AUTO  */

  def updateDistDtls(saStrEnty: SAStoreEntity, proArtId: Int, con: Connection): Int = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(updateDistQry4Add.trim())
    try {
      log.debug("update distribution details for the selected supplier:" + updateDistQry4Add)
      pstmt.setInt(1, saStrEnty.id)
      if (filterEnty.isFromOI) pstmt.setFloat(2, saStrEnty.OIQty) else pstmt.setFloat(2, 0)
      pstmt.setFloat(3, 0)
      pstmt.setFloat(4, 0)
      pstmt.setFloat(5, 0)
      pstmt.setInt(6, 1) //export_nummer need to know about this 0
      pstmt.setString(7, "NEW") //STATUS_EXPORT_STORE status
      pstmt.setString(8, "NEW") //STATUS_EXPORT_MDLS status
      pstmt.setString(9, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setLong(10, saStrEnty.tid)
      pstmt.setInt(11, proArtId)
      pstmt.executeUpdate()

    } catch {
      case sqlE: SQLException => {
        log.error("updateDistDtls operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateDistDtls operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of updateDistDtls

  /** Operation to Update Order Quantity Details Information in save process  */

  def updateOrderQty(suplEnty: ListBuffer[SAOrderEntity], proArtId: Int, con: Connection): Int = {
    var result = 0
    var status = ""
    val pstmt: PreparedStatement = con.prepareStatement(updateOrdQty)
    try {
      suplEnty.foreach(suplEle => {
        pstmt.setFloat(1, suplEle.orderQuantity) // new AKT_MENGE_1
        pstmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
        /** where Clause  */
        pstmt.setLong(3, suplEle.tid)
        pstmt.setLong(4, suplEle.tid_lief)
        pstmt.setInt(5, proArtId)
        pstmt.addBatch()
      })
      pstmt.executeBatch()
    } catch {
      case sqlE: SQLException => {
        log.error("updateOrderQty operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateOrderQty operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of updateOrderQty
  
  
  /** Operation to Update IBC Details Information in save process  */

  def updateIBC(saArtEnty: ListBuffer[SAArticleEntity], con: Connection): Int = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(update_IBC_KZ_Query)
    try {
      saArtEnty.foreach(saEle => {
        pstmt.setInt(1, if (saEle.getIBCheck) 1 else 0) 
        pstmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
        /** where Clause  */
        pstmt.setInt(3, saEle.proArtId)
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
    } //end of finally
    result
  } //end of updateIBC
  
  
  //def updateCheckList()

  /** Operation to Update BUBP Details Information in save process  */

  def updateBUBP(supEnty: SAOrderEntity, artEnty: SAArticleEntity, con: Connection, supTid: Long): Int = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(updateBUBPQry)
    val utilGlue = new SAUtilGlue(con)
    try {
      log.debug("Update BUBP for the selected supplier:" + supEnty.supplierNo)
      if (supEnty.getBUBPPerm && (supEnty.bubp != supEnty.getOldBubp)) {
        setValidTillValue(artEnty, supEnty.supplierNo, con)
        if (DateUtil.isSameDay(artEnty.validFrom, artEnty.validFrom_MD)) {
          result = bubpUtilGlue.updateModifiedBubpInfo(artEnty.artNr, artEnty.varNr, artEnty.validFrom, artEnty.validTo, supEnty.supplierNo, filterEnty.userID, supEnty.bubp)
        } else { result = bubpUtilGlue.terminateProcess(artEnty.artNr, artEnty.varNr, artEnty.validFrom, artEnty.validTo, supEnty.supplierNo, filterEnty.userID, supEnty.bubp) }
        result match {
          case 0 => {
            log.info("price records updated successfully(BUBP Permanent)")
          }
          case _ => log.info("no matching condition in editing price maintanance(BUBP Permanent)")
        }
      }
      val paxdSupList = utilGlue.getPaxdSupplierList()
      if (paxdSupList.contains(supEnty.supplierNo)||(filterEnty.assortType ==RootAppConstants.BBXDDSD)) {
        artEnty.dcList.foreach(dcenty => {
          getOrderbySuplr(supEnty.supplierNo, dcenty.dcNo, con).foreach(suplele => {
            supEnty.tid_lief = suplele._2
            result = updateSupplierDtls(supEnty, artEnty.proArtId, con, suplele._2)
          })
        })
      } else result = updateSupplierDtls(supEnty, artEnty.proArtId, con, supTid)
    } catch {
      case sqlE: SQLException => {
        log.error("updateBUBP operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateBUBP operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (utilGlue != null) utilGlue.closeStatements;
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of updateSupplierDtls

  /** Operation to Update Price Details Information for the selected supplier in save process  */

  def updateSupplierDtls(supEnty: SAOrderEntity, proArtId: Int, con: Connection, supTid: Long): Int = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(updateBUBPQry)
    val utilGlue = new SAUtilGlue(con)
    try {
      log.debug("Update Price Dtls for the selected supplier:" + supEnty.supplierNo)
      pstmt.setFloat(1, supEnty.bubp)
      pstmt.setFloat(2, supEnty._bubp_ukz)
      pstmt.setBigDecimal(3, utilGlue.euroPrice(supEnty.bubp))
      pstmt.setString(4, filterEnty.userID.substring(0, 11))
      pstmt.setLong(5, supTid)
      pstmt.setInt(6, proArtId)
      pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("updateSupplierDtls operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateSupplierDtls operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (utilGlue != null) utilGlue.closeStatements;
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of updateSupplierDtls
  
    /*
   * set Valid From & To Values: UFM-457
   */
  def setValidTillValue(params: SAArticleEntity,supNr:Int, con: Connection) = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug("Query to set BUBP Permanent Value:" + validTillQry)

      pstmt = con.prepareStatement(validTillQry)
      pstmt.setInt(1, params.artNr)
      pstmt.setInt(2, params.varNr)
      pstmt.setInt(3, supNr)
      rs = pstmt.executeQuery()
      while (rs.next) {
        params.validFrom_MD = DateUtil.toUtilDate(rs.getDate("valid_From"))
        val validTill = DateUtil.toUtilDate(rs.getDate("valid_To"))
        if(validTill != null){
        params.validTo_=(validTill)
        params.validFrom_=(DateUtil.getNextDayDate())
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("setValidTillValue Failed: ", sqlE)
      }
      case e: Throwable => {
        log.error(" Failed to run setValidTillValue ", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of finally 
  } //end of setValidTillValue 

  /** Operation to Export Orders */

  def doExport(): (Int, Boolean) = {
    var result = 0
    var mdlsExpDone = true
    val con = RootApp.datasource.getConnection()
    try {
      /** To maintain the sync operation of a save in a single transaction */
      con.setAutoCommit(false)
      /** Operation to SET Suppliers Order Status to EXP */
      result = doCallSetOrderStatus(filterEnty, RootAppConstants.ORDER_STATUS_EXP, RootAppConstants.ORDER_STATUS_ORDERED, false, con)
      /** Operation to SET STOCK Order Distribution Order Status to EPR */
      result = setStockOrderDistributionStatus(filterEnty, RootAppConstants.STATUS_STORE_ORDER_ARTICLE_NEW, true, con)
      /** Operation to Export Control for MDLS */
      val res1 = doCallExportBBXD(filterEnty,RootAppConstants.IF_105_MDLSORDER_BBXD.intValue(), con)
      mdlsExpDone = res1._2
      /** Operation to Export Control for STORE */
      val res2 = doCallExportBBXD(filterEnty, RootAppConstants.IF_153_STOREORDER_BBXD.intValue(), con)
      result = res2._1

      /** Commit the total transaction */
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("doExport() SQL operation is failed for SA")
        result = -1
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("doExport() operation is failed for SA")
        result = -1
        con.rollback()
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
    (result, mdlsExpDone)
  }

  /** Operation to SET Suppliers Order Status to EXP */
  def doCallSetOrderStatus(saFilterEntity: SASelFilterEntity, newStatus: String, oldStatus: String, includeNullQuantities: Boolean, con: Connection): Int = {
    var result = 0
    try {
      if (saFilterEntity.cutOffTime.equalsIgnoreCase("1+2")) {
        result = setOrderStatus(saFilterEntity, newStatus, oldStatus, RootAppConstants.CUT_OFF_TIME_1, includeNullQuantities, con)
        if (result > 0) result = setOrderStatus(saFilterEntity, newStatus, oldStatus, RootAppConstants.CUT_OFF_TIME_2, includeNullQuantities, con)
      } else result = setOrderStatus(saFilterEntity, newStatus, oldStatus, saFilterEntity.cutOffTime.toInt, includeNullQuantities, con)
    } catch {
      case sqlE: SQLException => {
        log.error("doCallSetOrderStatus() SQL operation is failed for SA")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doCallSetOrderStatus() operation is failed for SA")
        result = -1
        throw e
      }
    } finally {
    }
    result
  }

  /** Operation to SET STOCK Order Distribution Order Status to EPR */

  def setStockOrderDistributionStatus(saFilterEntity: SASelFilterEntity, status: String, includeNullQuantities: Boolean, con: Connection): Int = {
    var result = 0
    try {
      if (saFilterEntity.cutOffTime.equalsIgnoreCase("1+2")) {
        result = setStockOrderStatus(saFilterEntity, status, RootAppConstants.CUT_OFF_TIME_1, includeNullQuantities, con)
        if (result > 0) result = setStockOrderStatus(saFilterEntity, status, RootAppConstants.CUT_OFF_TIME_2, includeNullQuantities, con)
      } else result = setStockOrderStatus(saFilterEntity, status, saFilterEntity.cutOffTime.toInt, includeNullQuantities, con)
    } catch {
      case sqlE: SQLException => {
        log.error("setStockOrderDistributionStatus() SQL operation is failed for SA")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("setStockOrderDistributionStatus() operation is failed for SA")
        result = -1
        throw e
      }
    } finally {
    }
    result
  }

  /** To Update status of BBXD order to EPR*/
  def setStockOrderStatus(saFilterEntity: SASelFilterEntity, status: String, cycle: Int, includeNullQuantities: Boolean, con: Connection): Int = {
    var result = 1
    var pstmt: PreparedStatement = null
    val updStockDistQuery = updateStockDisbQry
    try {
      /* Operation to find the Stock Distributed Orders*/
      val stockDisb = getStockDisbDtls(saFilterEntity, status, cycle, includeNullQuantities, con)
      pstmt = con.prepareStatement(updStockDistQuery)
      pstmt.setString(1, RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED)
      pstmt.setString(2, RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED)
      log.debug("setStockOrderStatus : " + updStockDistQuery)
      if (stockDisb.size > 0) {
        stockDisb.foreach(record => {
          pstmt.setLong(3, record._1)
          pstmt.setLong(4, record._2)
          pstmt.addBatch()
        })
        pstmt.executeBatch()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("setStockOrderStatus SQL operation is failed for SA")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("setStockOrderStatus operation is failed for SA")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } // end of updateBBXDEXPStatus

  /** Operation to Export Control for MDLS/Store */

  def doCallExportBBXD(saFilterEntity: SASelFilterEntity, expTyp:Int, con: Connection): (Int, Boolean) = {
    var result = (0, true) // (result,expDone)
    try {
      if (saFilterEntity.cutOffTime.equalsIgnoreCase("1+2")) {
        result = exportBBXDOrders(saFilterEntity, RootAppConstants.CUT_OFF_TIME_1,expTyp, con)
        result = exportBBXDOrders(saFilterEntity, RootAppConstants.CUT_OFF_TIME_2,expTyp, con)
      } else result = exportBBXDOrders(saFilterEntity, saFilterEntity.cutOffTime.toInt,expTyp, con)
    } catch {
      case sqlE: SQLException => {
        log.error("doCallExportBBXD() SQL operation is failed for SA")
        result = (-1, true)
        throw sqlE
      }
      case e: Throwable => {
        log.error("doCallExportBBXD() operation is failed for SA")
        result = (-1, true)
        throw e
      }
    } finally {
    }
    result
  }

//  /** Operation to Export Control to STORE */
//
//  def doCallUpdateOrdBBXD(saFilterEntity: SASelFilterEntity, con: Connection): Int = {
//    var result = 0
//    try {
//      if (saFilterEntity.cutOffTime.equalsIgnoreCase("1+2")) {
//        result = updateOrderpoolBBXD(saFilterEntity, RootAppConstants.CUT_OFF_TIME_1, con)
//        if (result > 0) result = updateOrderpoolBBXD(saFilterEntity, RootAppConstants.CUT_OFF_TIME_2, con)
//      } else result = updateOrderpoolBBXD(saFilterEntity, saFilterEntity.cutOffTime.toInt, con)
//    } catch {
//      case sqlE: SQLException => {
//        log.error("doCallUpdateOrdBBXD() SQL operation is failed for SA")
//        result = -1
//        throw sqlE
//      }
//      case e: Throwable => {
//        log.error("doCallUpdateOrdBBXD() operation is failed for SA")
//        result = -1
//        throw e
//      }
//    } finally {
//    }
//    result
//  }

  /** Operation to SET Suppliers Order Status to EXP */

  def setOrderStatus(saFilterEntity: SASelFilterEntity, newStatus: String, oldStatus: String, cycle: Int, includeNullQuantities: Boolean, con: Connection): Int = {
    log.debug("SetOrderStatus for the Suppliers")
    var pstmt: PreparedStatement = null
    var result = 1
    try {

      if (newStatus != null && (newStatus == RootAppConstants.STATUS_ORDER_EXP || newStatus == RootAppConstants.STATUS_ORDER_EXP_TD || newStatus == RootAppConstants.STATUS_ORDER_EXP_MDLS))
        updateOrderStatus(saFilterEntity, newStatus, oldStatus, cycle, includeNullQuantities, con)
      val ordNums = getOrdNumsToUpdBBXDStatus(saFilterEntity, oldStatus, cycle, includeNullQuantities, con)
      if (ordNums.size > 0) {
        pstmt = con.prepareStatement(updateBBXDStatusQuery(ordNums))
        log.debug("UpdOrdStatus for supplier In ZB_BestellungQuery" + updateBBXDStatusQuery(ordNums))
        pstmt.setString(1, newStatus) // new Status
        pstmt.setString(2, UFMUtils.trim(saFilterEntity.userID, 12)) // updated person
        pstmt.executeUpdate()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("setOrderStatus() SQL operation is failed for SA")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("setOrderStatus() operation is failed for SA")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    }
    result
  } // End of setOrderStatus

  /** To Update status of BBXD order to EXP*/
  def updateOrderStatus(saFilterEntity: SASelFilterEntity, newStatus: String, oldStatus: String, cycle: Int, includeNullQuantities: Boolean, con: Connection) {
    var pstmt: PreparedStatement = null
    val updBBXDEXPStatusQuery = updateBBXDEXPStatusQueryHead(newStatus).toString + updateBBXDEXPStatusQuery + updateBBXDEXPStatusQueryEnd(saFilterEntity, oldStatus, cycle, includeNullQuantities, con)
    try {
      pstmt = con.prepareStatement(updBBXDEXPStatusQuery.trim())
      log.debug(" updBBXDEXPStatusQuery : " + updBBXDEXPStatusQuery)
      pstmt.setDate(1, DateUtil.toSqlDate(saFilterEntity.orderDay)) // Order date
      pstmt.setDate(2, DateUtil.toSqlDate(saFilterEntity.deliveryDaySID)) // Delivery date
      pstmt.setInt(3, cycle) //cutOffTime
      pstmt.setInt(4, RootApp.vl_HierLfd) // SLHierLfd
      pstmt.setLong(5, saFilterEntity.projektID) // projectId
      pstmt.setString(6, RootAppConstants.ORDER_TYPE_BBXD_SUPPLIER_ORDER_STRING_UFMPLUS) // ordertype
      pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("updateOrderStatus SQL operation is failed for SA")
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateOrderStatus operation is failed for SA")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
  } // end of updateBBXDEXPStatus

  /** This method is used to get BBXD order numbers to update status*/

  def getOrdNumsToUpdBBXDStatus(saFilterEntity: SASelFilterEntity, oldStatus: String, cycle: Int, includeNullQuantities: Boolean, con: Connection): String = {
    var OrdNums = ""
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val findBBXDOrdNumQry = getBBXDOrdNumQuery + getBBXDOrdNumInConditionQuery(oldStatus, includeNullQuantities)
    try {
      pstmt = con.prepareStatement(findBBXDOrdNumQry)
      log.debug(" findBBXDOrdNumQry : " + findBBXDOrdNumQry)
      pstmt.setInt(1, RootApp.vl_HierLfd) // SLHierLfd
      pstmt.setDate(2, DateUtil.toSqlDate(saFilterEntity.orderDay)) // Order date
      pstmt.setDate(3, DateUtil.toSqlDate(saFilterEntity.deliveryDaySID)) // Delivery date
      pstmt.setLong(4, saFilterEntity.projektID) // projectId 
      pstmt.setInt(5, cycle) //cutOffTime
      rs = pstmt.executeQuery()
      while (rs.next()) {
        OrdNums += (rs.getString("ordNum") + ",")
      }
      if (OrdNums.size > 0) OrdNums = OrdNums.dropRight(1)
    } catch {
      case sqlE: SQLException => {
        log.error("getOrdNumsToUpdBBXDStatus() SQL operation is failed for SA")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getOrdNumsToUpdBBXDStatus() operation is failed for SA")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of try

    OrdNums
  }
  
    /** get DSD format order number for BBXD_DSD asssortment */
  def getNewOrderNumber( stHierLfd:Int,dcNr: Int, suppNo: Int,projId:Long, con: Connection) = {
    var stmt: CallableStatement = null
    var orderNo = 0l
    try {
      stmt = con.prepareCall("{? = call ZB020K01.GET_NEW_ORDERNUMBER(trunc(?),?,?,?,?,?,?,?,?,?)}")
      log.debug(" getNewOrderNumber: procedure  {  call ZB020K01.GET_NEW_ORDERNUMBER(?,?,?,?,?,?,?,?,?,?)} ")
      stmt.registerOutParameter(1, java.sql.Types.DECIMAL);
      //set Input parameters
      stmt.setDate(2, DateUtil.toSqlDate(filterEnty.orderDay))
      stmt.setInt(3, RootApp.vl_HierLfd)
      stmt.setInt(4, stHierLfd)
      stmt.setInt(5, filterEnty.puar)
      stmt.setDate(6, DateUtil.toSqlDate(DateUtil.dateFormat.parse(filterEnty.deliveryDaySID)))
      stmt.setInt(7, suppNo)
      stmt.setInt(8, 1)
      stmt.setString(9, RootAppConstants.DSD_TYP)
      stmt.setString(10, null)
      stmt.setLong(11, projId)
      
      // Execute the procedure call 
      stmt.execute();
      orderNo = stmt.getLong(1)
    } catch {
      case sqlE: SQLException => {
        log.error("getNewOrderNumber() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getNewOrderNumber() failed:", e)
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
    orderNo
  } // end of getNewOrderNumber


  /** This method is used to get BBXD order numbers to update status*/

  /** Update BBXD Export Status Query Head*/
  def updateBBXDEXPStatusQueryHead(newStatus: String): StringBuffer = {
    val updateQuery = new StringBuffer()
    updateQuery.append("  UPDATE zb_bkz_verteilung  SET ")

    newStatus.trim match {
      case RootAppConstants.STATUS_ORDER_EXP => updateQuery.append(" status_export_store = '" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "' , status_export_mdls ='" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "'")
      case RootAppConstants.STATUS_ORDER_EXP_TD => updateQuery.append(" status_export_store ='" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "'")
      case RootAppConstants.STATUS_ORDER_EXP_MDLS => updateQuery.append(" status_export_mdls ='" + RootAppConstants.STATUS_STORE_ORDER_ARTICLE_EXP_PREPARED + "'")
      case _ => log.debug("No status found")
    }
    updateQuery.append(" WHERE tid IN (")
    updateQuery

  }

  /* Operation to add additional information while updating the Store Distributed Details*/
  def updateBBXDEXPStatusQueryEnd(saFilterEntity: SASelFilterEntity, oldStatus: String, cycle: Int, includeNullQuantities: Boolean, con: Connection): StringBuffer = {
    val updateQuery = new StringBuffer()

    // this condition is satisified bcz this query is called if new status is in EXP only and we have maintained as legacy replica. 
    if (oldStatus != null) {
       updateQuery.append(" AND (dist.bestell_status IN ('" + oldStatus.trim + "')")
     // updateQuery.append(" OR (NVL(zbkz.soll_menge_1, 0) + NVL(zbkz.soll_menge_2, 0) + NVL(zbkz.soll_menge_3, 0) + NVL(zbkz.soll_menge_4, 0) = 0")
      updateQuery.append(" OR dist.bestell_status IN ('" + RootAppConstants.STATUS_ORDER_NEW
        + "','" + RootAppConstants.STATUS_ORDER_NOTIFIED + "'))")
    }

    if (!includeNullQuantities) {
    //  updateQuery.append(" AND (NVL(zbkz.akt_menge_1, 0) + NVL(zbkz.akt_menge_2, 0) + NVL(zbkz.akt_menge_3, 0) + NVL(zbkz.akt_menge_4, 0) > 0")
    //  updateQuery.append(" OR (NVL(zbkz.soll_menge_1, 0) + NVL(zbkz.soll_menge_2, 0) + NVL(zbkz.soll_menge_3, 0) + NVL(zbkz.soll_menge_4, 0) > 0")
    //  updateQuery.append(" AND dist.bestell_status IN ('" + RootAppConstants.STATUS_ORDER_NEW
   //     + "','" + RootAppConstants.STATUS_ORDER_NOTIFIED + "')))")
    }
    updateQuery.append(" ) ")
    var ordNums = getOrdNumsToUpdBBXDStatus(saFilterEntity, oldStatus, cycle, includeNullQuantities, con)
    if (ordNums.size < 1) ordNums = "0"

    updateQuery.append(" and tid_lief in(" + ordNums + ")")

    updateQuery.append(" and akt_menge_1 > 0")
    updateQuery
  }

  /** Get The BBXD OrderNumInConditionQuery of SACUDGlue*/
  def getBBXDOrdNumInConditionQuery(oldStatus: String, includeNullQuantities: Boolean) = {
    val updateQuery = new StringBuffer()
   if (oldStatus != null) {
      updateQuery.append(" AND (dist.bestell_status IN ('" + oldStatus.trim() + "')")
      updateQuery.append(" OR dist.bestell_status IN ('" + RootAppConstants.STATUS_ORDER_NEW + "'))")
    //  updateQuery.append(" AND (NVL(zbkz.soll_menge_1, 0) + NVL(zbkz.soll_menge_2, 0) + NVL(zbkz.soll_menge_3, 0) + NVL(zbkz.soll_menge_4, 0)) = 0))")
    }

    if (!includeNullQuantities) {
   //   updateQuery.append(" AND ((NVL(zbkz.akt_menge_1, 0) + NVL(zbkz.akt_menge_2, 0) + NVL(zbkz.akt_menge_3, 0) + NVL(zbkz.akt_menge_4, 0)) = 0")
  //    updateQuery.append(" OR (NVL(zbkz.soll_menge_1, 0) + NVL(zbkz.soll_menge_2, 0) + NVL(zbkz.soll_menge_3, 0) + NVL(zbkz.soll_menge_4, 0)) = 0)")
    }
    updateQuery
  }

  /**  Get The Export BBXDOrders of SACUDGlue*/
  def exportBBXDOrders(filterEnty: SASelFilterEntity, cycle: Int, expTyp: Int, con: Connection): (Int, Boolean) = {
    var result = 1
    var mdlsExpDone = true
    try {
      val res = exportControl(filterEnty, expTyp, cycle, con)
      mdlsExpDone = res._2
    } catch {
      case e: Exception => {
        log.error("exportBBXDOrders has failed for SA ...")
        result = -1
        throw e
      }
    }
    (result, mdlsExpDone)
  }

  /** Operation to add additional information while getting the Stock Distributed Orders*/
  def getCluaseForStockDisb(includeNullQuantities: Boolean): StringBuffer = {
    val updateQuery = new StringBuffer()
    if (!includeNullQuantities) {
      updateQuery.append(" AND (NVL(distributionArticle.akt_menge_1, 0) + NVL(distributionArticle.akt_menge_2, 0) + NVL(distributionArticle.akt_menge_3, 0) + NVL(distributionArticle.akt_menge_4, 0) > 0")
      updateQuery.append(" OR NVL(distributionArticle.soll_menge_1, 0) + NVL(distributionArticle.soll_menge_2, 0) + NVL(distributionArticle.soll_menge_3, 0) + NVL(distributionArticle.soll_menge_4, 0) > 0)")
    }
    updateQuery
  }

  /** Operation to find the Stock Distributed Orders*/
  def getStockDisbDtls(saFilterEntity: SASelFilterEntity, status: String, cycle: Int, includeNullQuantities: Boolean, con: Connection): ListBuffer[(Long, Long)] = {
    val stckbbxd = ListBuffer[(Long, Long)]()
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val findStockDisbQry = getStockDisbQry + getCluaseForStockDisb(includeNullQuantities)
    try {
      pstmt = con.prepareStatement(findStockDisbQry)
      log.debug(" getStockDisbDtls : " + findStockDisbQry)
      pstmt.setString(1, RootAppConstants.ORDER_TYPE_STOCK_ORDER_STRING_UFMPLUS) // ordertype
      pstmt.setInt(2, RootApp.vl_HierLfd) // SLHierLfd
      pstmt.setLong(3, saFilterEntity.projektID) // projectId
      pstmt.setDate(4, DateUtil.toSqlDate(saFilterEntity.orderDay)) // Order date
      pstmt.setDate(5, DateUtil.toSqlDate(saFilterEntity.deliveryDaySID)) // Delivery date
      pstmt.setInt(6, cycle) //cutOffTime
      pstmt.setString(7, RootAppConstants.ORDER_TYPE_PRE_ORDER_DISTR_STRING) // ordertype
      pstmt.setString(8, RootAppConstants.ORDER_TYPE_STOCK_ASSIGN_STRING_UFMPLUS) // ordertype
      pstmt.setString(9, RootAppConstants.ORDER_TYPE_BBXD_STORE_ORDER_STRING_UFMPLUS) // ordertype
      pstmt.setString(10, status) // status
      pstmt.setString(11, status) // status
      rs = pstmt.executeQuery()
      while (rs.next()) {
        stckbbxd.+=((rs.getLong("tid"), rs.getLong("tid_lief")))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getStockDisbDtls() SQL operation is failed for SA")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getStockDisbDtls() operation is failed for SA")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of try

    stckbbxd
  }

//  /**  Get The Export updateOrderpoolBBXD of SACUDGlue*/
//  def updateOrderpoolBBXD(filterEnty: SASelFilterEntity, cycle: Int, con: Connection): Int = {
//    var result = 1
//    try {
//      exportControl(filterEnty, RootAppConstants.IF_153_STOREORDER_BBXD.intValue(), cycle, con)
//    } catch {
//      case e: Exception => {
//        log.error("updateOrderpoolBBXD has failed for SA ...")
//        result = -1
//        throw e
//      }
//    }
//    result
//  }

  /** Operation to Export Control for MDLS/STORE */

  def exportControl(filterEnty: SASelFilterEntity, exportType: Int, cycle: Int, con: Connection): (ListBuffer[Message], Boolean) = {
    var pStmt: PreparedStatement = null
    var pStmt1: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val msgs = ListBuffer[Message]()
    var mdlsExpDone = true
    var addExport = true
    val param = if (exportType >= 7) new String(" AND status = 1 ") else new String("")
    val exportControlQuery = getExpContronId + param

    try {
      log.debug("ExportControl" + exportControlQuery)
      pStmt = con.prepareStatement(exportControlQuery)
      pStmt.setDate(1, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
      pStmt.setDate(2, DateUtil.toSqlDate(filterEnty.orderDay))
      pStmt.setInt(3, exportType)
      pStmt.setInt(4, cycle)
      pStmt.setInt(5, RootApp.vl_HierLfd)
      pStmt.setLong(6, filterEnty.projektID)
      rs = pStmt.executeQuery()

      while (rs.next()) {
        if (rs.getObject("ecId") != 0 && addExport) {
          addExport = false
          //Meldung wenn Export aus Supplier Assignment (exportType: 1, 4 (<7))
          if (exportType != 0 && exportType < 7)
            msgs.+=(new Message("exportmessages.export_already_done", Array[String]()))
        }
      }
      if (addExport) {

        val ec_Id = getExportControl_id(con)
        pStmt1 = con.prepareStatement(insertExportQuery)
        log.debug("ExportControl" + insertExportQuery)
        var expStatus = getSterungTableStatus(filterEnty.puar, exportType, con)
        if (expStatus == 6) mdlsExpDone = false
        
        if (exportType == RootAppConstants.IF_153_STOREORDER_BBXD.intValue()) expStatus = RootAppConstants.EXPORTCONTROL_STATUS_WAITING

        pStmt1.setInt(1, ec_Id) // ediD
        pStmt1.setDate(2, DateUtil.toSqlDate(filterEnty.orderDay))
        pStmt1.setDate(3, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
        pStmt1.setInt(4, expStatus)
        pStmt1.setInt(5, cycle)
        pStmt1.setInt(6, exportType)
        pStmt1.setLong(7, filterEnty.projektID)
        pStmt1.setInt(8, RootApp.vl_HierLfd)
        pStmt1.setString(9, UFMUtils.trim(filterEnty.userID, 12))
        pStmt1.setString(10, UFMUtils.trim(filterEnty.userID, 12))
        pStmt1.executeUpdate()
      }

    } catch {
      case e: Exception => {
        val msgType = exportType match {
          case RootAppConstants.IF_105_MDLSORDER_BBXD => "EXP_105_BBXD"
          case RootAppConstants.IF_153_STOREORDER_BBXD => "EXP_153_BBXD"
          case RootAppConstants.IF_PRICEUPDATE => "PRICEUPDATE_EXP"
          case RootAppConstants.IF_105_MDLSORDER_RUSH => "EXP_105_RUSH"
          case RootAppConstants.IF_153_STOREORDER_RUSH => "EXP_153_RUSH"
          case RootAppConstants.IF_105_MDLSORDER_PRED => "EXP_105_PRED"
        }
        writeInMsgTable(con, msgType, e.getMessage, RootAppConstants.PRIORITY_ERROR, e.getCause.getMessage)
        msgs.+=(new Message("exportmessages.export_failed", Array[String] { e.getMessage() }))
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (pStmt1 != null) pStmt1.close()
      if (rs != null) rs.close()
    }
    (msgs, mdlsExpDone)
  } // end of export control
  def getSterungTableStatus(puar: Int, exportType: Int, con: Connection): Int = {
    val steerungStatus = (exportType == RootAppConstants.IF_105_MDLSORDER_BBXD && RootApp.canHoldMDLSExp == "J") match {
      case true => {
        if (!isExportToMDLSAllow4Puar(puar, con)) RootAppConstants.EXPORTCONTROL_STATUS_WAITING else RootAppConstants.EXPORTCONTROL_STATUS_PREPARED
      }
      case _ => { RootAppConstants.EXPORTCONTROL_STATUS_PREPARED }
    }
    steerungStatus
  }
  /**To check MDLS export is allow or not for this PUAR*/
  def isExportToMDLSAllow4Puar(puar: Int, con: Connection): Boolean = {
    var isExpAllow = true
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      pStmt = con.prepareStatement(isMDLSExpAllow4PuarQry)
      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        if (rs.getInt("ExpAllow") == 1) {
          isExpAllow = false
        }
      }
    } catch {
      case e: Exception => {
        log.error("isExportToMDLSAllow() operation is failed" ,e)
        isExpAllow = true
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    isExpAllow
  }
  
  /**Get eksg_xd_Id by using pure */
  def getEksg_xd_Id(puar: Int, con: Connection): Int = {
    var eksg_xd_Id = 0
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      pStmt = con.prepareStatement(eksgCheckQry)
      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
    
        eksg_xd_Id = rs.getInt("eksg_xd_Id")
       
      }
    } catch {
    case sqlE: SQLException => {
        log.error("getEksg_xd_Id()  failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("getEksg_xd_Id()  is failed" ,e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    eksg_xd_Id
  }  //end of getEksg_xd_Id

  /** To get new Sequence Id for insert a new record in ZB_T_EXPORT_STEUERUNG_XD_ID table  */

  def getExportControl_id(con: Connection): Int = {
    val pStmt = con.prepareStatement("SELECT HB6_SEQ01.NEXTVAL as ec_Id FROM dual")
    var rs: ResultSet = null
    var ec_id = 0
    try {
      log.debug("getProject_vl_Id() : SELECT HB6_SEQ01.NEXTVAL as ec_Id FROM dual")
      rs = pStmt.executeQuery()
      while (rs.next()) {
        ec_id = rs.getInt("ec_id")
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getExportControl_id()  failed for SA")
        throw sqlE
      }
      case e: Exception => {
        log.error("getExportControl_id()  failed for SA")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    ec_id
  } //End of getExportControl_id

  /**
   * writes messages to table
   */
  def writeInMsgTable(con: Connection, msgType: String, msg: String, prio: String, sqlErr: String) = {

    var cStmt: CallableStatement = null
    log.debug("WriteInMsgTable" + msg)
    cStmt = con.prepareCall("{call ZB010K01.log_msg(?,?,?,?)}")
    cStmt.setString(1, msgType)
    cStmt.setString(2, msg)
    cStmt.setString(3, prio)
    cStmt.setString(4, sqlErr)

    cStmt.execute()

    cStmt.close()
  }

  /**
   * To get the list of Supplier Assignment Article Entity(Including dc and store) based on the newly selected articles
   */
  def saveNewArtDcStList(newArtParam: List[ArtResultEntity], filter: SASelFilterEntity): (ListBuffer[HashMap[String, String]], ListBuffer[ArtVarGeb]) = {
    val con = RootApp.datasource.getConnection()
    val liResult = ListBuffer[SAArticleEntity]()
    val mesg = ListBuffer[HashMap[String, String]]()
    val addedArtList = ListBuffer[ArtVarGeb]()
    try {
      /* Null and existence check */
      if (newArtParam != null && newArtParam.nonEmpty) {
        /* Get the art, dc, st info from in memory data */
        val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(filter.orderDay)

        val filterCriteria = (ele: ArtDCStoreTreeEntity) => {
          (ele.projStatus.equalsIgnoreCase("IWO") && ele.projId == filter.projektID && ele.bkCode == 0 &&
            (filter.orderDay.compareTo(ele.fromDt) >= 0 && filter.orderDay.compareTo(ele.toDt) <= 0))
        }
        val mdResult = artDcStInfoMap.filter(ele => filterCriteria(ele))
        /** Loop through each new art param */
        newArtParam.foreach(newParam => {
          val artID = ArtVarGeb(newParam.art_no, newParam.varnr, newParam.gebi_nr)
          val li = mdResult.filter(artDcStTreeTnty => { artDcStTreeTnty.avg.equals(artID) })
          if (li.size > 0) {
            val newArtDcSt = getArtDcStEntity(li, con, filter).values.toList
            if (newArtDcSt != null && newArtDcSt.size > 0) liResult += (newArtDcSt(0))
            addedArtList.+=(artID)
            mesg.+=(HashMap("artNr" -> (newParam.art_no + ""), "varNr" -> (newParam.varnr + ""), "gebiNr" -> (newParam.gebi_nr + "")))
          } else {
            mesg.+=(HashMap("artNr" -> (newParam.art_no + ""), "varNr" -> (newParam.varnr + ""), "gebiNr" -> (newParam.gebi_nr + ""), "NotAdded" -> ""))
            log.debug("For article:" + artID + " there is no data ")
          }
        })
        /**Save Newly Added Articles*/
        if (!liResult.isEmpty) saveNewSAEntities(liResult, con)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("saveNewArtDcStList() Insert operation is failed for SA")
        throw sqlE
      }
      case e: Throwable => {
        log.error("saveNewArtDcStList() Insert operation is failed for SA")
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try

    (mesg, addedArtList)
  } //end of saveNewArtDcStList

  /**
   * To get the new article entity by giving result set of a specific article.
   */
  def getArtDcStEntity(artDcStEntyLi: List[ArtDCStoreTreeEntity], con: Connection,
    filter: SASelFilterEntity): HashMap[ArtVarGeb, SAArticleEntity] = {
    val liResult = new HashMap[ArtVarGeb, SAArticleEntity]
    utilGlue = Some(new SAUtilGlue(con))
    try {
      val dcLi = new ListBuffer[Int]()
      val stLi = new ListBuffer[Int]()

      //var artAllOrderList = totalOrdLi.groupBy(_.avg)
      /* Get the required master data */
      val articleMD = RootApp.proxyMD.getArticleInfoMap(filter.orderDay)
      val storeMD = RootApp.proxyMD.getStoreInfoMap(filter.orderDay)

      artDcStEntyLi.foreach(artDcStEnty => {
        val artNo = artDcStEnty.avg.artNo
        val varNo = artDcStEnty.avg.varNo
        val bundleNo = artDcStEnty.avg.gebNo
        val storeHielLfd = artDcStEnty.hierLfd
        val dcSuppNo = artDcStEnty.dcId

        /* Prepare the article id, which will be used as unique key */
        val artID = new ArtVarGeb(artNo, varNo, bundleNo)

        /* To check for availability of master data */
        if (articleMD.get(artID) != None && dcMD.get(dcSuppNo) != None && storeMD.get(storeHielLfd) != None) {
          val artMDEnty = articleMD.get(artID).get
          val dcMDEnty = dcMD.get(dcSuppNo).get
          val stMDEnty = storeMD.get(storeHielLfd).get

          if (liResult.contains(artID)) {
            var artEnty = liResult.get(artID).get
            if (!dcLi.contains(dcSuppNo)) {
              //create the dc entity here
              dcLi.append(dcSuppNo)
              /* Initialize with default values and do the procedure call to get moq and order factor for a new DC */
              val liMoqOrdFact = utilGlue.get.getSuppMOQAndFactor(artID, dcSuppNo)
              val dcEnty = SADCEntity(dcSuppNo)
              dcEnty.dcMoq_=(liMoqOrdFact._1)
              dcEnty.dcOrderFactor_=(liMoqOrdFact._2)
              dcEnty.dcName_=(dcMDEnty.dcName)
              dcEnty.setChangeType(StateChangeType.ADD)
              artEnty.dcList.append(dcEnty)
              artEnty.merchGrp_=(artMDEnty.merchandiseGroup)
            } //end of dc existence check

            if (!stLi.contains(storeHielLfd)) {
              /* New store, so create the store entity here */
              stLi.append(storeHielLfd)
              val stNewEnty = SAStoreEntity(stMDEnty.stNr, stMDEnty.stName, stMDEnty.stHierLfd)
              var tid = getStoreOrder(dcSuppNo, stMDEnty.stHierLfd, con)
              if (tid == 0) tid = insrtParentRecords(stNewEnty, artEnty, artEnty.dcList.filter(_.dcNo == dcSuppNo).head, con)
              stNewEnty.id_=(tid)
              stNewEnty.setChangeType(StateChangeType.ADD)
              artEnty.dcList.filter(_.dcNo == dcSuppNo).head.addStore(stNewEnty)
            }
          } else {
            dcLi.clear(); stLi.clear();
            /* Create a new article entity */
            val newArtEnty = SAArticleEntity(artNo, varNo, bundleNo, artMDEnty.subSysNr, artMDEnty.projektartikelId,filter.orderDay, DateUtil.dateFormat.parse(filter.deliveryDaySID),artMDEnty.merchandiseGroup)
            newArtEnty.sgNr_=(artMDEnty.sgNr.toString);newArtEnty.merchGrp_=(artMDEnty.merchandiseGroup); newArtEnty.desc_=(artMDEnty.articleDescription); newArtEnty.varDesc_=(artMDEnty.varDescription)
            newArtEnty.setChangeType(StateChangeType.ADD)
            /* Create the new dc for new article */
            dcLi.append(dcSuppNo)

            /* Initialize with default values and do the procedure call to get moq and order factor for a new DC */
            val liMoqOrdFact = utilGlue.get.getSuppMOQAndFactor(artID, dcSuppNo)
            val dcNewEnty = SADCEntity(dcSuppNo)
            dcNewEnty.dcMoq_=(liMoqOrdFact._1)
            dcNewEnty.dcOrderFactor_=(liMoqOrdFact._2)
            dcNewEnty.dcName = dcMDEnty.dcName
            dcNewEnty.setChangeType(StateChangeType.ADD)
            newArtEnty.dcList.append(dcNewEnty)

            /* Create a new store */
            stLi.append(storeHielLfd)
            /* New store, so create the store entity here */
            stLi.append(storeHielLfd)
            val stNewEnty = SAStoreEntity(stMDEnty.stNr, stMDEnty.stName, stMDEnty.stHierLfd)
            var tid = getStoreOrder(dcSuppNo, stMDEnty.stHierLfd, con)
            if (tid == 0) tid = insrtParentRecords(stNewEnty, newArtEnty, dcNewEnty, con)
            stNewEnty.id_=(tid)
            stNewEnty.setChangeType(StateChangeType.ADD)
            newArtEnty.dcList.filter(_.dcNo == dcSuppNo).head.addStore(stNewEnty)

            liResult += (artID -> newArtEnty)
          } //end of article check

        } else log.error("Master data is missing for any one of these Art ID:" + artID + " DC:" + dcSuppNo + " Store:" + storeHielLfd)
      })

    } catch {
      case e: Exception => log.error(" Unable to create new stockAssignArticleEntity" ,e)
    } finally {
      //log.info("") 
      if (utilGlue != None) utilGlue.get.closeStatements; utilGlue = None
    }

    liResult
  } //end of getArtDcStEntity

  /** Insert new articles if added new articles using  Add Art functionality  */
  def saveNewSAEntities(articleList: ListBuffer[SAArticleEntity], con: Connection): Int = {
    var result = 0
    try {
      if (!articleList.isEmpty) {
        articleList.filter(_.getChangeType == StateChangeType.ADD).foreach(artEnty => {

          artEnty.dcList.filter(_.getChangeType == StateChangeType.ADD).foreach(dcEnty => {
            val stList = dcEnty.stores.filter(_.getChangeType == StateChangeType.ADD)

            if (!stList.isEmpty) {
              result = insrtChildRecords(stList, artEnty, dcEnty, con)
            }

          })
        })
       
      }
    } catch {
      case sqlE: SQLException => {
        log.error("saveNewSAEntities() Insert operation is failed for SA")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("saveNewSAEntities() nsert operation is failed for SA")
        result = -1
        throw e
      }
    } finally {
    }
    result
  } //end of saveSupplierAssignments

  def insrtParentRecords(stEnty: SAStoreEntity, saArtEnty: SAArticleEntity, saDcEnty: SADCEntity, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      log.debug("insertParentRecordQry : " + insertParentRecordQry)
      pstmt = con.prepareStatement(insertParentRecordQry)
      stEnty.id = getTid(con)
      pstmt.setInt(1, stEnty.id)
      pstmt.setString(2, RootAppConstants.BBST_TYP)
      pstmt.setDate(3, DateUtil.toSqlDate(filterEnty.orderDay))
      pstmt.setDate(4, DateUtil.toSqlDate(DateUtil.dateFormat.parse(filterEnty.deliveryDaySID))) // DateUtil.toSqlDate(DateUtil.dateFormat.parse(filterEnty.deliveryDaySID))
      pstmt.setInt(5, filterEnty.cutOffTime.toInt)
      pstmt.setInt(6, saDcEnty.dcNo)
   //   pstmt.setString(7, "INITIAL")  ufm-471 unable to add article 
      pstmt.setInt(7, proSlID)
      pstmt.setInt(8, stEnty.storeHierLfd)
      pstmt.setString(9, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setString(10, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.execute()

    } catch {
      case sqlE: SQLException => {
        log.error("insrtParentRecords operation is failed for SA ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insrtParentRecords operation is failed for SA ")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    stEnty.id
  } //end of insrtParentRecords

  def insrtChildRecords(stEnty: ListBuffer[SAStoreEntity], saArtEnty: SAArticleEntity, saDcEnty: SADCEntity, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      log.debug("insertChildRecordQry : " + insertChildRecordQry)
      pstmt = con.prepareStatement(insertChildRecordQry)
      stEnty.foreach(stEle => {
        pstmt.setInt(1, stEle.id)
        pstmt.setInt(2, saArtEnty.artNr)
        pstmt.setInt(3, saArtEnty.varNr)
        pstmt.setInt(4, saArtEnty.gebiNr)
        pstmt.setInt(5, saArtEnty.subSys)
        pstmt.setFloat(6, stEle.soll_menge_1)
        pstmt.setFloat(7, 0)
        pstmt.setFloat(8, 0)
        pstmt.setFloat(9, 0)
        pstmt.setFloat(10, saDcEnty.dcMoq)
        pstmt.setBoolean(11, saDcEnty.dcOrderFactor) //vielfach_kz if 1 means multiple of MOQ is allowed.
        pstmt.setInt(12, 0) //gesperrt no use.
        pstmt.setInt(13, 0) //verteil_kz  if 1 means it is fixed store 
        pstmt.setString(14, UFMUtils.trim(filterEnty.userID, 12))
        //  pstmt.setTimestamp(15, DateUtil.utilDateToSqlTimestamp(new Date())) // created date
        pstmt.setString(15, UFMUtils.trim(filterEnty.userID, 12))
        // pstmt.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date())) // modified date
        pstmt.setInt(16, saArtEnty.proArtId)
        pstmt.addBatch()
      })
      pstmt.executeBatch()
    } catch {
      case sqlE: SQLException => {
        log.error("insrtChildRecords operation is failed for SA")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insrtChildRecords operation is failed for SA ")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of insrtChildRecords

  /**To add stock order, insert new records in zb_bkz_verteilung with combination of store tid  and stock order tid_lief values*/
  def addNewStockOrders(ordEnty: ListBuffer[SAOrderEntity], artilceEnty: SAArticleEntity, storeEntity: SAStoreEntity, dcEntity: SADCEntity, con: Connection): Int = {
    var retResult = 0
    try {
      ordEnty.foreach(ordEnty => {
        val ordersInfo = getExistingOrdersList(con, storeEntity.tid, artilceEnty.proArtId, ordEnty.tid_lief)
        /**If No Orders Exists then directly insert new records otherwise need to fill tid_lief in zb_bkz_verteilung for store and article combination*/
        if (ordersInfo.contains(ordEnty.tid_lief)) updateOrderQty(ListBuffer(ordEnty), artilceEnty.proArtId, con)
        else if (ordersInfo.contains(0)) updateStockDistDtls(ordEnty, artilceEnty, storeEntity.tid, con)
        else insertStockDistRecords(ordEnty, artilceEnty, storeEntity, dcEntity, con)

      })
    } catch {
      case sqlE: SQLException => {
        retResult = -1
        log.error("addNewStockOrders operation is failed for SA")
        throw sqlE
      }
      case e: Exception => {
        retResult = -1
        log.error("addNewStockOrders operation is failed for SA")
        throw e
      }
    } finally {
      /** do finally operations */
    } //end of try
    retResult
  }
  /**To add stock order, insert new records in zb_bkz_verteilung with combination of store tid  and stock order tid_lief values*/
  def insertStockDistRecords(ordEnty: SAOrderEntity, artilceEnty: SAArticleEntity, storeEntity: SAStoreEntity, dcEntity: SADCEntity, con: Connection): Int = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(insertDistQry)
    try {
      log.debug("insertStockDistRecords" + insertDistQry)
      pstmt.setLong(1, storeEntity.tid)
      pstmt.setLong(2, ordEnty.tid_lief)
      pstmt.setInt(3, artilceEnty.artNr)
      pstmt.setInt(4, artilceEnty.varNr)
      pstmt.setInt(5, artilceEnty.gebiNr)
      pstmt.setInt(6, artilceEnty.subSys)
      pstmt.setFloat(7, storeEntity.wishQuantity)
      pstmt.setFloat(8, 0)
      pstmt.setFloat(9, 0)
      pstmt.setFloat(10, 0)
      pstmt.setFloat(11, ordEnty.orderQuantity)
      pstmt.setFloat(12, 0)
      pstmt.setFloat(13, 0)
      pstmt.setFloat(14, 0)
      pstmt.setFloat(15, dcEntity.dcMoq)
      pstmt.setBoolean(16, dcEntity.dcOrderFactor) //vielfach_kz if 1 means multiple of MOQ is allowed. 
      pstmt.setInt(17, 0) //gesperrt no use.
      pstmt.setBoolean(18, storeEntity.fixed) //verteil_kz if 1 means it is fixed store.
      pstmt.setInt(19, 1) //export_nummer need to know about this 0
      pstmt.setString(20, "NEW") //STATUS_EXPORT_STORE status
      pstmt.setString(21, "NEW") //STATUS_EXPORT_MDLS status
      pstmt.setString(22, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setString(23, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setInt(24, artilceEnty.proArtId)
      pstmt.setLong(25, storeEntity.stOrdNr1)
      pstmt.setLong(26, storeEntity.stOrdPos1)
      pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("insertStockDistRecords operation is failed for SA")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertStockDistRecords operation is failed for SA")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  }

  /** Operation to Update Distribution Details Information Prepared by AUTO  */

  def updateStockDistDtls(ordEnty: SAOrderEntity, artilceEnty: SAArticleEntity, strTid: Long, con: Connection): Int = {
    var result = 0
    val pstmt: PreparedStatement = con.prepareStatement(updateDistQry4Add.trim())
    try {
      log.debug("update distribution details for the selected supplier:" + updateDistQry4Add)
      pstmt.setLong(1, ordEnty.tid_lief)
      pstmt.setFloat(2, ordEnty.orderQuantity)
      pstmt.setFloat(3, 0)
      pstmt.setFloat(4, 0)
      pstmt.setFloat(5, 0)
      pstmt.setInt(6, 1) //export_nummer need to know about this 0
      pstmt.setString(7, "NEW") //STATUS_EXPORT_STORE status
      pstmt.setString(8, "NEW") //STATUS_EXPORT_MDLS status
      // pstmt.setString(9, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setString(9, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setLong(10, strTid)
      pstmt.setInt(11, artilceEnty.proArtId)
      pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("updateStockDistDtls operation is failed for SA ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateStockDistDtls operation is failed for SA ")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
    result
  } //end of updateDistDtls

  /**To Delete stock order, first delete distribution records in zb_bkz_verteilung and set verteilte_menge  in zb_lief_bestellung table */
  def delStockOrd(saOrdEnty: SAOrderEntity, saDcEnty: SADCEntity, proArtId: Int) {
    var con:Connection=null
    var result = -1
    val storesList = ListBuffer[SAStoreEntity]()
    filterEnty.storesWithQuant.booleanValue match {
      case true =>
        storesList.++=(saDcEnty.dbStores); storesList.++=(saDcEnty.stores)
      case _ => storesList.++=(saDcEnty.stores)
    }
    try {
       con = RootApp.datasource.getConnection()
      con.setAutoCommit(false)
      delStockDistDtls(saOrdEnty.tid_lief, storesList, proArtId, con)
      updateRemQty(ListBuffer().+=(saOrdEnty), proArtId, con)
      result = 0; con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("delStockOrd failed:" ,sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Exception => {
        con.rollback()
        log.error("delStockOrd failed:" ,e)
        throw e
      }
    } finally {
      if (con != null) con.close
    } //end of try

  }
  /**
   * To update the remaining quantity of a stock order in ZB_LIEF_BESTELLUNG
   */
  def updateRemQty(ordEnty: ListBuffer[SAOrderEntity], proArtId: Int, con: Connection): Int = {
    var result = -1
    var pstmt: PreparedStatement = null
    try {
      log.debug("Query to update rem.stock:" + updateOrdersStmt)
      pstmt = con.prepareStatement(updateOrdersStmt)
      ordEnty.foreach(ordEnty => {
        /* Set the input parameters */
        pstmt.setString(1, UFMUtils.trim(filterEnty.userID, 12))
        pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp())
        pstmt.setLong(3, ordEnty.tid_lief)
        pstmt.setInt(4, proArtId)
        pstmt.addBatch()
      })
      pstmt.executeBatch()
      result = 0
    } catch {
      case sqlE: SQLException => {
        log.error("Update remaining stock is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Update remaining stock is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    } //end of try
    result
  } //end of updateRemQty

  /**
   * To update the fixed value  of a store in zb_bkz_verteilung
   */
  def updateStoreFixedValue(stEntites: ListBuffer[SAStoreEntity], proArtId: Int, con: Connection): Int = {
    var result = -1
    var pstmt: PreparedStatement = null
    try {
      log.debug("Query to updateStoreFixedValue:" + updateStFixedQry)
      pstmt = con.prepareStatement(updateStFixedQry)
      stEntites.foreach(stEnty => {
        /* Set the input parameters */
        pstmt.setBoolean(1, stEnty.fixed)
        pstmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
        pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp())
        pstmt.setLong(4, stEnty.tid)
        pstmt.setInt(5, proArtId)
        pstmt.addBatch()
      })
      pstmt.executeBatch()
      result = 0
    } catch {
      case sqlE: SQLException => {
        log.error("updateStoreFixedValue is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("updateStoreFixedValue is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    } //end of try
    result
  } //end of updateStoreFixedValue

  /**Get store hier lfd id by using store number */
  def getTid(con: Connection): Int = {
    val pStmt = con.prepareStatement("SELECT TID_SEQ.NEXTVAL as tid FROM dual")
    var rs: java.sql.ResultSet = null
    var tid = 0
    try {
      log.debug("getTid() : SELECT TID_SEQ.NEXTVAL as tid FROM dual")
      rs = pStmt.executeQuery()
      while (rs.next()) {
        tid = rs.getInt("tid")
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getTid()  failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("getTid()  failed:" ,e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    tid
  } //end of getTid

  /**Get Project Sl Id by using project id */
  def getProSlId(): Int = {
    val con = RootApp.datasource.getConnection()
    val pStmt = con.prepareStatement(getProSlIdQry)
    var rs: java.sql.ResultSet = null
    var proSlId = 0
    try {
      log.debug("getProSlId() : " + getProSlIdQry)
      pStmt.setLong(1, filterEnty.projektID)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        proSlId = rs.getInt("proslid")
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getProSlId()  failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("getProSlId()  failed:" ,e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    proSlId
  } //end of getProSlId

  /**Get Project Sl Id by using project id */
  def getStoreOrder(dcNr: Int, stHierLfd: Int, con: Connection): Int = {
    val pStmt = con.prepareStatement(getStoreOrderQry)
    var rs: java.sql.ResultSet = null
    var tid = 0
    try {
      log.debug("getStoreOrderQry() : " + getStoreOrderQry)
      pStmt.setString(1, RootAppConstants.BBST_TYP)
      pStmt.setInt(2, filterEnty.cutOffTime.toInt)
      pStmt.setInt(3, dcNr)
      pStmt.setInt(4, stHierLfd)
      pStmt.setDate(5, DateUtil.toSqlDate(filterEnty.orderDay))
      pStmt.setDate(6, DateUtil.toSqlDate(DateUtil.dateFormat.parse(filterEnty.deliveryDaySID)))
      pStmt.setInt(7, proSlID)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        if (rs.getString("tid") != null) tid = rs.getInt("tid")
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getStoreOrder()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getStoreOrder()  failed:" ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    tid
  } //end of getStoreOrder

  /**
   * pushes the article to existing DSD order or creates a new DSD order
   */
  def pushToDSD(selArt: SAArticleEntity): (ListBuffer[HashMap[String, String]], ListBuffer[HashMap[String, String]], ListBuffer[HashMap[String, String]]) = {
    val con = RootApp.datasource.getConnection()
    var createdOrds = ListBuffer[HashMap[String, String]]()
    var updatedOrds = ListBuffer[HashMap[String, String]]()
    var failedOrds = ListBuffer[HashMap[String, String]]()
    var result = 0
    try {
      /** To maintain the sync operation of a save in a single transaction */
      con.setAutoCommit(false)

      val artToPush = DSDOrdEntity(selArt.artNr, selArt.desc, selArt.varNr, selArt.gebiNr, selArt.subSys, 0.0.toFloat, selArt.price, selArt.orderQuantity, 0, 0, "", 0, false, 0.0f) //price and orderQuantity
      artToPush.projectArtId_=(selArt.proArtId)
      val dsdFLEnty = DSDOrdSelFilterEntity(RootApp.vl, filterEnty.puar, 0, "", " ", DateUtil.getDate(filterEnty.deliveryDaySID), "0", "", "", filterEnty.artNo,filterEnty.subSysNo, filterEnty.artDesc)
      dsdFLEnty.vlHierLfd_=(RootApp.vl_HierLfd)
      /**set user name*/
      dsdFLEnty.userID_=(UFMUtils.trim(filterEnty.userID, 12))
      val dsdGlue = new DSDOrdGlue(dsdFLEnty)
      val bbxdToDSD = ListBuffer[Tuple3[Long, Long, Long]]()
      selArt.dcList.filter(_.getChangeType == StateChangeType.UPDATE).foreach(dcEnty => {
        dcEnty.stores.filter(_.getChangeType == StateChangeType.UPDATE).foreach(stEnty => {
          stEnty.supplierList.filter(supp => supp.isDSDSelected && supp.orderQuantity > 0).foreach(supEnty => {
            artToPush.price_=(supEnty.bubp)
            artToPush.marktBestellArtId_=(supEnty.tid_lief.toString)

            if (supEnty.orderQuantity > 0f) bbxdToDSD.+=((supEnty.tid, supEnty.tid_lief, selArt.proArtId))

            val existingOrdEnty = stEnty.dsdOrdList.filter(_.supplierNo == supEnty.supplierNo)
            val exactOrd = {
              val ordOption = existingOrdEnty.filter(ele => (ele.storeStatus.equals(RootAppConstants.DSD_ORD_OPEN) || ele.storeStatus.equals(RootAppConstants.DSD_ORD_NOTIFIED))).headOption
              ordOption match { case Some(x) => ordOption.get; case _ => null }
            }
            /*  val exactOrd = if (existingOrdEnty.filter(ele => (ele.storeStatus.equals(RootAppConstants.DSD_ORD_OPEN) || ele.mdlsStatus.equals(RootAppConstants.DSD_ORD_NOTIFIED))).size > 0)
              stEnty.dsdOrdList.filter(_.supplierNo == supEnty.supplierNo).head else null*/

            if (exactOrd != null) {
              dsdGlue.filterEntity.tid_=(exactOrd.tid)
              dsdGlue.filterEntity.orderNo_=(exactOrd.orderNo)
              artToPush.tid_=(exactOrd.tid.intValue)
              artToPush.ordNo_=(exactOrd.orderNo.toLong)
              artToPush.setChangeType(StateChangeType.UPDATE)
              artToPush.ordQty_=(supEnty.orderQuantity + exactOrd.orderQuantity)
            } else {
              artToPush.setChangeType(StateChangeType.ADD)
              artToPush.ordQty_=(supEnty.orderQuantity)
              artToPush.tid_=(0)
              artToPush.ordNo_=(0)
            }
            log.info("dsdGlue.filerEnty.tid:" + dsdGlue.filterEntity.tid)
            dsdGlue.filterEntity.sid_=(stEnty.sid)
            dsdGlue.filterEntity.sidName_=(stEnty.storeName)
            dsdGlue.filterEntity.stHierLfd_=(stEnty.storeHierLfd)
            dsdGlue.filterEntity.supNo_=(supEnty.supplierNo.toString)
            dsdGlue.suppNo_=(supEnty.supplierNo)
            dsdGlue.filterEntity.supName_=(supEnty.supplierName)
            dsdGlue.filterEntity.isAddParamExist_=(true)
            dsdGlue.filterEntity.dcNo_=(dcEnty.dcNo)
            filterEnty.storeGroupID match {
              case Some(x) => dsdGlue.filterEntity.stGroupId_=(x.toString)
              case _ => /*Split basis*/
            }
            val result = dsdGlue.doSync4SA(con, ListBuffer().+=(artToPush), true)
            result._2 match {
              case RootAppConstants.DSD_ORD_CREATED => createdOrds.+=(HashMap("suppNo" -> (supEnty.supplierNo + ""), "sid" -> (stEnty.sid + ""), "delDay" -> (filterEnty.deliveryDaySID + ""), "ordNum" -> (result._1 + ""))) //createdOrds.+=(result._1)
              case RootAppConstants.DSD_ORD_UPDATED => updatedOrds.+=(HashMap("suppNo" -> (supEnty.supplierNo + ""), "sid" -> (stEnty.sid + ""), "delDay" -> (filterEnty.deliveryDaySID + ""), "ordNum" -> (result._1 + ""))) //updatedOrds.+=(result._1)
              case _ => failedOrds.+=(HashMap("suppNo" -> (supEnty.supplierNo + ""), "sid" -> (stEnty.sid + ""), "delDay" -> (filterEnty.deliveryDaySID + ""), "ordNum" -> (result._1 + "")))
            }
          })
        })
      })
      if (bbxdToDSD.size > 0) resetBBXDQuantities(con, bbxdToDSD)
      //commit the transaction
      con.commit()
    } catch {
      case sqlE: SQLException => {
        result = -1
        log.error("pushToDSD() SQL operation is failed for SA")
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        result = -1
        log.error("pushToDSD() operation is failed for SA")
        con.rollback()
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
    (createdOrds, updatedOrds, failedOrds)
  }

  def resetBBXDQuantities(con: Connection, bbxdToDSD: ListBuffer[Tuple3[Long, Long, Long]]) = {
    val pStmt = con.prepareStatement("update zb_bkz_verteilung set akt_menge_1=0 where tid=? and tid_lief=? and projektartikel_xd_id = ?")
    try {
      bbxdToDSD.foreach(record => {
        pStmt.setLong(1, record._1)
        pStmt.setLong(2, record._2)
        pStmt.setLong(3, record._3)
        pStmt.addBatch()
      })
      pStmt.executeBatch()
    } catch {
      case sqlE: SQLException => {
        log.error("resetBBXDQuantities()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("resetBBXDQuantities()  failed:" ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  }

  /**Getting New Sequence number*/
  def getMarktBestellId(con: Connection): Long = {
    val pStmt = con.prepareStatement("SELECT HBE_SEQ01.NEXTVAL as artId FROM dual")
    var rs: ResultSet = null
    var tid = 0l
    try {
      log.debug("getMarktBestellId() : SELECT HBE_SEQ01.NEXTVAL as artId FROM dual")
      rs = pStmt.executeQuery()
      while (rs.next()) {
        tid = rs.getLong("artId")
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getMarktBestellId()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getMarktBestellId()  failed:" ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    tid
  }

  /**Check if any Orders for article - store combination for Add and Delete Supplier/ Stock orders*/
  def getExistingOrdersList(con: Connection, tid: Long, proArtId: Long, tid_lief: Long): ListBuffer[Int] = {
    var ordsList = ListBuffer[Int]()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug("getExistingOrdersList" + ordersCheckQry)
      pStmt = con.prepareStatement(ordersCheckQry)
      pStmt.setLong(1, tid)
      pStmt.setLong(2, proArtId)
      pStmt.setLong(3, tid_lief)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        ordsList.+=(rs.getInt("tidLief"))
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getExistingOrdersList()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getExistingOrdersList()  failed:" ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    ordsList
  }

  /**Check if any Orders for article - store combination for Add and Delete Supplier/ Stock orders*/
  def getNoOfOrdersExists(con: Connection, tid: Long, proArtId: Long): ListBuffer[String] = {
    val ordList = ListBuffer[String]()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug("getNoOfOrdersExists" + ordersCountQry)
      pStmt = con.prepareStatement(ordersCountQry)
      pStmt.setLong(1, tid)
      pStmt.setLong(2, proArtId)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        if (rs.getString("tid_lief") != null) ordList.+=(rs.getString("tid_lief"))
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getNoOfOrdersExists()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getNoOfOrdersExists()  failed:" ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    ordList
  }

  /**
   * To update the Pers_nr_sperr value  of a stock order  in zb_lief_bestellung
   */
  def lockStockOrders(stockOrdList: ListBuffer[SAOrderEntity], proArtId: Int, pers_nr_sperr: String): Int = {
    var result = -1
    var pstmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    try {
      log.debug("Query to lockStockOrders:" + lockStockOrdersQry)
      pstmt = con.prepareStatement(lockStockOrdersQry)
      stockOrdList.foreach(stockEnty => {
        /* Set the input parameters */
        pstmt.setString(1, pers_nr_sperr) //UFMUtils.trim(filterEnty.userID, 12)
        pstmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
        pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp())
        pstmt.setLong(4, stockEnty.tid_lief)
        pstmt.setInt(5, proArtId)
        pstmt.addBatch()
      })
      pstmt.executeBatch()
      result = 0
    } catch {
      case sqlE: SQLException => {
        log.error("lockStockOrders is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("lockStockOrders is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
      if (con != null) con.close
    } //end of try
    result
  } //end of lockStockOrders
  
  
  
  
  
  
     def calLeadtimeCorrDelDateForDC(dcNum:Int, ordDay: Date, delDay: Date): Date = {
     var stmt: CallableStatement = null
     val con = RootApp.datasource.getConnection()
    // var rs: ResultSet = null
    // var validDelDayDc:java.util.Date=null
    
    /** Get the In Memory Article Information */
    try {
      log.debug("Start exportPredOrders ...")

      stmt = con.prepareCall("{? = call zb020k01.GET_DC_DEL_DATE(?,?,?)}")
      log.debug(" calLeadtimeCorrDelDateForDC: function  call zb020k01.GET_DC_DEL_DATE(?,?,?) ")
       //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.DATE)
      //set Input parameters
      stmt.setInt(2, dcNum)
      stmt.setDate(3, DateUtil.toSqlDate(ordDay))
      stmt.setDate(4, DateUtil.toSqlDate(delDay))
      // Execute the procedure call 
       stmt.execute()
      val msg = stmt.getDate(1)
      println(msg)
      msg
    } catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if(con!=null)con.close()
    } //end of finally
  } //end of calLeadtimeCorrDelDateForDC
   
  
   /**
   * To validate given dc del date
   */
  
   def checkvalidDelDateForDC(dcNum:Int,  ordDate:Date,delDay: Date): (String,String) = {
     var stmt: CallableStatement = null
     val con = RootApp.datasource.getConnection()
    
    /** Get the In Memory Article Information */
    try {
      stmt = con.prepareCall("{call zb020k01.VALIDATE_DC_DEL_DATE(?,?,?,?)}")
      log.debug(" checkvalidDelDateForDC: procedure  call zb020k01.VALIDATE_DC_DEL_DATE(?,?,?,?) ")
      
     //set Input parameters
      stmt.setInt(1, dcNum)
      stmt.setDate(2, DateUtil.toSqlDate(ordDate))
      stmt.setDate(3, DateUtil.toSqlDate(delDay))
      //set out parameters
      
      stmt.registerOutParameter(4, java.sql.Types.DATE)
        

      // Execute the procedure call 
       stmt.execute()
      var nextValidDate= DateUtil.df.parse(DateUtil.df.format(stmt.getDate(4)))
      val validOrNot = if(DateUtil.isSameDay(delDay, nextValidDate)) "true" else "false"
      
      (validOrNot,DateUtil.df.format(nextValidDate))
    } catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    } //end of finally
  } //end of checkvalidDelDateForDC

  def setOIFilterInfo(delDay: String, projId: Long, userID: String, storeGroupID: String) = {
    filterEnty.deliveryDaySID_=(delDay)
    filterEnty.projektID = (projId.toInt)
    filterEnty.userID_=(userID)
    if (storeGroupID != null && storeGroupID.nonEmpty) { filterEnty.storeGroupID_=(Option(storeGroupID.toInt)) } else filterEnty.storeGroupID = None
    filterEnty.isFromOI = true
  }

  val getProSlIdQry = """ select projekt_vl_xd_id as proslid from zb_projekte_vl_xd where projekt_xd_id = ? """

  def updateBBXDStatusQuery(ordNums: String) = """ UPDATE zb_bestellung SET bestell_status = ?, 
  																			LETZ_AEND_DAT 		= sysdate,
  																			aend_pers_nr		= ?
		  															WHERE tid IN (""" + ordNums + """)	"""
  val updateBBXDEXPStatusQuery = """ select distinct zbkz.tid 
												    FROM zb_bestellung dist,
												         zb_bkz_verteilung zbkz,
												         zb_projekte_vl_xd prosl,
												         ZB_VL sl
												   WHERE dist.tid  = zbkz.tid_lief
												        AND dist.projekt_xd_id=prosl.projekt_xd_id
												        AND prosl.vl_id=sl.vl_id
    													AND dist.bestell_dat = TRUNC(?)
												        AND dist.liefer_dat = TRUNC(?)
    													AND dist.erste_zweite_lief_kz=?
  														AND sl.hier_lfd=?
    													AND dist.PROJEKT_XD_ID = ?
												        AND dist.bestell_typ = ? """

  val getBBXDOrdNumQuery = """ select distinct dist.tid as ordNum 
  											FROM zb_bestellung dist,
										         zb_bkz_verteilung zbkz,
										         zb_projekte_vl_xd prosl,
										         ZB_VL sl
										    WHERE dist.tid=zbkz.tid_lief
										        and dist.projekt_xd_id=prosl.projekt_xd_id
										        and prosl.vl_id=sl.vl_id
										       	and sl.hier_lfd=?
										        AND dist.bestell_dat = TRUNC(?)
										        AND dist.liefer_dat = TRUNC(?)
  												AND dist.PROJEKT_XD_ID = ?
    											and dist.erste_zweite_lief_kz = ? """

  val getExpContronId = """
		  SELECT t_export_steuerung_xd_id as ecId
						 FROM ZB_t_export_steuerung_xd 
						 WHERE liefer_dat = ?
						 AND bestell_dat= ?
						 AND exp_typ = ?
						 AND erste_zweite_lief_kz = ?
						 AND vl_hier_lfd = ?
						 AND project_xd_id = ? """

  val insertExportQuery = """
		  insert into ZB_t_export_steuerung_xd 
		  									(T_EXPORT_STEUERUNG_XD_ID,
											bestell_dat,
											liefer_dat,
											status,
											erste_zweite_lief_kz,
											exp_typ,
											project_xd_id,
											vl_hier_lfd,
											erst_pers_nr,
											erst_dat,
											aend_pers_nr,
											letz_aend_dat) 
															values(
																 ?	-- ecId
																,?	-- order date
																,?	-- del date
																,?	-- status
																,?	-- flag
																,?	--exp_type
																,?	-- project iD
																,?	--slHierLfd
																,?	-- created person
																,sysdate	-- created date
																,?	-- modified person
																,sysdate -- last modified date
																	)
       						"""

  val getSuplrOrderNoQry = """SELECT DISTINCT sto.bestell_nr ordNo,sto.tid tid
										FROM zb_bestellung sto
										 
										WHERE 1=1
		  								AND TRUNC(sto.bestell_dat)   =TRUNC(?)
										AND TRUNC(sto.liefer_dat)    =TRUNC(?)
    									AND sto.projekt_xd_id 		= ? 
										--AND sto.erste_zweite_lief_kz =?
										AND sto.lief_nr              =?
									--	AND sl.hier_lfd             = ?
    									and sto.lager_lief_nr       = ?
										AND sto.bestell_typ         IN (?) 
                                       -- AND sto.status              = ?   
    									 """

  val qry4OrdBy = """ order by ordNo  """

  /*Qury to check the supplier exist Or not exist*/
  def getSuppQry = {
    var query = ""
    filterEnty.storeGroupID.isDefined match {
      case true => query = getSuplrOrderNoQry + " AND sto.status =  \'" + filterEnty.storeGroupID.get.toString + "\' "
      case false => query = getSuplrOrderNoQry + " AND sto.status is null "
    }

    filterEnty.isFromOI match {
      case false => query = query + " AND sto.erste_zweite_lief_kz   = " + filterEnty.cutOffTime
      case true => /* not required to apped cutoff time where clause b'cause delday will derive the order */
    }
    query = query + qry4OrdBy
    log.debug(" getSuppQry => " + query)
    query
  } // end of getSuppQry  

  val getPaxdSuplrOrderNoQry = """SELECT DISTINCT sto.bestell_nr ordNo,sto.tid tid
										FROM zb_bestellung sto,
									--	  zb_lief_bestellung zlb,
										  zb_bestellung dist,
										  zb_bkz_verteilung zbkz
									--	  ZB_VL sl
    
										WHERE sto.tid               = zbkz.tid_lief
										AND dist.tid                =zbkz.tid
									--	AND zlb.tid                 =zbkz.tid_lief
		  								AND TRUNC(sto.bestell_dat)   =TRUNC(?)
										AND TRUNC(sto.liefer_dat)    =TRUNC(?)
    									AND sto.projekt_xd_id 		= ? 
										AND sto.erste_zweite_lief_kz =?
										AND sto.lief_nr              =?
									--	AND sl.hier_lfd             = ?
    									and sto.lager_lief_nr       = ?
      									and dist.hier_lfd           in (?)
    									order by ordNo """

  def getStoreDisbQry(tid: String) = {
    val StoreDisbQry = """ SELECT DISTINCT zbkz.tid tid
										FROM zb_bkz_verteilung zbkz
										WHERE  zbkz.tid_lief is null
                    					AND zbkz.tid in (""" + tid + """)
                    					AND zbkz.projektartikel_xd_id = ? """
    StoreDisbQry
  }

  val updateOrdQty = """update zb_bkz_verteilung
								set akt_menge_1=?,
      							 	aend_pers_nr = ? ,
      								letz_aend_dat = sysdate  
								where tid = ?
                					and tid_lief=?
									and projektartikel_xd_id= ? """

  val updateStockDisbQry = """ UPDATE zb_bkz_verteilung
    									SET status_export_store            = ? ,
    										status_export_mdls               = ? ,
    										letz_aend_dat                    = sysdate
									WHERE tid = ?
    								and   tid_lief = ?
    								and akt_menge_1 > 0 """

  val getStockDisbQry = """ SELECT DISTINCT distributionarticle.tid as tid ,
       										 distributionarticle.tid_lief as tid_lief
									  FROM zb_bestellung distributionOrder,
									    zb_bkz_verteilung distributionArticle,
									    zb_bestellung stockOrder,
									    zb_lief_bestellung stockArticle,
									    zb_projektartikel_xd projectArticle,
									    zb_projekte_xd project,
									    zb_projekte_vl_xd proj_vl,
									    zb_vl vl
									  WHERE distributionOrder.tid                          = distributionArticle.tid
									  AND stockOrder.tid                                   = stockArticle.tid
									  AND stockArticle.tid                                 = distributionArticle.tid_lief
									  AND stockArticle.projektartikel_xd_id                = distributionArticle.projektartikel_xd_id
									  AND projectArticle.projektartikel_xd_id              = distributionArticle.projektartikel_xd_id
									  AND project.projekt_xd_id                            = projectArticle.projekt_xd_id
									  AND project.projekt_xd_id                            = proj_vl.projekt_xd_id
									  AND stockOrder.projekt_vl_xd_id                      = proj_vl.projekt_vl_xd_id
									  AND vl.vl_id                                         = proj_vl.vl_id
    								  AND stockOrder.bestell_typ                           = ?
									  AND vl.hier_lfd                                      = ?
									  AND project.projekt_xd_id                            = ?
									  AND distributionOrder.bestell_dat                    = TRUNC(?)
									  AND distributionOrder.liefer_dat                     = TRUNC(?)
									  AND distributionOrder.erste_zweite_lief_kz           = ?
									  AND (distributionOrder.bestell_typ                   = ?
									  OR distributionOrder.bestell_typ                     = ?
									  OR distributionOrder.bestell_typ                     = ?)
									  AND distributionArticle.status_export_store          = ?
									  AND distributionArticle.status_export_mdls           = ? """

  val updateBUBPQry = """ update zb_lief_bestellung
								set ek_preis_eur=?,
                					ek_preis_ukz=?,
                					ek_preis=?,
      							 	aend_pers_nr = ? ,
      								letz_aend_dat = sysdate  
								where tid = ?
                    				and projektartikel_xd_id=?"""
    
  /* BUBP Permanent: UFM-457 */ 
    val validTillQry =  """  
                        SELECT   trunc(gueltig_ab) valid_From, trunc(gueltig_bis) valid_To
                            FROM ma_var_lief_dat
                             WHERE 1 = 1
                               AND art_nr = ?
                               AND var = ?
                               AND lief_nr = ?
                               AND trunc(sysdate+1) between gueltig_ab and gueltig_bis
                    """

  val delPriceQry = """ delete from  zb_lief_bestellung zlb
						where  zlb.tid = ?
						and zlb.projektartikel_xd_id = ? """

  val delDistQry = """  delete from  zb_bkz_verteilung dist
						where dist.tid = ?
  						and  dist.tid_lief = ?
						and dist.projektartikel_xd_id = ? """
  val delStockDistQry = """  delete from  zb_bkz_verteilung dist
						where dist.tid = ?
  						and dist.tid_lief = ?
						and dist.projektartikel_xd_id = ? """

  val insertParentRecordQry = """insert into ZB_BESTELLUNG 
									    				    (
									    					 TID
									    					,bestell_typ
									    					,bestell_dat
									    					,liefer_dat
															,ERSTE_ZWEITE_LIEF_KZ
									    					,LAGER_LIEF_NR
									    			--	,status
									    					,PROJEKT_VL_XD_ID
									    					,hier_lfd
									    					,erst_pers_nr
									    					,erst_dat
									    					,aend_pers_nr
									    					,letz_aend_dat
									    					)  
									    					values (
											    					?  --TID_seqid
											    				   ,?  --bestell type BBST
											                       ,trunc(?)  --orderdate
											                       ,?  --deliverydate
											    				   ,?  -- cutt off time
											    				   ,?  -- DC No
											    			--	   ,?  -- status
											    				   ,?  --ProSLID
									    						   ,?  -- Store Hlfd
											    				   ,?  --CreatedPerson
											    				   ,sysdate --OrderCreationdate
											    				   ,?  --ModifiedPerson
											    				   ,sysdate  --LastModifieddate
											    				  )	"""
  val insertChildRecordQry = """  insert into zb_bkz_verteilung 
										    				    (
										    					 TID
										    					,art_nr
										    					,var
										    					,gebi_nr
																,subsys_art_nr
										    					,soll_menge_1
													            ,soll_menge_2
													            ,soll_menge_3
													            ,soll_menge_4
  																,miab_menge
										    					,vielfach_kz
										    					,gesperrt
										    					,verteil_kz
      															,erst_pers_nr
										    					,erst_dat
										    					,aend_pers_nr
										    					,letz_aend_dat
      															,projektartikel_xd_id
										    					)  
										    					values (
												    					?  --TID_seqid from ZB_bestellung
												    				   ,?  --art_nr
													                   ,?  --var
													                  ,?  --gebi
												    				   ,?  -- subsys
												    				   ,?  -- soll_meng_1
													                   ,?  -- soll_meng_2
													                   ,?  -- soll_meng_3
													                   ,?  -- soll_meng_4
												    				   ,?  -- DCMoq
												    				   ,?  --vielfach_kz nned to know about this 1
										    						   ,? -- gesperrt  0
      																   ,? -- verteil_kz  0
												    				   ,? -- created persion
												    				   ,sysdate  --OrderCreationdate
												    				   ,?  -- last modified person
												    				   ,sysdate  --LastModifieddate
      																   ,? -- project art id
												    				  )	"""
  val getStoreOrderQry = """  select tid from zb_bestellung  
											where	bestell_typ = ?
													and erste_zweite_lief_kz = ?
													and lager_lief_nr = ? 
													and hier_lfd = ?
    												and bestell_dat = trunc(?)
													and liefer_dat = trunc(?)
													and projekt_vl_xd_id =?
													AND ROWNUM    = 1 """

  val updateOrdersStmt = """ UPDATE zb_lief_bestellung oa 
  										SET verteilte_menge = 
											        (SELECT SUM (CASE 
											                       WHEN wa_box > 0 THEN wa_box * miab_menge 
											                       WHEN wa_menge IS NOT NULL THEN wa_menge  
											                       ELSE   NVL (akt_menge_1, 0) 
											                            + NVL (akt_menge_2, 0) 
											                            + NVL (akt_menge_3, 0) 
											                            + NVL (akt_menge_4, 0) 
											                     END )  
							           FROM zb_bkz_verteilung sa 
							          WHERE sa.tid_lief = oa.tid 
							            AND sa.art_nr = oa.art_nr 
							            AND sa.var = oa.var 
							            AND sa.gebi_nr = oa.gebi_nr), 
			  						AEND_PERS_NR = ?, letz_aend_dat = ?
  								WHERE  oa.tid = ?
			                    and oa.projektartikel_xd_id = ?  
   """

  /* val insertStockDistQry = """insert into zb_bkz_verteilung 
										    				    (
										    					 TID
                                   								,tid_lief
										    					,art_nr
										    					,var
										    					,gebi_nr
																,subsys_art_nr
										    					,soll_menge_1
													            ,soll_menge_2
													            ,soll_menge_3
													            ,soll_menge_4
						                                        ,akt_menge_1
						                                        ,akt_menge_2
						                                        ,akt_menge_3
						                                        ,akt_menge_4
										    					,miab_menge
										    					,vielfach_kz
										    					,gesperrt
										    					,verteil_kz
							                                    ,export_nummer
							                                    ,status_export_store
							                                    ,status_export_mdls
      															,erst_pers_nr
										    					,erst_dat
										    					,aend_pers_nr
										    					,letz_aend_dat
      															,projektartikel_xd_id
                                    
										    					)  
										    					values (
    																   ?   -- TID seqid
												    				   ,?  --TID_LIEF seqid from ZB_bestellung
												    				   ,?  --art_nr
													                   ,?  --var
													                   ,?  --gebi
												    				   ,?  -- subsys
												    				   ,?  -- soll_meng_1
													                   ,?  -- soll_meng_2
													                   ,?  -- soll_meng_3
													                   ,?  -- soll_meng_4
												    				   ,?  -- akt_menge_1
													                   ,?  -- akt_menge_2
													                   ,?  -- akt_menge_3
													                   ,?  -- akt_menge_4
												    				   ,?  -- DCMoq
												    				   ,?  --vielfach_kz nned to know about this 1
										    						   ,? -- gesperrt  0
      																   ,? -- verteil_kz  0
								                                       ,?  --export_nummer 1
								                                       ,? --status_export_store NEW
								                                       ,? --status_export_mdls NEW
												    				   ,? -- created persion
												    				   ,sysdate  --OrderCreationdate
												    				   ,?  -- last modified person
												    				   ,sysdate  --LastModifieddate
      																   ,? -- project art id
												    				  )	"""
*/
  val insertNewSuplrOrdQry = """ insert into ZB_BESTELLUNG 
									    				    (
									    					 TID
                                							,bestell_nr
									    					,bestell_typ
									    					,bestell_dat
									    					,liefer_dat
															,ERSTE_ZWEITE_LIEF_KZ
                              								,lief_nr
									    					,LAGER_LIEF_NR
									    					,bestell_status
									    					,projekt_xd_id
									    					,fax_status
									    					,erst_pers_nr
									    					,erst_dat
									    					,aend_pers_nr
									    					,letz_aend_dat
                                ,status  
                                ,hier_lfd 
                                ,eksg_xd_id 
									    					)  
									    					values (
											    				    ?   -- TID_seqid
								                                   ,?  -- bestell_nr
								                                   ,?  -- bestell type BBST
								                                   ,trunc(?)  -- orderdate
								                                   ,?  -- deliverydate
											    				   ,?  -- cutt off time
											    				   ,?  -- Suplr No
    															   ,?  -- DC No
											    				   ,?  -- bestell_status
											    				   ,?  -- proID
									    						   ,?  -- Fax Status
											    				   ,?  -- CreatedPerson
											    				   ,sysdate --OrderCreationdate
											    				   ,?  --ModifiedPerson
											    				   ,sysdate  --LastModifieddate
                                                                   ,? 
                                                                   ,?
                                                                   ,?
											    				  )	 """

  val insertDistQry = """ insert into zb_bkz_verteilung 
										    				    (
										    					 TID
                                   								,tid_lief
										    					,art_nr
										    					,var
										    					,gebi_nr
																,subsys_art_nr
										    					,soll_menge_1
													            ,soll_menge_2
													            ,soll_menge_3
													            ,soll_menge_4
						                                        ,akt_menge_1
						                                        ,akt_menge_2
						                                        ,akt_menge_3
						                                        ,akt_menge_4
										    					,miab_menge
										    					,vielfach_kz
										    					,gesperrt
										    					,verteil_kz
							                                    ,export_nummer
							                                    ,status_export_store
							                                    ,status_export_mdls
      															,erst_pers_nr
										    					,erst_dat
										    					,aend_pers_nr
										    					,letz_aend_dat
      															,projektartikel_xd_id
    															,markt_bestell_nr_1
    															,markt_bestell_pos_1
                                    
										    					)  
										    					values (
    																   ?   -- TID seqid
												    				   ,?  --TID_LIEF seqid from ZB_bestellung
												    				   ,?  --art_nr
													                   ,?  --var
													                   ,?  --gebi
												    				   ,?  -- subsys
												    				   ,?  -- soll_meng_1
													                   ,?  -- soll_meng_2
													                   ,?  -- soll_meng_3
													                   ,?  -- soll_meng_4
												    				   ,?  -- akt_menge_1
													                   ,?  -- akt_menge_2
													                   ,?  -- akt_menge_3
													                   ,?  -- akt_menge_4
												    				   ,?  -- DCMoq
												    				   ,?  --vielfach_kz nned to know about this 1
										    						   ,? -- gesperrt  0
      																   ,? -- verteil_kz  0
								                                       ,?  --export_nummer 1
								                                       ,? --status_export_store NEW
								                                       ,? --status_export_mdls NEW
												    				   ,? -- created persion
												    				   ,sysdate  --OrderCreationdate
												    				   ,?  -- last modified person
												    				   ,sysdate  --LastModifieddate
      																   ,? -- project art id
    																   ,? -- markt_bestell_nr_1
    																   ,? -- markt_bestell_pos_1
												    				  )	"""

  val updateDistQry4Del = """ update zb_bkz_verteilung
									set tid_lief= ?, --TID_LIEF seqid from ZB_bestellung
									akt_menge_1 = ?,	-- akt_menge_1
									akt_menge_2 = ?,	-- akt_menge_2
									akt_menge_3 = ?,	-- akt_menge_3
									akt_menge_4 = ?,	-- akt_menge_4
									export_nummer = ?,	--export_nummer 1
									status_export_store = ?,	--status_export_store NEW
									status_export_mdls = ?,	--status_export_mdls NEW
									--erst_pers_nr = ?,	  -- created persion
									--erst_dat = sysdate,	  --OrderCreationdate
									aend_pers_nr = ?, 	  -- last modified person 
									letz_aend_dat = sysdate  --LastModifieddate
    								where tid = ? -- Store TID seqid
									and projektartikel_xd_id = ? -- project art id 
									and tid_lief = ?
    								 """

  val updateDistQry4Add = """ update zb_bkz_verteilung
									set tid_lief= ?, --TID_LIEF seqid from ZB_bestellung
									akt_menge_1 = ?,	-- akt_menge_1
									akt_menge_2 = ?,	-- akt_menge_2
									akt_menge_3 = ?,	-- akt_menge_3
									akt_menge_4 = ?,	-- akt_menge_4
									export_nummer = ?,	--export_nummer 1
									status_export_store = ?,	--status_export_store NEW
									status_export_mdls = ?,	--status_export_mdls NEW
									--erst_pers_nr = ?,	  -- created persion
									--erst_dat = sysdate,	  --OrderCreationdate
									aend_pers_nr = ?, 	  -- last modified person 
									letz_aend_dat = sysdate --LastModifieddate
		  							where tid = ? -- Store TID seqid
									and projektartikel_xd_id = ? -- project art id 
  									and tid_lief is null --update tid_lief null record
    								and rownum < 2  """

  val insertSuplrPriceQry = """insert into zb_lief_bestellung 
										    				    (
										    					 TID
      														,art_nr
										    					,var
										    					,gebi_nr
													        ,erst_pers_nr
										    					,erst_dat
										    					,aend_pers_nr
										    					,letz_aend_dat
                                  ,projektartikel_xd_id
                                  ,mrp 
                                  ,ststz  
                                  ,EK_MWST
                                  ,HSN
                                  ,CGST
                                  ,SGST
                                  ,IGST
                                  ,CESS
                                     
										    					)  
										    					values (
      																	?           -- TID seqid
												    				   ,?           -- art_nr
													             ,?           -- var
													             ,?           -- gebi
												    				   ,?           -- created persion
												    				   ,sysdate     -- OrderCreationdate
												    				   ,?           -- last modified person
												    				   ,sysdate     -- LastModifieddate
      																 ,?           -- project art id
                                       ,?           -- mrp
                                       ,?           -- vat
                                       ,?           -- EK_MWST (vat indicator)
                                       ,?           -- HSN
                                       ,?           -- CGST
                                       ,?           -- SGST
                                       ,?           -- IGST
                                       ,?           -- CESS   
												    				  )	"""

  
  val newOrdNrQuery = """ select HBJ_SEQ02.nextval + (c02k01.C02P02_GET_PAR_N('ZB','BEST_NR_ADD', 99000000 )-1) ordNr from dual """  
  val ordersCheckQry = """ select distinct tid_lief tidLief from zb_bkz_verteilung where tid = ? and projektartikel_xd_id = ? and (tid_lief = ? OR tid_lief is null) """
  val ordersCountQry = """ select distinct(tid_lief) from zb_bkz_verteilung where tid = ? and projektartikel_xd_id = ? """

  def lagecyOrdCheckQry(tids: String) = """ select markt_bestell_art_xd_id ,tid_lief  from zb_bkz_verteilung where tid = ? and projektartikel_xd_id = ? and tid_lief  in (""" + tids + """)"""

  val updateStFixedQry = """ update  zb_bkz_verteilung set verteil_kz = ?,AEND_PERS_NR = ?, letz_aend_dat = ? where tid = ? and projektartikel_xd_id = ?  """
  val lockStockOrdersQry = """ update  zb_lief_bestellung set pers_nr_sperr = ?,AEND_PERS_NR = ?, letz_aend_dat = ? where tid = ? and projektartikel_xd_id = ?  """
  val isMDLSExpAllow4PuarQry = """ select hold_mdls_exp as ExpAllow from zb_eksg_xd where eksg = ? """
    
   val artQry = """select art_nr,var,gebi_nr from zb_lief_bestellung where tid = ? and art_nr = ? and var = ? and gebi_nr = ?"""
   val update_IBC_KZ_Query = """
    UPDATE zb_projektartikel_xd SET
          ibc_kz = ?,
          aend_pers_nr =?,
        --  letz_aend_dat =sysdate, performance issue resolve
          LETZ_AEND_DAT_IBC = sysdate
          WHERE projektartikel_xd_id =?
    """
   
   val eksgCheckQry = """ select eksg_xd_id as eksg_xd_id from zb_eksg_xd where eksg = ? """
   
}