package net.metrosystems.ufm.common.webservice.vto

import java.util.Date
import java.math.BigDecimal
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.suppliercommunication.entity.OrderEntity
import scala.collection.JavaConversions.asJavaList
import java.sql.{ Connection, PreparedStatement, CallableStatement, ResultSet, SQLException }
import java.math.BigInteger
import java.text.SimpleDateFormat
import java.sql.Statement

class VTOOrdersSupplierExchangeGlue {

  def getResponse4GivenSuppliers(orders: List[JsonOrder]): ResponseAllEnty = {
    var con: Connection = null
    val responseAllEnty = new ResponseAllEnty()
    val responseList = ListBuffer[ResponseEnty]()
    var orderMap = Map[Long, Map[Int, (Long, Long)]]()
    try {
      con = RootApp.datasource.getConnection
      con.setAutoCommit(false)
      val vtoSupplierList = getVTOSuppList(con)
      orders.foreach(orderEnty => {
        val responseEnty = new ResponseEnty()
        try {
          //1.
          (vtoSupplierList.contains(orderEnty.getSupplier)) match {
            case true => {
              val orderType = getOrderType(orderEnty.getOrderNumber, con)
              val (suppNo, count) = isValidOrderPosition(orderEnty.getOrderNumber, orderEnty.getArtNumber, orderEnty.getVar, orderEnty.getBundle, orderType, con)
              //2. 
              if (count == 1) {
                //3.
                if (vtoSupplierList.contains(suppNo)) {
                  //4.
                  if (suppNo != orderEnty.getSupplier) {
                    val vtoOrderPositionInfo = getOrderPositionInfo(orderEnty.getOrderNumber, orderEnty.getArtNumber, orderEnty.getVar, orderEnty.getBundle, con)
                    val suppList = getArtSuppList(vtoOrderPositionInfo.orderNo, vtoOrderPositionInfo.art, vtoOrderPositionInfo.varient, vtoOrderPositionInfo.gebi, con)
                    //5.
                    if (suppList.contains(orderEnty.getSupplier)) {
                      orderType match {
                        case RootAppConstants.STOC_TYP =>
                      val(orderNo, tid) =   (!orderMap.isEmpty && orderMap.isDefinedAt(orderEnty.getOrderNumber)) match {
                            case true =>
                              orderMap.get(orderEnty.getOrderNumber) match {
                                case Some(x) =>
                                  x.get(orderEnty.getSupplier) match {
                                    case Some(ele) => insertArticleRecords(ele._2, ele._1, vtoOrderPositionInfo, con); (ele._1, ele._2)
                                    case None =>
                                      val (orderNo, tid) = createStockOrder(vtoOrderPositionInfo, orderEnty.getSupplier, con)
                                      orderMap += (orderEnty.getOrderNumber.toLong -> Map(orderEnty.getSupplier -> (orderNo, tid)))
                                      (orderNo, tid)
                                  }
                                case None =>
                                  val (orderNo, tid) = createStockOrder(vtoOrderPositionInfo, orderEnty.getSupplier, con)
                                  orderMap += (orderEnty.getOrderNumber.toLong -> Map(orderEnty.getSupplier -> (orderNo, tid)))
                                  (orderNo, tid)
                              }
                            case false =>
                              val (orderNo, tid) = createStockOrder(vtoOrderPositionInfo, orderEnty.getSupplier, con)
                              orderMap += (orderEnty.getOrderNumber.toLong -> Map(orderEnty.getSupplier -> (orderNo, tid)))
                              (orderNo, tid)
                          }
                          //val (orderNo, tid) = createStockOrder(vtoOrderPositionInfo, orderEnty.getSupplier, con)
                          doUpdateNewStocOrder(vtoOrderPositionInfo, orderNo, con)
                          val flatEntyList = getTid4StockOrder(orderNo, con)
                          flatEntyList.foreach(enty => {
                            val map4StocOrder = getidMap((enty.ord_tid, enty.projArtId), con)
                            if (enty.distQty > 0) insertStockDistRecords(map4StocOrder, tid, con)
                            doDelete(enty, con)
                            /**
                             * only when  all the articles are deleted from the order then
                             * update the bestell_status column in  zb_bestellung to 'PRE_DEL'
                             */

                            if (canOrdDel(enty.ord_tid, orderType, con)) {
                              canOrdDel4(enty.ordNo, con)
                            } // end of if 
                            updateStatus4PreOrd(con, enty.ordNo)
                            updatePreOrders(enty.newOrdNo, enty.ordDay, con)
                            updatePreOrdArtStatus(enty, con)
                            con.commit()
                            responseEnty.setStatus(RootAppConstants.WS_STATUS_SUCCESS)
                            responseEnty.setReason(RootAppConstants.NEW_ORDER + enty.newOrdNo)
                            responseEnty.setJsonOrder(orderEnty)
                            responseList.+=(responseEnty)
                          })
                        case RootAppConstants.BBSU_TYP | RootAppConstants.RUSU_TYP =>
                           val(orderNo, tid) =   (!orderMap.isEmpty && orderMap.isDefinedAt(orderEnty.getOrderNumber)) match {
                            case true =>
                              orderMap.get(orderEnty.getOrderNumber) match {
                                case Some(x) =>
                                  x.get(orderEnty.getSupplier) match {
                                    case Some(ele) => insertRUSHChildRecord(ele._2, vtoOrderPositionInfo, con); (ele._1, ele._2)
                                    case None =>
                                      val (orderNo, tid) = createBBXDORRUSHOrder(vtoOrderPositionInfo, orderEnty.getSupplier, orderType, con)
                                      orderMap += (orderEnty.getOrderNumber.toLong -> Map(orderEnty.getSupplier -> (orderNo, tid)))
                                      (orderNo, tid)
                                  }
                                case None =>
                                  val (orderNo, tid) = createBBXDORRUSHOrder(vtoOrderPositionInfo, orderEnty.getSupplier, orderType, con)
                                  orderMap += (orderEnty.getOrderNumber.toLong -> Map(orderEnty.getSupplier -> (orderNo, tid)))
                                  (orderNo, tid)
                              }
                            case false =>
                              val (orderNo, tid) = createBBXDORRUSHOrder(vtoOrderPositionInfo, orderEnty.getSupplier, orderType, con)
                              orderMap += (orderEnty.getOrderNumber.toLong -> Map(orderEnty.getSupplier -> (orderNo, tid)))
                              (orderNo, tid)
                          }
                         // val (orderNo, tid) = createBBXDORRUSHOrder(vtoOrderPositionInfo, orderEnty.getSupplier, orderType, con)
                          updateNewOrderNumber(vtoOrderPositionInfo, orderNo, con)
                          val map4BBXDRUSHOrder = getidMap((vtoOrderPositionInfo.tid, vtoOrderPositionInfo.projArtikel_xd_id), con)
                          insertDistAndStRecords(map4BBXDRUSHOrder, tid, vtoOrderPositionInfo, con)
                          doDeleteBBXDRUSHArt(vtoOrderPositionInfo, con)
                          if (canOrdDel(vtoOrderPositionInfo.tid, orderType, con)) {
                            canOrdDel4(vtoOrderPositionInfo.orderNo, con)
                          } // end of if 

                          updateStatus4BBXDRUSH(vtoOrderPositionInfo, con)
                          updatePreOrders(orderNo, vtoOrderPositionInfo.orderDate, con)
                          updateBBXDRUSHOrdDistStatus(orderNo, vtoOrderPositionInfo.projArtikel_xd_id, con)
                          con.commit()
                          responseEnty.setStatus(RootAppConstants.WS_STATUS_SUCCESS)
                          responseEnty.setReason(RootAppConstants.NEW_ORDER + orderNo)
                          responseEnty.setJsonOrder(orderEnty)
                          responseList.+=(responseEnty)
                        case _ => ""
                      }

                    } else {
                      responseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
                      responseEnty.setReason(RootAppConstants.WS_TARGET_SUPPLIER)
                      responseEnty.setJsonOrder(orderEnty)
                      log.info(s"The article: ${orderEnty.getArtNumber} and variant: ${orderEnty.getVar} and bundle: ${orderEnty.getBundle} and supplier: ${orderEnty.getSupplier} and ordernum:${orderEnty.getOrderNumber} is failed to exchange:" + RootAppConstants.WS_TARGET_SUPPLIER)
                      responseList.+=(responseEnty)
                    }

                  } else {
                    responseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
                    responseEnty.setReason(RootAppConstants.ws_SOURCE_TARGET_SUP_NOT_SAME)
                    responseEnty.setJsonOrder(orderEnty)
                    log.info(s"The article: ${orderEnty.getArtNumber} and variant: ${orderEnty.getVar} and bundle: ${orderEnty.getBundle} and supplier: ${orderEnty.getSupplier} and ordernum:${orderEnty.getOrderNumber} is failed to exchange:" + RootAppConstants.ws_SOURCE_TARGET_SUP_NOT_SAME)
                    responseList.+=(responseEnty)
                  }
                } else {
                  responseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
                  responseEnty.setReason(RootAppConstants.WS_SOURCE_SUP_NOT_TO_TYP)
                  responseEnty.setJsonOrder(orderEnty)
                  log.info(s"The article: ${orderEnty.getArtNumber} and variant: ${orderEnty.getVar} and bundle: ${orderEnty.getBundle} and supplier: ${orderEnty.getSupplier} and ordernum:${orderEnty.getOrderNumber} is failed to exchange:" + RootAppConstants.WS_SOURCE_SUP_NOT_TO_TYP)
                  responseList.+=(responseEnty)
                }
              } else {
                responseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
                responseEnty.setReason(RootAppConstants.WS_ORDER_POSITION_INVALID)
                responseEnty.setJsonOrder(orderEnty)
                log.info(s"The article: ${orderEnty.getArtNumber} and variant: ${orderEnty.getVar} and bundle: ${orderEnty.getBundle} and supplier: ${orderEnty.getSupplier} and ordernum:${orderEnty.getOrderNumber} is failed to exchange:" + RootAppConstants.WS_ORDER_POSITION_INVALID)
                responseList.+=(responseEnty)
              }
            }
            case false =>
              responseEnty.setReason(RootAppConstants.WS_TARGET_SUP_NOT_TO_TYP)
              responseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
              responseEnty.setJsonOrder(orderEnty)
              log.info(s"The article: ${orderEnty.getArtNumber} and variant: ${orderEnty.getVar} and bundle: ${orderEnty.getBundle} and supplier: ${orderEnty.getSupplier} and ordernum:${orderEnty.getOrderNumber} is failed to exchange:" + RootAppConstants.WS_TARGET_SUP_NOT_TO_TYP)
              responseList.+=(responseEnty)
          }

        } catch {
          case e: Exception => {
            responseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
            responseEnty.setReason(e.getMessage())
            responseEnty.setJsonOrder(orderEnty)
            log.info(s"The article: ${orderEnty.getArtNumber} and variant: ${orderEnty.getVar} and bundle: ${orderEnty.getBundle} and supplier: ${orderEnty.getSupplier} and ordernum:${orderEnty.getOrderNumber} is failed to exchange:" + e.getMessage())
            responseList.+=(responseEnty)
            con.rollback()
          }
        }
      })

    } catch {
      case e: Exception => {
        log.error("getResponse4GivenSuppliers() has Failed")

      }
    } finally {
      if (con != null) con.close()
    }
    responseAllEnty.setOrders(asJavaList(responseList))
    responseAllEnty
  }

  /** getting all VTO suppliers list from DB*/
  def getVTOSuppList(con: Connection): HashMap[Int, (String, Int)] = {
    val vtoSuppList = HashMap[Int, (String, Int)]()
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      log.debug("Get VTOSuppList Qry " + vtoSupQry)
      pStmt = con.prepareStatement(vtoSupQry)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        vtoSuppList.+=(rs.getInt("vtoSup") -> (rs.getString("suppType"), rs.getInt("wsFlag")))
      }
    } catch {
      case e: Exception => {
        log.error("getVTOSuppList() has Failed")
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    vtoSuppList
  }

  def getOrderType(orderNum: Long, con: Connection): String = {
    var pStmt: PreparedStatement = null
    var orderType: String = ""
    try {
      pStmt = con.prepareStatement("select bestell_typ as ordertype from ZB_BESTELLUNG where bestell_nr=?")
      pStmt.setLong(1, orderNum)
      val rs = pStmt.executeQuery()
      if (rs.next) {
        orderType = rs.getString("ordertype")
      }
      if (rs != null) rs.close()
    } catch {
      case e: Exception       => log.error("getOrderType Failed() has Failed")
      case sqle: SQLException => log.error("getOrderType Failed() has Failed")
    } finally {
      if (pStmt != null) pStmt.close()
    }
    orderType
  }

  def getHierLfd(tid: Long, con: Connection): (Int, Int) = {
    var pStmt: PreparedStatement = null
    var hier_lfd, project_vl_xd_id: Int = 0
    try {
      pStmt = con.prepareStatement("select hier_lfd, PROJEKT_VL_XD_ID from ZB_BESTELLUNG where TID=?")
      pStmt.setLong(1, tid)
      val rs = pStmt.executeQuery()
      if (rs.next) {
        hier_lfd = rs.getInt("hier_lfd")
        project_vl_xd_id = rs.getInt("PROJEKT_VL_XD_ID")
      }
      if (rs != null) rs.close()
    } catch {
      case e: Exception       => log.error("getHierLfd Failed() has Failed")
      case sqle: SQLException => log.error("getHierLfd Failed() has Failed")
    } finally {
      if (pStmt != null) pStmt.close()
    }
    (hier_lfd, project_vl_xd_id)
  }

  def isValidOrderPosition(orderNum: Long, artNo: Int, varient: Int, gebi: Int, orderType: String, con: Connection): (Int, Int) = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var suppNo, count = 0
    val query = orderType match {
      case RootAppConstants.STOC_TYP => validPositionCheckQry
      case RootAppConstants.BBSU_TYP | RootAppConstants.RUSU_TYP => validPositionCheckQry4BBXD
      case _ => ""
    }
    try {
      pStmt = con.prepareStatement(query)
      pStmt.setLong(1, orderNum)
      pStmt.setInt(2, artNo)
      pStmt.setInt(3, varient)
      pStmt.setInt(4, gebi)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        suppNo = rs.getInt("suppNo")
        count = rs.getInt("cnt")
      }
    } catch {
      case e: Exception => {
        log.error("isValidOrderPosition() has Failed")
        throw new CustomExceptions(RootAppConstants.VALIDATING_ORD_POSITION_FAILED)
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    (suppNo, count)
  } // end of isValidOrderPosition

  def getOrderPositionInfo(orderNum: Long, artNo: Int, varient: Int, gebi: Int, con: Connection): VTOOrderPositionInfo = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var vtoOrderPositionInfo: VTOOrderPositionInfo = null
    try {
      pStmt = con.prepareStatement(getOrderPositionInfoQry) 
      pStmt.setLong(1, orderNum)
      pStmt.setInt(2, artNo)
      pStmt.setInt(3, varient)
      pStmt.setInt(4, gebi)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        vtoOrderPositionInfo = VTOOrderPositionInfo(rs.getLong("TID"), rs.getLong("BESTELL_NR"), rs.getInt("LIEF_NR"), rs.getInt("LAGER_LIEF_NR"),
          rs.getDate("LIEFER_DAT"), rs.getInt("EKSG_XD_ID"), rs.getLong("PROJEKT_XD_ID"), rs.getInt("PROJEKT_VL_XD_ID"),
          rs.getInt("ART_NR"), rs.getInt("VAR"), rs.getInt("GEBI_NR"), rs.getInt("SUBSYS_ART_NR"),
          rs.getFloat("BESTELL_MENGE"), rs.getFloat("verteilte_menge"), rs.getInt("PROJEKTARTIKEL_XD_ID"), rs.getString("BESTELL_TYP"), rs.getDate("BESTELL_DAT"),
          rs.getInt("ERSTE_ZWEITE_LIEF_KZ"), rs.getString("STATUS"), rs.getString("BESTELL_STATUS"), rs.getInt("BESTELL_ART"),
          rs.getString("FAX_STATUS"))
        vtoOrderPositionInfo.setEK_Pries_Eur_=(rs.getFloat("EK_PREIS_EUR"))
        vtoOrderPositionInfo.setMRP_=(rs.getFloat("MRP"))
        vtoOrderPositionInfo.setSTSTZ_=(rs.getFloat("STSTZ"))
        vtoOrderPositionInfo.setEK_MWST_=(rs.getInt("EK_MWST"))
        vtoOrderPositionInfo.setHSN_=(rs.getString("HSN"))
        vtoOrderPositionInfo.setCGST_=(rs.getFloat("CGST"))
        vtoOrderPositionInfo.setIGST_=(rs.getFloat("IGST"))
        vtoOrderPositionInfo.setSGST_=(rs.getFloat("SGST"))
        vtoOrderPositionInfo.setCESS_=(rs.getFloat("CESS"))
      }
    } catch {
      case e: Exception => {
        log.error("getOrderPositionInfo() has Failed")
        throw new CustomExceptions(RootAppConstants.ORDER_POSITION_INFO_FAILED)
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    vtoOrderPositionInfo
  } //end of getOrderPositionInfo()

  def getArtSuppList(orderNum: Long, artNo: Int, varient: Int, gebi: Int, con: Connection): ListBuffer[Int] = {
    var count = 0
    var supList = ListBuffer[Int]()
    var prstCheck, prstIns, prstTempIns: PreparedStatement = null
    try {
      prstCheck = con.prepareStatement(isRecExistQueryInTemp)
      prstCheck.setInt(1, artNo)
      prstCheck.setInt(2, varient)
      prstCheck.setInt(3, gebi)
      val resultSet = prstCheck.executeQuery()
      if (resultSet.next()) {
        count = resultSet.getInt("cnt")
      }
      if (resultSet != null) resultSet.close
      if (count == 0) {
        prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
        /** Inserting filtered articles into temp table and joining with the article supplier master data tables */
        prstIns.setInt(1, artNo)
        prstIns.setInt(2, varient)
        prstIns.setInt(3, gebi)
        prstIns.executeUpdate()
      }
      /** Insert supplier info  data into temp table "zb_temp_artvargebi_supp" from ma_hier_var_gebi_lief_dat table for the filtered articles.*/
      prstTempIns = con.prepareStatement(artvargebiSuppQry)
      prstTempIns.executeUpdate()
      val prst = con.prepareStatement(artSuppHeaderQry)
      prst.setInt(1, artNo)
      prst.setInt(2, varient)
      prst.setInt(3, gebi)
      prst.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
      val rs = prst.executeQuery()
      while (rs.next()) {
        supList += rs.getInt("suppNr")
      }
      if (rs != null) rs.close()
    } catch {

      case sqlE: SQLException => {
        log.error("getArtSuppList for a given filter criteria is failed:", sqlE)
        throw new CustomExceptions(RootAppConstants.SUPPLIER_FAILED)
      }
      case e: Throwable => {
        log.error("getArtSuppList for a given filter criteria is failed:", e)
        throw new CustomExceptions(RootAppConstants.SUPPLIER_FAILED)
      }

    } finally {
      if (prstCheck != null) prstCheck.close()
      if (prstIns != null) prstIns.close()
      if (prstTempIns != null) prstTempIns.close()
    }
    supList
  }

  def createStockOrder(orderInfo: VTOOrderPositionInfo, suppNo: Int, con: Connection) = {
    var insertQuery: String = ""
    var ordNrTidPstmt, pstmt: PreparedStatement = null
    var TID, ordNr = -1L
    var isOrdExist = false
    try {
      /* Get the required insert query to insert records in zb_bestellung */
      insertQuery = getInsertHeaderTabQuery
      pstmt = con.prepareStatement(insertQuery)
      ordNrTidPstmt = con.prepareStatement(OrdNrTidQuery)
      val ordNrAndTID = getOrdNrAndTid(orderInfo, con, ordNrTidPstmt)
      ordNrAndTID._1 match {
        case true => {
          ordNr = ordNrAndTID._2; TID = ordNrAndTID._3; isOrdExist = true
        }
        case false => {
          /** Get the TID  from the sequence  */
          TID = getTid(con)
          /** Get the Order Number  from the sequence  */
          ordNr = getOrdNr(con)
          pstmt.setLong(1, TID) // ZB.TID
          pstmt.setLong(2, ordNr) // ZB.BESTELL_NR  		      
          pstmt.setDate(3, DateUtil.toSqlDate(orderInfo.delday)) // ZB.LIEFER_DAT
          pstmt.setInt(4, suppNo) // ZB.LIEF_NR
          pstmt.setInt(5, orderInfo.dcNo) // ZB.LAGER_LIEF_NR
          pstmt.setInt(6, orderInfo.eksg_xd_id)
          pstmt.setLong(7, orderInfo.projectId) //zb_bestellung.projekt_xd_id	  		      
          pstmt.setInt(8, orderInfo.project_vl_xd_id.toInt) //zb_bestellung.projekt_vl_xd_id
          //To set the maintenance fields 
          pstmt.setString(9, "WS_SUP_EXG")
          pstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
          pstmt.setString(11, "WS_SUP_EXG")
          pstmt.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date()))

          val flag = pstmt.executeUpdate()
          //To execute the query to insert a record
          isOrdExist = (flag > 0)
        }
      }
      if (isOrdExist && TID != -1 && ordNr != -1) {
        /*
 		   * Insert or update the articles into zb_lief_bestellung table
		   */
        val result = insertArticleRecords(TID, ordNr, orderInfo, con)

      }
    } catch {
      case sqlE: SQLException => {
        log.error("createStockOrder is failed:", sqlE)
        // result = -1
        throw new CustomExceptions(RootAppConstants.CREATE_STOCK_ORD_FAILED)
      }
      case e: Throwable => {
        log.error("createStockOrder is failed:", e)
        // result = -1
        throw new CustomExceptions(RootAppConstants.CREATE_STOCK_ORD_FAILED)
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (ordNrTidPstmt != null) ordNrTidPstmt.close()
    }
    (ordNr, TID)
  }

  def createBBXDORRUSHOrder(orderInfo: VTOOrderPositionInfo, suppNo: Int, orderType: String, con: Connection): (Long, Long) = {
    var pstmtHead: PreparedStatement = null
    var TID, ordNr = -1L
    try {
      pstmtHead = con.prepareStatement(query4DistHeaderIns)
      val result = getExistingTID(orderInfo, suppNo, orderType, con)
      result match {
        case -1 =>
          TID = getTid(con)
          ordNr = genRUSHOrderNumber(con)
          pstmtHead.setLong(1, TID)
          pstmtHead.setLong(2, ordNr)
          pstmtHead.setString(3, RootAppConstants.RUSU_TYP)
          pstmtHead.setDate(4, DateUtil.toSqlDate(orderInfo.delday))
          pstmtHead.setInt(5, suppNo)
          pstmtHead.setInt(6, orderInfo.dcNo)
          pstmtHead.setObject(7, null)
          pstmtHead.setString(8, RootAppConstants.STATUS_NEW)
          pstmtHead.setString(9, null)
          pstmtHead.setLong(10, orderInfo.projectId)
          pstmtHead.setObject(11, null)
          pstmtHead.setObject(12, null)
          pstmtHead.setObject(13, RootApp.vl_HierLfd)
          pstmtHead.setString(14, RootAppConstants.FAX_STATUS)
          pstmtHead.setString(15, "WS_SUP_EXG")
          pstmtHead.setTimestamp(16, DateUtil.utilDateToSqlTimestamp(new Date()))
          pstmtHead.setString(17, "WS_SUP_EXG")
          pstmtHead.setTimestamp(18, DateUtil.utilDateToSqlTimestamp(new Date()))
          pstmtHead.setInt(19, orderInfo.eksg_xd_id)
          pstmtHead.execute()
        case _ =>
      }

      isArticleExistInLiefBestellung(TID, orderInfo.projArtikel_xd_id, con) match {
        case -1 =>
          insertRUSHChildRecord(TID, orderInfo, con)
         /* pstmtRUSUChild = con.prepareStatement(query4RUSUChildTab)
          pstmtRUSUChild.setLong(1, TID)
          pstmtRUSUChild.setLong(2, orderInfo.art)
          pstmtRUSUChild.setLong(3, orderInfo.varient)
          pstmtRUSUChild.setLong(4, orderInfo.gebi)
          pstmtRUSUChild.setLong(5, orderInfo.subsysNo)
          pstmtRUSUChild.setFloat(6, orderInfo.getEK_Pries_Eur)
          pstmtRUSUChild.setString(7, "WS_SUP_EXG")
          pstmtRUSUChild.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))
          pstmtRUSUChild.setString(9, "WS_SUP_EXG")
          pstmtRUSUChild.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
          pstmtRUSUChild.setInt(11, orderInfo.projArtikel_xd_id)
          pstmtRUSUChild.setFloat(12, orderInfo.getMRP)
          pstmtRUSUChild.setFloat(13, orderInfo.getSTSTZ)
          pstmtRUSUChild.setInt(14, orderInfo.getEK_MWST)
          pstmtRUSUChild.setString(15, orderInfo.getHSN)
          pstmtRUSUChild.setFloat(16, orderInfo.getCGST)
          pstmtRUSUChild.setFloat(17, orderInfo.getSGST)
          pstmtRUSUChild.setFloat(18, orderInfo.getIGST)
          pstmtRUSUChild.setFloat(19, orderInfo.getCESS)
          pstmtRUSUChild.execute()*/
        case _ =>
      }
    } catch {
      case sqlE: SQLException => log.error("createBBXDORRUSHOrder is failed:", sqlE)
      case e: Throwable       => log.error("createBBXDORRUSHOrder is failed:", e)
    } finally {
      if (pstmtHead != null) pstmtHead.close()
     // if (pstmtRUSUChild != null) pstmtRUSUChild.close()
    }
    (ordNr, TID)
  }
  
  def insertRUSHChildRecord(tid: Long, orderInfo: VTOOrderPositionInfo, con: Connection, isDelDate: Boolean=false)={
    var pstmtRUSUChild: PreparedStatement = null
    try {
      pstmtRUSUChild = con.prepareStatement(query4RUSUChildTab)
      pstmtRUSUChild.setLong(1, tid)
      pstmtRUSUChild.setLong(2, orderInfo.art)
      pstmtRUSUChild.setLong(3, orderInfo.varient)
      pstmtRUSUChild.setLong(4, orderInfo.gebi)
      pstmtRUSUChild.setLong(5, orderInfo.subsysNo)
      pstmtRUSUChild.setFloat(6, orderInfo.getEK_Pries_Eur)
      pstmtRUSUChild.setString(7, if(isDelDate) RootAppConstants.WS_DEL_DATE_USER else "WS_SUP_EXG")
      pstmtRUSUChild.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))
      pstmtRUSUChild.setString(9, if(isDelDate) RootAppConstants.WS_DEL_DATE_USER else "WS_SUP_EXG")
      pstmtRUSUChild.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
      pstmtRUSUChild.setInt(11, orderInfo.projArtikel_xd_id)
      pstmtRUSUChild.setFloat(12, orderInfo.getMRP)
      pstmtRUSUChild.setFloat(13, orderInfo.getSTSTZ)
      pstmtRUSUChild.setInt(14, orderInfo.getEK_MWST)
      pstmtRUSUChild.setString(15, orderInfo.getHSN)
      pstmtRUSUChild.setFloat(16, orderInfo.getCGST)
      pstmtRUSUChild.setFloat(17, orderInfo.getSGST)
      pstmtRUSUChild.setFloat(18, orderInfo.getIGST)
      pstmtRUSUChild.setFloat(19, orderInfo.getCESS)
      pstmtRUSUChild.execute()
    } catch {
      case sqlE: SQLException => log.error("insertRUSHChildRecord is failed:", sqlE)
      case e: Throwable       => log.error("insertRUSHChildRecord is failed:", e)
    } finally { if (pstmtRUSUChild != null) pstmtRUSUChild.close() }
  }

  def doUpdateNewStocOrder(orderInfo: VTOOrderPositionInfo, newOrderNo: Long, con: Connection, isDelDate: Boolean=false): Int = {
    var result = 0
    var pstmtOrdChild: PreparedStatement = null
    try {
      pstmtOrdChild = con.prepareStatement(updQry4StocOrd) //zb_lief_bestellung  
      pstmtOrdChild.setLong(1, newOrderNo)
      /* To set the auditing fields */
      pstmtOrdChild.setString(2, if(isDelDate) RootAppConstants.WS_DEL_DATE_USER else "WS_SUP_EXG")
      pstmtOrdChild.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))

      /* where Clause  */
      pstmtOrdChild.setLong(4, orderInfo.orderNo)
      pstmtOrdChild.setInt(5, orderInfo.projArtikel_xd_id)

     result = pstmtOrdChild.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("doupdateNewStocOrder() SQL operation is failed: ", sqlE)
        result = -1
        throw new CustomExceptions(RootAppConstants.UPDATING_NEW_ORDNO_FAILED)
      }
      case e: Throwable => {
        log.error("doupdateNewStocOrder() operation is failed: ", e)
        result = -1
        throw new CustomExceptions(RootAppConstants.UPDATING_NEW_ORDNO_FAILED)
      }
    } finally {
      /* do finally operations */
      if (pstmtOrdChild != null) pstmtOrdChild.close()

    } //end of try

    result
  }

  def updateNewOrderNumber(orderInfo: VTOOrderPositionInfo, newOrderNo: Long, con: Connection,isDelDate: Boolean=false) = {
    var result = 0
    var pstmtOrdChild: PreparedStatement = null
    try {
      pstmtOrdChild = con.prepareStatement(updateQry4BBXDRUSHOrd) //zb_lief_bestellung  updateQry4BBXDRUSHOrd
      pstmtOrdChild.setLong(1, newOrderNo)
      /* To set the auditing fields */
      pstmtOrdChild.setString(2, if(isDelDate) RootAppConstants.WS_DEL_DATE_USER else "WS_SUP_EXG")
      pstmtOrdChild.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))

      /* where Clause  */
      pstmtOrdChild.setLong(4, orderInfo.tid)
      pstmtOrdChild.setInt(5, orderInfo.projArtikel_xd_id)

      pstmtOrdChild.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("updateNewOrderNumber() SQL operation is failed: ", sqlE)
        result = -1
        throw new CustomExceptions(RootAppConstants.UPDATING_NEW_ORDNO_FAILED)
      }
      case e: Throwable => {
        log.error("updateNewOrderNumber() operation is failed: ", e)
        result = -1
        throw new CustomExceptions(RootAppConstants.UPDATING_NEW_ORDNO_FAILED)
      }
    } finally {
      /* do finally operations */
      if (pstmtOrdChild != null) pstmtOrdChild.close()

    } //end of try

    result

  }

  /**
   * To get the ordNr and  Tid    for the existing orders key
   */
  def getOrdNrAndTid(orderInfo: VTOOrderPositionInfo, con: Connection, pstmt: PreparedStatement): (Boolean, Long, Long) = {
    var TID, ordNr = -1L
    var isOrdExist = false
    try {
      pstmt.setInt(1, orderInfo.suppNo) // lief_nr
      pstmt.setInt(2, orderInfo.dcNo) //lager_lief_nr
      pstmt.setDate(3, DateUtil.toSqlDate(orderInfo.delday)) //liefer_dat
      pstmt.setLong(4, orderInfo.projectId) //projekt_xd_id
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        ordNr = rs.getLong("ordNr")
        TID = rs.getLong("tid")
        isOrdExist = true
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case e: Exception =>
        log.error("getOrdNrAndTid is failed", e)
        throw e
    }
    (isOrdExist, ordNr, TID)
  } //end of getOrdNrAndTid

  /**
   * Generate TID  for the table ZB_BESTELLUNG
   */
  def getTid(con: Connection): Long = {
    var seq: Long = -1;
    var pstmt: PreparedStatement = null
    try {
      if (con != null) {
        pstmt = con.prepareStatement(newTIDQuery)
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("tid")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getTid is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getTid is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    } //end of try
    seq
  } //end of getTid

  /**
   * Generate new order number
   */
  def getOrdNr(con: Connection): Long = {
    var seq: Long = -1;
    var pstmt: PreparedStatement = null
    try {
      if (con != null) {
        pstmt = con.prepareStatement(newOrdNrQuery)
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("ordNr")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getOrdNr is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getOrdNr is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    } //end of try
    seq
  } //end of getOrdNr

  def insertArticleRecords(TID: Long, ordNr: Long, orderInfo: VTOOrderPositionInfo, con: Connection, isDelDate: Boolean=false) = {
    var updArtPstmt, inserOrdArtPstmt: PreparedStatement = null
    var insertOrdArtRecQuery = ""
    var result = 0
    try {
      val isArtRecExists = isRecExists(TID, ordNr, orderInfo, con)
      val ordQty = orderInfo.ordQty
      val distQty = orderInfo.distQty
      isArtRecExists match {
        case true => {
          updArtPstmt = con.prepareStatement(updateQuery)
          /*
				   * Updating the order qty and price
				   */
          updArtPstmt.setFloat(1, ordQty) // quantity update 

          /* To set the maintenance fields */
          updArtPstmt.setString(2, if(isDelDate) RootAppConstants.WS_DEL_DATE_USER else "WS_SUP_EXG")
          updArtPstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))

          /*
				   * where Clause 
				   */
          updArtPstmt.setInt(4, orderInfo.art)
          updArtPstmt.setInt(5, orderInfo.varient)
          updArtPstmt.setInt(6, orderInfo.gebi)
          updArtPstmt.setLong(7, TID)

          /* To execute the query to update a record*/
          result = updArtPstmt.executeUpdate()
        }
        case false => {
          insertOrdArtRecQuery = getInsertZLBTabQuery
          inserOrdArtPstmt = con.prepareStatement(insertOrdArtRecQuery)
          inserOrdArtPstmt.setLong(1, TID)
          inserOrdArtPstmt.setLong(2, ordNr)
          inserOrdArtPstmt.setInt(3, orderInfo.art)
          inserOrdArtPstmt.setInt(4, orderInfo.varient)
          inserOrdArtPstmt.setInt(5, orderInfo.gebi)
          inserOrdArtPstmt.setInt(6, orderInfo.subsysNo)
          inserOrdArtPstmt.setFloat(7, ordQty) // bestell_menge
          inserOrdArtPstmt.setObject(8, null)

          /* To set the maintenance fields */
          inserOrdArtPstmt.setString(9, if(isDelDate) RootAppConstants.WS_DEL_DATE_USER else "WS_SUP_EXG")
          inserOrdArtPstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
          inserOrdArtPstmt.setString(11, if(isDelDate) RootAppConstants.WS_DEL_DATE_USER else "WS_SUP_EXG")
          inserOrdArtPstmt.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date()))
          inserOrdArtPstmt.setFloat(13, distQty)
          inserOrdArtPstmt.setInt(14, orderInfo.projArtikel_xd_id)
          inserOrdArtPstmt.executeUpdate()
        }
      }
    } catch {

      case sqlE: SQLException => {
        log.error("insertArticleRecords operation is failed: ", sqlE)
        result = -1
        throw new CustomExceptions(RootAppConstants.ORD_POSITION_INS_UPD_FAILED + " " + sqlE.toString)
      }
      case e: Throwable => {
        log.error("insertArticleRecords operation is failed: ", e)
        result = -1
        throw new CustomExceptions(RootAppConstants.ORD_POSITION_INS_UPD_FAILED + " " + e.toString)
      }

    } finally {
      /* do finally operations */
      if (inserOrdArtPstmt != null) inserOrdArtPstmt.close()
      if (updArtPstmt != null) updArtPstmt.close()

    }

    result
  }

  /*
  * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
  */
  def isRecExists(parentTID: Long, ordId: Long, orderInfo: VTOOrderPositionInfo, con: Connection): Boolean = {
    var result = false;
    var pstmt: PreparedStatement = null
    try {
      if (con != null) {
        pstmt = con.prepareStatement(isRecExistQuery)
        pstmt.setLong(1, parentTID)
        pstmt.setLong(2, ordId)
        pstmt.setInt(3, orderInfo.art)
        pstmt.setInt(4, orderInfo.varient)
        pstmt.setInt(5, orderInfo.gebi)

        var rs = pstmt.executeQuery()
        while (rs.next()) {
          val cnt = rs.getInt("cnt")
          if (cnt > 0) result = true
        } //end of while	
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("isRecExists is failed:", sqlE)
        throw new CustomExceptions(RootAppConstants.ORD_POSITION_IS_EXIST_FAILED + " " + sqlE.toString)
      }
      case e: Throwable => {
        log.error("isRecExists is failed:", e)
        throw new CustomExceptions(RootAppConstants.ORD_POSITION_IS_EXIST_FAILED + " " + e.toString)
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of isRecExists

  def getTid4StockOrder(ordNr: Long, con: Connection): ListBuffer[VTOOrderFlatEnty] = {
    var rs: ResultSet = null
    var pstmt: PreparedStatement = null
    var lbEntities = new ListBuffer[VTOOrderFlatEnty]()
    try {
      pstmt = con.prepareStatement(tid4StockOrder)
      pstmt.setLong(1, ordNr)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        var phyQty = rs.getFloat("PhyQty")
        if (rs.wasNull()) phyQty = Float.NaN
        val vtoFlatEnty = VTOOrderFlatEnty(
          rs.getInt("ordNo"),
          rs.getString("ordType"),
          rs.getDate("ordDay"),
          rs.getDate("delDay"),
          rs.getInt("suppNo"),
          rs.getString("suppName"),
          rs.getInt("dcNo"),
          rs.getLong("projId"),
          rs.getInt("ord_tid"),
          rs.getInt("artNo"),
          rs.getInt("varNo"),
          rs.getInt("gebiNr"),
          rs.getInt("subSysNo"),
          phyQty,
          rs.getFloat("ordQty"),
          rs.getFloat("distQty"),
          rs.getFloat("price"),
          rs.getInt("projArtId"),
          rs.getString("articleStatus"),
          rs.getString("ordStatus"),
          rs.getFloat("ordQty"),
          rs.getFloat("price"))
        vtoFlatEnty.wws_head_status = (rs.getInt("wws_status_head"))
        vtoFlatEnty.wws_child_status = (rs.getInt("wws_status_child"))
        vtoFlatEnty.oldDelDay = (rs.getDate("oldDelDay"))
        vtoFlatEnty.newOrdNo = (rs.getInt("newOrdNo"))
        vtoFlatEnty.vorbest_id = (rs.getLong("oldOrdNr"))
        lbEntities.append(vtoFlatEnty)
      }
    } catch {
      case e: Exception => {
        log.error("error while executing getEntities in supplier exchange", e)
        throw new CustomExceptions(RootAppConstants.ORD_POSITION_DATA_FAILED)
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    }
    lbEntities
  }

  def getidMap(artTuple: (Long, Int), con: Connection): HashMap[(Int, Int), (Int, Int, Int, Int, Int, Int, Int, Long, Long, Int, String, String)] = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var tidTuple = new HashMap[(Int, Int), (Int, Int, Int, Int, Int, Int, Int, Long, Long, Int, String, String)]()
    try {
      pstmt = con.prepareStatement(getTidsToDeleteDistribution)
      pstmt.setLong(1, artTuple._1)
      pstmt.setInt(2, artTuple._2)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        val tid = rs.getInt("tid")
        val tid_lief = rs.getInt("tid_lief")
        val artNr = rs.getInt("ART_NR")
        val varNr = rs.getInt("VAR")
        val gebi_nr = rs.getInt("gebi_nr")
        val subsys_art_nr = rs.getInt("subsys_art_nr")
        val soll_menge_1 = rs.getInt("soll_menge_1")
        val akt_menge_1 = rs.getInt("akt_menge_1")
        val markt_bestell_pos_1 = rs.getLong("markt_bestell_pos_1")
        val markt_bestell_nr_1 = rs.getLong("markt_bestell_nr_1")
        val projektartikel_xd_id = rs.getInt("projektartikel_xd_id")
        val bestellung_zugeordnet = rs.getInt("bestellung_zugeordnet")
        val status_export_store = rs.getString("status_export_store")
        val status_export_mdls = rs.getString("status_export_mdls")

        tidTuple += ((tid, projektartikel_xd_id) -> (tid_lief, artNr, varNr, gebi_nr, subsys_art_nr, soll_menge_1, akt_menge_1, markt_bestell_pos_1, markt_bestell_nr_1, bestellung_zugeordnet, status_export_store, status_export_mdls))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getidMap() SQL operation is failed ")
        throw new CustomExceptions(RootAppConstants.ORD_DISTRIBUTION_INFO_FAILED)
      }
      case e: Throwable => {
        log.error("getidMap() operation is failed ")
        throw new CustomExceptions(RootAppConstants.ORD_DISTRIBUTION_INFO_FAILED)
      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    }
    log.info(" gettidTuple completed" + tidTuple)
    tidTuple
  } // tidTuple

  /**To add stock order, insert new records in zb_bkz_verteilung with combination of store tid  and stock order tid_lief values*/
  def insertStockDistRecords(list: HashMap[(Int, Int), (Int, Int, Int, Int, Int, Int, Int, Long, Long, Int, String, String)], tid_lief: Long, con: Connection, isDelDate: Boolean=false): Int = {
    var result = 0
    val pstmtChild: PreparedStatement = con.prepareStatement(query4DistChildTab)
    try {
      list.foreach { ele =>
        log.debug("insertStockDistRecords" + query4DistChildTab)
        pstmtChild.setLong(1, ele._1._1)
        pstmtChild.setLong(2, tid_lief)
        pstmtChild.setInt(3, ele._2._2)
        pstmtChild.setInt(4, ele._2._3)
        pstmtChild.setInt(5, ele._2._4)
        pstmtChild.setInt(6, ele._2._5)
        log.info(ele._2._6 + "------------------------------------soll_menge----------------------------")
        pstmtChild.setInt(7, ele._2._6)
        log.info(ele._2._7 + "---------------------------ake_menge-------------------------------------")
        pstmtChild.setInt(8, ele._2._7)
        pstmtChild.setLong(9, ele._2._8)
        pstmtChild.setLong(10, ele._2._9)
        pstmtChild.setString(11, ele._2._11) //status_export_store
        pstmtChild.setString(12, ele._2._12) //status_export_mdls

        /* To set the maintenance fields */
        pstmtChild.setString(13, if(isDelDate) RootAppConstants.WS_DEL_DATE_USER else "WS_SUP_EXG") //ERST_PERS_NR
        pstmtChild.setTimestamp(14, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
        pstmtChild.setString(15, if(isDelDate) RootAppConstants.WS_DEL_DATE_USER else "WS_SUP_EXG") //AEND_PERS_NR
        pstmtChild.setTimestamp(16, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT

        pstmtChild.setInt(17, ele._1._2) // PROJEKTARTIKEL_XD_ID
        pstmtChild.setInt(18, ele._2._10) // BESTELLUNG_ZUGEORDNET
        pstmtChild.addBatch()
      }
      var lrt = pstmtChild.executeBatch()

      /*set back the difference  qty in zb_lief_bestellung.verteilte_menge column*/
      var updQty = 0f

      /*get the  updated new qty  */
      list.foreach(stEle => {
        updQty += (stEle._2._7)
      }) // end of stEle loop          

      /*find the distribution fro the stores and update in stock table */
      val stockDiff = updQty

      /* set back the distribution zb_lief_bestellung */

      setBackStock(stockDiff, tid_lief, list.head._1._2, con)

    } catch {
      case sqlE: SQLException => {
        log.error("insertStockDistRecords operation is failed for SA")
        result = -1
        throw new CustomExceptions(RootAppConstants.NEW_ORD_DISTRIBUTIONS_FAILED)
      }
      case e: Throwable => {
        log.error("insertStockDistRecords operation is failed for SA")
        result = -1
        throw new CustomExceptions(RootAppConstants.NEW_ORD_DISTRIBUTIONS_FAILED)
      }
    } finally {
      if (pstmtChild != null) pstmtChild.close()
    } //end of finally
    result
  }

  def insertDistAndStRecords(list: HashMap[(Int, Int), (Int, Int, Int, Int, Int, Int, Int, Long, Long, Int, String, String)], tid_lief: Long, orderInfo: VTOOrderPositionInfo, con: Connection): Int = {
    var result = 0
    val pstmtHead = con.prepareStatement(query4DistHeaderIns)
    val pstmtChild: PreparedStatement = con.prepareStatement(query4DistChildTab)
    try {
      list.foreach { ele =>
        log.debug("insertStockDistRecords" + query4DistChildTab)
        val tid = getTid(con)
        val (hier_lfd, project_vl_xd_id) = getHierLfd(ele._1._1, con)
        pstmtChild.setLong(1, tid)
        pstmtChild.setLong(2, tid_lief)
        pstmtChild.setInt(3, ele._2._2)
        pstmtChild.setInt(4, ele._2._3)
        pstmtChild.setInt(5, ele._2._4)
        pstmtChild.setInt(6, ele._2._5)
        log.info(ele._2._6 + "------------------------------------soll_menge----------------------------")
        pstmtChild.setInt(7, ele._2._6)
        log.info(ele._2._7 + "---------------------------ake_menge-------------------------------------")
        pstmtChild.setInt(8, ele._2._7)
        pstmtChild.setLong(9, ele._2._8)
        pstmtChild.setLong(10, ele._2._9)
        pstmtChild.setString(11, ele._2._11) //status_export_store
        pstmtChild.setString(12, ele._2._12) //status_export_mdls

        /* To set the maintenance fields */
        pstmtChild.setString(13, "WS_SUP_EXG") //ERST_PERS_NR
        pstmtChild.setTimestamp(14, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
        pstmtChild.setString(15, "WS_SUP_EXG") //AEND_PERS_NR
        pstmtChild.setTimestamp(16, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT

        pstmtChild.setInt(17, ele._1._2) // PROJEKTARTIKEL_XD_ID
        pstmtChild.setInt(18, ele._2._10) // BESTELLUNG_ZUGEORDNET
        pstmtChild.addBatch()
        pstmtHead.setLong(1, tid)
        pstmtHead.setObject(2, null)
        pstmtHead.setString(3, RootAppConstants.RUST_TYP)
        pstmtHead.setDate(4, DateUtil.toSqlDate(orderInfo.delday))
        pstmtHead.setObject(5, null)
        pstmtHead.setInt(6, orderInfo.dcNo)
        pstmtHead.setString(7, RootAppConstants.STATUS_INITIAL)
        pstmtHead.setObject(8, null)
        pstmtHead.setObject(9, null)
        pstmtHead.setObject(10, null)
        pstmtHead.setLong(11, project_vl_xd_id)
        pstmtHead.setInt(12, hier_lfd)
        pstmtHead.setObject(13, RootApp.vl_HierLfd)
        pstmtHead.setObject(14, RootAppConstants.FAX_STATUS)
        pstmtHead.setString(15, "WS_SUP_EXG")
        pstmtHead.setTimestamp(16, DateUtil.utilDateToSqlTimestamp(new Date()))
        pstmtHead.setString(17, "WS_SUP_EXG")
        pstmtHead.setTimestamp(18, DateUtil.utilDateToSqlTimestamp(new Date()))
        pstmtHead.setInt(19, orderInfo.eksg_xd_id)
        pstmtHead.addBatch()
      }
      pstmtHead.executeBatch()
      pstmtChild.executeBatch()
      /*set back the difference  qty in zb_lief_bestellung.verteilte_menge column*/
      var updQty = 0f

      /*get the  updated new qty  */
      list.foreach(stEle => {
        updQty += (stEle._2._7)
      }) // end of stEle loop          

      /*find the distribution fro the stores and update in stock table */
      val stockDiff = updQty

      /* set back the distribution zb_lief_bestellung */

      setBackStock(stockDiff, tid_lief, list.head._1._2, con)

    } catch {
      case sqlE: SQLException => {
        log.error("insertStockDistRecords operation is failed for SA")
        log.info("Exception :" + sqlE)
        result = -1
        throw new CustomExceptions(RootAppConstants.NEW_ORD_DISTRIBUTIONS_FAILED)
      }
      case e: Throwable => {
        log.error("insertStockDistRecords operation is failed for SA")
        result = -1
        throw new CustomExceptions(RootAppConstants.NEW_ORD_DISTRIBUTIONS_FAILED)
      }
    } finally {
      if (pstmtChild != null) pstmtChild.close()
    } //end of finally
    result
  }

  def setBackStock(stockDiff: Float, tid: Long, projArtId: Int, con: Connection): Unit = {
    var pstmt: PreparedStatement = null
    try {
      /*set back the deleted qty in zb_lief_bestellung.verteilte_menge column*/
      log.debug(" SCGLUE() => doDelete()  updQry4SetBackStoc: " + updQry4SetBackStoc)

      log.debug(" setBackStock() => stockDiff: " + stockDiff)
      log.debug(" setBackStock() => tid: " + tid)
      log.debug(" setBackStock() => projArtId: " + projArtId)

      pstmt = con.prepareStatement(updQry4SetBackStoc)
      /* Updating the deleted stoc in  zb_lief_bestellung.verteilte_menge column  */
      pstmt.setFloat(1, stockDiff) // akt_menge_1
      /* To set the auditing fields */
      pstmt.setString(2, "WS_SUP_EXG")
      pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
      /*where clauss*/
      pstmt.setLong(4, tid) // tid_lief
      pstmt.setInt(5, projArtId) // projektartikel_xd_id
      pstmt.execute()
      log.debug(" SCGLUE() => setBackStock()   successfully done .. for tid[ " + tid + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("SCGLUE() =>  setBackStock() SQL operation is failed:", sqlE)
        throw new CustomExceptions(RootAppConstants.ORD_DISTRIBUTION_ZERO_FAILED + " " + sqlE.toString)
      }
      case e: Throwable => {
        log.error("SCGLUE() =>  setBackStock() operation is failed:", e)
        throw new CustomExceptions(RootAppConstants.ORD_DISTRIBUTION_ZERO_FAILED + " " + e.toString)
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
  } // end of setBackStock

  def doDelete(ordEnt: VTOOrderFlatEnty, con: Connection): Int = {
    var result = 0
    var pstmtOrdChild, pstmtAddDel, pstmtDist: PreparedStatement = null
    try {
      pstmtOrdChild = con.prepareStatement(delArtAtOrdQuery) //zb_lief_bestellung
      pstmtAddDel = con.prepareStatement(delAddedArtOrdQuery) //zb_lief_bestellung
      pstmtDist = con.prepareStatement(delArtAtDistQuery) //zb_bkz_verteilung
      val deleteArtList = ListBuffer(ordEnt)
      log.info(" the deleted article list" + deleteArtList)
      var isExcuteDist = false
      var isAddArtExists = false
      var isDelArtExists = false
      deleteArtList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" delArtAtOrdQuery=> " + delArtAtOrdQuery)

          deleteArtList.foreach(artEle => {
            artEle.articleStatus match {
              case RootAppConstants.STATUS_ADD => {
                /**QC31580*/
                /* where Clause  */
                pstmtAddDel.setLong(1, artEle.ordNo)
                pstmtAddDel.setInt(2, artEle.projArtId)
                pstmtAddDel.addBatch()
                isAddArtExists = true

              }
              case _ => {
                /*QC19033*/
                pstmtOrdChild.setFloat(1, artEle.ordQty)
                /* To set the auditing fields */
                //val userId = filterEnty.userID.substring(0, 11)
                pstmtOrdChild.setString(2, "WS_SUP_EXG")
                pstmtOrdChild.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))

                /* where Clause  */
                pstmtOrdChild.setLong(4, artEle.ordNo)
                pstmtOrdChild.setInt(5, artEle.projArtId)
                pstmtOrdChild.addBatch()
                isDelArtExists = true

                /* if at least one distribution exists then update in zb_bkz_verteilung table */
                artEle.distQty > 0 match {
                  case false => log.debug("")
                  case true => {
                    isExcuteDist = true
                    log.debug(" delArtAtDistQuery=> " + delArtAtDistQuery)
                    /* To set the auditing fields */

                    //  val userId = filterEnty.userID.substring(0, 11)
                    pstmtDist.setString(1, "WS_SUP_EXG")
                    pstmtDist.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))

                    /* where Clause  */
                    pstmtDist.setLong(3, artEle.ord_tid)
                    pstmtDist.setInt(4, artEle.projArtId)
                    pstmtDist.setInt(5, artEle.art)
                    pstmtDist.setInt(6, artEle.varient)
                    pstmtDist.setInt(7, artEle.gebi)
                    pstmtDist.addBatch()
                  } // end of inner case 

                }
              }

            } // end of inner match             
          }) // end of article loop

          /* To capture the deleted orders, which will be used in STAS msg while saving*/
          captureDeletedOrders(ordEnt)

          if (isDelArtExists) pstmtOrdChild.executeBatch()
          if (isExcuteDist) pstmtDist.executeBatch()
          if (isAddArtExists) pstmtAddDel.executeBatch()
          log.debug(" article Delete  successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of outer case false
      } // end of outer match            

    } catch {
      case sqlE: SQLException => {
        log.error("doDelete() SQL operation is failed: ", sqlE)
        result = -1
        throw new CustomExceptions(RootAppConstants.ORD_POSITION_STATUS_UPD_FAILED)
      }
      case e: Throwable => {
        log.error("doDelete() operation is failed: ", e)
        result = -1
        throw new CustomExceptions(RootAppConstants.ORD_POSITION_STATUS_UPD_FAILED)
      }
    } finally {
      /* do finally operations */
      if (pstmtOrdChild != null) pstmtOrdChild.close()
      if (pstmtAddDel != null) pstmtAddDel.close()
      if (pstmtDist != null) pstmtDist.close()

    } //end of try
    result
  } // end of  doDelete

  def doDeleteBBXDRUSHArt(orderInfo: VTOOrderPositionInfo, con: Connection) = {
    var prstmt: PreparedStatement = null
    try {
      prstmt = con.prepareStatement(delArtAtDistQuery)
      prstmt.setString(1, "WS_SUP_EXG")
      /* To set the auditing fields */
      //val userId = filterEnty.userID.substring(0, 11)
      prstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))

      /* where Clause  */
      prstmt.setLong(3, orderInfo.tid)
      prstmt.setInt(4, orderInfo.projArtikel_xd_id)
      prstmt.setInt(5, orderInfo.art)
      prstmt.setInt(6, orderInfo.varient)
      prstmt.setInt(7, orderInfo.gebi)
      prstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("doDeleteBBXDRUSHArt() SQL operation is failed: ", sqlE)
        throw new CustomExceptions(RootAppConstants.ORD_POSITION_STATUS_UPD_FAILED)
      }
      case e: Throwable => {
        log.error("doDeleteBBXDRUSHArt() operation is failed: ", e)
        throw new CustomExceptions(RootAppConstants.ORD_POSITION_STATUS_UPD_FAILED)
      }
    } finally {
      if (prstmt != null) prstmt.close()
    }
  }

  // maintains all the deleted orders to avoid discrepencies in STAS distribution
  def captureDeletedOrders(ordEnt: VTOOrderFlatEnty): Unit = {
    ListBuffer(ordEnt).foreach(artEle => {
      RootApp.fillDeleteOrdList4WS(new VTOOrderFlatEnty(
        artEle.ordNo,
        artEle.ordType,
        artEle.ordDay,
        artEle.delDay,
        artEle.suppNo,
        artEle.suppName,
        artEle.dcNo,
        artEle.projectId,
        artEle.ord_tid,
        artEle.art,
        artEle.varient,
        artEle.gebi,
        artEle.subSys,
        0,
        0,
        0,
        0,
        artEle.projArtId,
        artEle.articleStatus,
        artEle.ordStatus,
        0,
        0))
    })

    RootApp.getDeleteOrdList.foreach(Ele => log.debug("deleted article ........" + Ele.art.toString + " " + Ele.ordNo + " " + Ele.ord_tid))
  } //end of captureDeletedOrders

  def canOrdDel(tid: Long, orderType: String, con: Connection): Boolean = {
    var result = false
    var pstmt: PreparedStatement = null
    val query = orderType match {
      case RootAppConstants.STOC_TYP => qry4CheckOrdDel
      case RootAppConstants.BBSU_TYP | RootAppConstants.RUSU_TYP => qry4BBXDRUSHOrdDel
      case _ => ""
    }
    try {
      log.debug("qry4CheckOrdDel :=> " + query)
      pstmt = con.prepareStatement(query)
      pstmt.setLong(1, tid)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        result = if (rs.getInt("cnt") == 0) true else false
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" canOrdDel ()  Getting  tid  failed  :", sqlE)
        throw new CustomExceptions(RootAppConstants.CHECK_POSTION_DEL_FAILED)
      }
      case e: Throwable => {
        log.error(" canOrdDel ()  Getting  tid failed :", e)
        throw new CustomExceptions(RootAppConstants.CHECK_POSTION_DEL_FAILED)
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } // end of canOrdDel 

  def canOrdDel4(orderNum: Long, con: Connection, isDelDate: Boolean=false): Boolean = {
    var result = false
    var pstmt: PreparedStatement = null
    try {
      log.debug("qry4CheckOrdDel :=> " + qry4CheckOrdDel)
      pstmt = con.prepareStatement(delOrdAtOrdQuery) // update zb_bestellung
      log.debug(" delOrdAtOrdQuery=>" + delOrdAtOrdQuery)
      /* To set the auditing fields */
      pstmt.setString(1, if(isDelDate) RootAppConstants.WS_DEL_DATE_USER else "WS_SUP_EXG")
      pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
      /* where Clause  */
      pstmt.setLong(3, orderNum)
      pstmt.execute()
      log.debug(" order  successfully deleted .. for ordNr[ " + orderNum + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("canOrdDel ()  Getting  tid  failed  :", sqlE)
        throw new CustomExceptions(RootAppConstants.DELETE_ORD_POSTION)
      }
      case e: Throwable => {
        log.error("canOrdDel ()  Getting  tid failed :", e)
        throw new CustomExceptions(RootAppConstants.DELETE_ORD_POSTION)
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  }

  /**Export Order maintenance updated Orders*/
  def updateStatus4PreOrd(con: Connection, orderNo: Long) = {
    var pStmt, pStmtHead: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(upStatus4WSPreOrd)
      pStmtHead = con.prepareStatement(updateHeadStatus)
      pStmt.setBigDecimal(1, new BigDecimal(orderNo))
      pStmt.executeUpdate()
      pStmtHead.setBigDecimal(1, new BigDecimal(orderNo))
      pStmtHead.executeUpdate()

    } catch {
      case e: Exception =>
        log.error("updateStatus4PreOrd() has Failed", e)
        throw new CustomExceptions(RootAppConstants.DELETE_ORD_STATUS_UPD_FAILED)
    } finally {
      if (pStmt != null) pStmt.close()
      if (pStmtHead != null) pStmtHead.close()
    }
  }

  def updateStatus4BBXDRUSH(vtoOrderPosition: VTOOrderPositionInfo, con: Connection) = {
    var pStmt, pStmtHead: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(updStatus4WSBBXDRUSHOrd)
      pStmtHead = con.prepareStatement(updateHeadStatus)
      pStmt.setBigDecimal(1, new BigDecimal(vtoOrderPosition.orderNo))
      pStmt.setInt(2, vtoOrderPosition.art)
      pStmt.setInt(3, vtoOrderPosition.varient)
      pStmt.setInt(4, vtoOrderPosition.gebi)
      pStmt.executeUpdate()
      pStmtHead.setBigDecimal(1, new BigDecimal(vtoOrderPosition.orderNo))
      pStmtHead.executeUpdate()

    } catch {
      case e: Exception =>
        log.error("updateStatus4BBXDRUSH() has Failed", e)
        throw new CustomExceptions(RootAppConstants.DELETE_ORD_STATUS_UPD_FAILED)
    } finally {
      if (pStmt != null) pStmt.close()
      if (pStmtHead != null) pStmtHead.close()
    }
  }

  def updatePreOrders(newOrderNum: Long, orderDay: Date, con: Connection) = {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(updatePreOrderQry)
      pStmt.setString(1, RootAppConstants.STATUS_EXP)
      pStmt.setDate(2, DateUtil.toSqlDate(new Date()))
      pStmt.setString(3, "WS_SUP_EXG") // updated persion
      pStmt.setLong(4, newOrderNum)
      pStmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("updatePreOrders() operation is  failed")
        throw new CustomExceptions(RootAppConstants.NEW_ORD_STATUS_UPD_FAILED)
      }
      case e: Exception => {
        log.error("updatePreOrders() operation is failed")
        throw new CustomExceptions(RootAppConstants.NEW_ORD_STATUS_UPD_FAILED)
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } //end of updatePreOrders

  /** update Pre order article status to EXP using preOrderId*/
  def updatePreOrdArtStatus(vtoOrderFlatEnty: VTOOrderFlatEnty, con: Connection) {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(updatePreOrdArtStatusQry)
      pStmt.setString(1, RootAppConstants.STATUS_WWS) // new Exp status
      pStmt.setString(2, "WS_SUP_EXG")
      /** where Clause  */
      pStmt.setLong(3, vtoOrderFlatEnty.projArtId)
      pStmt.setLong(4, vtoOrderFlatEnty.newOrdNo)
      pStmt.executeUpdate()
      log.debug(" article status are updated to EXP done .. for ordNr[ " + vtoOrderFlatEnty.newOrdNo + "]")

    } catch {
      case sqlE: SQLException => {
        log.error("updatePreOrdArtStatus() operation is  failed")
        throw new CustomExceptions(RootAppConstants.NEW_ORD_POSITION_STATUS_UPD_FAILED)
      }
      case e: Exception => {
        log.error("updatePreOrdArtStatus() operation is failed")
        throw new CustomExceptions(RootAppConstants.NEW_ORD_POSITION_STATUS_UPD_FAILED)
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally

  }

  def updateBBXDRUSHOrdDistStatus(newOrderNum: Long, projArtXdId: Long, con: Connection) = {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(updateBBXDRUSHArtQry)
      pStmt.setString(1, RootAppConstants.STATUS_WWS) // new Exp status
      /** where Clause  */
      pStmt.setLong(2, newOrderNum)
      pStmt.setLong(3, projArtXdId)
      pStmt.executeUpdate()

    } catch {
      case sqlE: SQLException => {
        log.error("updateBBXDRUSHOrdDistStatus() operation is  failed")
        throw new CustomExceptions(RootAppConstants.NEW_ORD_POSITION_STATUS_UPD_FAILED)
      }
      case e: Exception => {
        log.error("updateBBXDRUSHOrdDistStatus() operation is failed")
        throw new CustomExceptions(RootAppConstants.NEW_ORD_POSITION_STATUS_UPD_FAILED)
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally

  }

  /* get the existing tid for the supplier and store */
  def getExistingTID(orderInfo: VTOOrderPositionInfo, suppNo: Int, orderType: String, con: Connection): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    var finalQuery = ""
    try {
      if (orderType == RootAppConstants.RUSU_TYP) {
        finalQuery = sqlToFetchExistingTID + checkProjektXdId(orderInfo.projectId)
        finalQuery = finalQuery + " " + checkSupplier(suppNo)
        finalQuery = finalQuery + " " + checkOrdStatus(RootAppConstants.STATUS_NEW, RootAppConstants.STATUS_NOTIFIED)
      }
      if (orderType == RootAppConstants.BBSU_TYP) {
        finalQuery = sqlToFetchExistingTID + checkProjektXdId(orderInfo.projectId)
        finalQuery = finalQuery + " " + checkSupplier(suppNo)
      }
      /*if (bestllTyp == RootAppConstants.RUST_TYP || bestllTyp == RootAppConstants.BBST_TYP) {
        finalQuery = sqlToFetchExistingTID + checkProjektVL(projVLID)
        finalQuery = finalQuery + " " + checkHierLfd(stHierLfd)
      }*/

      pstmt = con.prepareStatement(finalQuery)
      pstmt.setString(1, orderType)
      pstmt.setDate(2, DateUtil.toSqlDate(orderInfo.orderDate)) // distribution order day
      pstmt.setDate(3, DateUtil.toSqlDate(orderInfo.delday)) // distribution delivery day
      pstmt.setInt(4, orderInfo.dcNo)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("tid")
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getExistingTID ()  Getting  tid  failed  :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  getExistingTID ()  Getting  tid failed :", e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    }
    result
  }

  def checkProjektVL(proVlId: Int) = "and zb.projekt_vl_xd_id   = " + proVlId
  def checkHierLfd(storeHierLfd: Int) = "and zb.hier_lfd   = " + storeHierLfd
  def checkSupplier(supplier: Int) = "and zb.lief_nr   = " + supplier
  def checkOrdStatus(ordStatusNew: String, notified: String) = "and (zb.bestell_status  =" + "'" + ordStatusNew + "'" + " or zb.bestell_status = " + "'" + notified + "')"
  def checkOrdStatusRushnotNew(ordStatusNew: String, notified: String, export: String) = "and (zb.bestell_status  =" + "'" + ordStatusNew + "'" + " or zb.bestell_status = " + "'" + export + "'" + " or zb.bestell_status = " + "'" + notified + "')"
  def checkProjektXdId(projektXdId: Long) = "and zb.projekt_xd_id   = " + projektXdId

  /**
   * This method creates RUSH order number
   */
  def genRUSHOrderNumber(con: Connection): Long = {
    var orderNr = 0L
    var stmt: Statement = null
    try {
      stmt = con.createStatement()
      val rs = stmt.executeQuery(rushOrderQuery);
      while (rs.next()) {
        orderNr = rs.getLong(1)
      }
      if (orderNr != 0) {
        orderNr = orderNr.+(getOrdAdditionalInfo(con));
        log.debug(" Generated Order number " + orderNr)
      }
    } catch {
      case e: Exception => {
        log.error("Could not able create RUSH order from unique sequence")
        val now = new Date();
        val uniqueDate = new SimpleDateFormat("yyyyMMWDDD");
        val uniqueTime = new SimpleDateFormat("HHmmssSSS");
        var orderNr = new BigInteger(uniqueDate.format(now)).add(new BigInteger(uniqueTime.format(now)));
        orderNr.longValue()
      }
    }
    orderNr
  }

  /**
   * This method returns order additional Information.
   */
  def getOrdAdditionalInfo(con: Connection): Long = {
    var addVal = 0L
    var stmt: Statement = null;
    try {
      stmt = con.createStatement()
      val rs = stmt.executeQuery(rushOrdAddtnalInfo)
      while (rs.next()) {
        addVal = rs.getLong(1)
      }
      addVal = addVal.-(1)
    } catch {
      case e: Exception => {
        log.error("Has some technical problem in getting order addtional information")
      }
    }
    addVal

  }

  /* To check article is exist in zb_lief_bestellung. returns true if exist otherwise false */
  def isArticleExistInLiefBestellung(tid: Long, projArtXdId: Int, con: Connection): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    try {
      log.debug(" sqlToFetchExistingTID=> " + sqlToChkExistArt)
      pstmt = con.prepareStatement(sqlToChkExistArt)
      pstmt.setLong(1, tid)
      pstmt.setInt(2, projArtXdId)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong(1)
      }
      if (rs != null) rs.close()

    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getExistingTID ()  Getting  tid  failed  :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  getExistingTID ()  Getting  tid failed :", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } // end of isArticleExistInLiefBestellung

  /*Query to get new RUSH order number */
  val rushOrderQuery = """
             SELECT HBJ_SEQ02.nextval FROM dual
      """

  /* query to get RUSH order additional information */
  val rushOrdAddtnalInfo = """
             select c02k01.C02P02_GET_PAR_N('ZB','BEST_NR_ADD', 99000000 ) MD_PLUS from dual 
      """

  val vtoSupQry = """ SELECT LIEF_NR as vtoSup,supp_type suppType, WS_KZ as wsFlag  FROM ZB_supplier """

  val validPositionCheckQry = """
     select zb.LIEF_NR as suppNo, count(*) as cnt
                    from  ZB_BESTELLUNG zb,
                    zb_lief_bestellung zlb  
                    where 1=1
                    And zlb.BESTELL_NR=?
                    And  zlb.ART_NR=?
                    And  zlb.VAR=?
                    And zlb.GEBI_NR=?
                    And zlb.ARTIKEL_STATUS='EXP'
                    And zlb.BESTELL_TYP='STOC'
                    And zb.TID=zlb.TID
                    group by zb.LIEF_NR
    """

  val validPositionCheckQry4BBXD = """
    select DISTINCT o.lief_nr as suppNo,count(distinct sa.subsys_art_nr) as cnt
from zb_bestellung o,zb_bkz_verteilung sa
where 1=1
and o.tid=sa.tid_lief
and o.bestell_typ in ('BBSU','RUSU')
AND o.bestell_status='EXP'
AND sa.status_export_mdls='EXP'
And o.BESTELL_NR=?
And SA.ART_NR=?
And SA.VAR=?
And SA.GEBI_NR=?
and sa.akt_menge_1>0
group by o.lief_nr
   """

  val getOrderPositionInfoQry = """
select zb.TID, zb.BESTELL_NR, zb.BESTELL_TYP, zb.BESTELL_DAT, zb.LIEFER_DAT, zb.ERSTE_ZWEITE_LIEF_KZ,
zb.LIEF_NR, zb.LAGER_LIEF_NR, zb.STATUS, zb.BESTELL_STATUS, zb.BESTELL_ART, zb.PROJEKT_VL_XD_ID, zb.PROJEKT_XD_ID,
zb.FAX_STATUS, zb.EKSG_XD_ID, zlb.ART_NR, zlb.VAR, zlb.GEBI_NR, zlb.SUBSYS_ART_NR, zlb.BESTELL_MENGE, zlb.verteilte_menge, zlb.EK_PREIS_EUR, zlb.PROJEKTARTIKEL_XD_ID, zlb.MRP, zlb.STSTZ, zlb.EK_MWST,
zlb.HSN, zlb.CGST, zlb.IGST, zlb.SGST, zlb.CESS
     from ZB_BESTELLUNG zb,
          ZB_LIEF_BESTELLUNG zlb
     where 1=1
      And zb.BESTELL_NR=?
      And  zlb.ART_NR=? 	
      And  zlb.VAR=?
      And zlb.GEBI_NR=?
      And zb.TID=zlb.TID
    """

  val artvargebiSuppQry = """    
          insert  all into  zb_temp_artvargebi_supp 
        select 
         ma.art_nr
        ,ma.var 
        ,ma.gebi_nr 
        ,ma.lief_nr
        ,ma.sperr_stat
        ,ma.hier_lfd 
        ,ma.gueltig_ab
        ,ma.gueltig_bis
         from ma_hier_var_gebi_lief_dat ma
              ,zb_temp_artvargebi zta
        where   1               = 1  
          AND  ma.art_nr       = zta.art_nr 
        AND ma.var           = zta.var 
        AND ma.gebi_nr       = zta.gebi_nr 
            AND (  ma.hier_lfd =0 OR  ma.hier_lfd IN (SELECT zv.hier_lfd FROM zb_vl zv WHERE  zv.kz_aktiv =1  ) ) 
          AND ma.sperr_stat   =0
                AND  not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = ma.lief_nr)
                AND  not exists  (SELECT ats.wert_von  from am_t_steuerung ats  
                                  where to_number(wert_von) = ma.lief_nr
                                    and  upper(dg_name) like '%MDL%'
                                 )         
    """

  val artSuppHeaderQry = """
     SELECT   distinct
      lief.art_nr             AS artNr
      ,lief.var               AS varNr 
      ,lief.gebi_nr           AS gebiNr
      ,li.lief_nr             AS suppNr 
      ,upper(li.match_name)   AS suppName
      FROM li_lieferant li,  
      li_allg liallg,  
      ma_var_gebi_lief lief,  
      ma_gebinde gebi,
      zb_temp_artvargebi_supp  sperr,  
      zb_temp_artvargebi  zta
      WHERE 1               = 1   
      AND   gebi.art_nr        = lief.art_nr 
      AND gebi.gebi_nr       = lief.gebi_nr 
      AND gebi.kz_ek         = 1 
      
      AND lief.lief_nr       = liallg.lief_nr 
      AND lief.lief_nr       = li.lief_nr 
      AND liallg.loesch_kz   = 0 
      
      AND lief.art_nr        = sperr.art_nr 
      AND lief.var           = sperr.var 
      AND lief.gebi_nr       = sperr.gebi_nr 
      AND lief.lief_nr       = sperr.lief_nr 
  
      AND lief.art_nr        = zta.art_nr 
      AND lief.var           = zta.var 
      AND lief.gebi_nr       = zta.gebi_nr
        AND liallg.lief_art not in('I','L')
      
      AND not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = li.lief_nr)
      AND sperr.sperr_stat   <=2
      AND sperr.art_nr  =?
      AND sperr.var =?
      AND sperr.gebi_nr =?
      And 1=1
      AND ( (?)  BETWEEN trunc(liallg.gueltig_ab) AND trunc(liallg.gueltig_bis)) 
      GROUP By li.lief_nr ,li.match_name,lief.art_nr ,lief.var ,lief.gebi_nr
    """

  val OrdNrTidQuery = """
	    		select bestell_nr  as ordNr
             ,tid         as tid
          from zb_bestellung 
          where  bestell_typ    ='STOC'
          and    bestell_status = 'NEW'
          and    lief_nr        = ?
          and    lager_lief_nr  = ?
          and    liefer_dat     = ?
          and    projekt_xd_id  = ?
	 	"""

  def getInsertHeaderTabQuery: String = {
    val insertPredQuery = """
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
          EKSG_XD_ID,                                                                  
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
          LETZ_AEND_DAT 
		  
    	) values(
    	 ?			--  TID          1
        ,? 			--  BESTELL_NR   2                                                        
        ,'STOC'     --  BESTELL_TYP                                                         
        ,trunc(sysdate) --  BESTELL_DAT                                                        
        ,?          --  LIEFER_DAT   3                                                       
        ,null       --  ERSTE_ZWEITE_LIEF_KZ                                               
        ,?          --  LIEF_NR    4                                                     
        ,?          --  LAGER_LIEF_NR    5                                                  
        ,'INITIAL'  --  STATUS                                                             
        ,'NEW'       --  BESTELL_STATUS                                                     
        ,null       --  BESTELL_ART
        ,?          ---eksg_xd_id6
        ,?          --  PROJEKT_XD_ID    7                                                    
        ,?          --  PROJEKT_VL_XD_ID 8                                                       
        ,null       --  HIER_LFD    (store id)                                              
        ,null       --  HIER_LFD_VL                                                        
        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
        ,null       --  LIEFER_DAT_NAECHST                                                 
        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
        ,null       --  FAX_STATUS                                                         
        ,null       --  KOMMENTAR                                                          
        ,?          --  ERST_PERS_NR  9                                                       
        ,?          --  ERST_DAT      10                                                       
        ,?          --  AEND_PERS_NR  11                                                       
        ,?         --  LETZ_AEND_DAT 12
       
        )
     """
    insertPredQuery
  } //end of getInsertSTASQuery

  /* Query to insert a new PRED record into zb_bestellung. */
  val query4DistHeaderIns = """
						    	insert into ZB_BESTELLUNG(
						          TID,                                                               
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
    							  EKSG_XD_ID 
						    	) values(
						    	 ?			    --  TID          1
						        ,? 			--  BESTELL_NR   2                                                        
						        ,?     --  BESTELL_TYP        3                                                 
						        ,trunc(sysdate) --  BESTELL_DAT                                                         
						        ,?             --  LIEFER_DAT   4                                                      
						        ,1       	   --  ERSTE_ZWEITE_LIEF_KZ                                               
						        ,?          --  LIEF_NR    5                                               
						        ,?             --  LAGER_LIEF_NR    6                                                 
						        ,?            --  STATUS     7                                                        
						        ,?          --  BESTELL_STATUS  8                                                   
						        ,?          --  BESTELL_ART   9
    							,?          --  PROJEKT_XD_ID    10                                                     
						        ,?          --  PROJEKT_VL_XD_ID 11                                                       
						        ,?          --  HIER_LFD    (store id)   12                                           
						        ,?     --  HIER_LFD_VL     13                                                   
						        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
						        ,null       --  LIEFER_DAT_NAECHST                                                 
						        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
						        ,?       --  FAX_STATUS           14                                              
						        ,null       --  KOMMENTAR                                                          
						        ,?          --  ERST_PERS_NR  15                                                      
						        ,?          --  ERST_DAT      16                                                       
						        ,?          --  AEND_PERS_NR  17                                                       
						        ,?          --  LETZ_AEND_DAT 18
    							,? )         --  EKSG_XD_ID   19
    
						        		"""

  /* Query to get the TID of ZB_BESTELLUNG table*/
  val newTIDQuery = "SELECT TID_SEQ.NEXTVAL as tid FROM dual"

  /* Query to get the NEW ORDER NUMBER . the -1 is done to avoid any duplication from the legacy sequence generation. refer to : generateUniqueOrderNumber() */
  val newOrdNrQuery = "  select HBJ_SEQ02.nextval + (c02k01.C02P02_GET_PAR_N('ZB','BEST_NR_ADD', 99000000 )-1) ordNr from dual"

  /**
   * Query to insert a new STOC order record into zb_lief_bestellung (  chiled  record)
   */
  def getInsertZLBTabQuery: String = {
    val insertPredQuery = """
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
				BESTELLUNG_XD_ID                                               
				)                                                               
				values                                                          
				(                                                               
					 ?									---TID          1                          
					,?									---BESTELL_NR   2                          
					,'STOC'	  					        ---BESTELL_TYP                    
					,?									---ART_NR      3                            
					,?									---VAR          4                          
					,?									---GEBI_NR       5                          
					,?									---SUBSYS_ART_NR   6                       
					,null			  				    ---SOLL_MENGE                             
				    ,?									---BESTELL_MENGE   7                     
					,?									---EK_PREIS_EUR     8                      
				    ,null								---EK_PREIS_UKZ                         
					,null								---EK_PREIS                               
				    ,null								---LIEFER_MENGE                         
					,?									---ERST_PERS_NR    9                       
					,?									---ERST_DAT         10                      
					,?									---AEND_PERS_NR       11                    
					,?									---LETZ_AEND_DAT       12                   
					,?								    ---VERTEILTE_MENGE  13                      
					,null								---ARTIKEL_STATUS                         
					,null								---PERS_NR_SPERR                          
					,null								---BESTELL_MENGE_LETZT                    
					,null								---EK_PREIS_EUR_LETZT                     
					,null								---VORBEST_XD_ID                          
					,null								---VORBEST_ART_XD_ID                      
					,?   								---PROJEKTARTIKEL_XD_ID 14                  
					,null								---MARKT_BEST_LIEF_XD_ID                  
					,null								---MARKT_BESTELL_ART_XD_ID                
					,null								---MARKT_BEST_LIEF_ART_XD_ID              
					,null								---MARKT_BESTELL_ART_LIEF_XD_ID           
					,null								---BESTELLUNG_XD_ID                       
				                                                                
				)                                                               
    	"""
    insertPredQuery
  } //end of getInsertSTASQuery

  /*
  * update query for the price and qty on ZB_LIEF_BESTELLUNG table based on the given  articles id  
  */
  val updateQuery = """ 
	   			update zb_lief_bestellung set bestell_menge = ?  ,aend_pers_nr = ?, letz_aend_dat=?  where art_nr = ? and var = ? and gebi_nr = ? and tid = ? 
	   			"""

  val isRecExistQuery: String = """
						select count(*) as cnt  from zb_lief_bestellung zlb
						where  zlb.tid        = ? 
						and    zlb.bestell_nr = ?
						and    zlb.art_nr     = ?
						and    zlb.var        = ?
						and    zlb.gebi_nr    = ?

  			"""

  val tid4StockOrder = """
   select 
							 zb.bestell_nr    			as ordNo
							,zb.bestell_dat   			as ordDay
							,zb.bestell_typ   			as ordType
							,zb.liefer_dat    			as delDay
							,zb.lief_nr       			as suppNo
		  					,zb.bestell_status 			as ordStatus
							,ll.match_name    			as suppName 
							,zb.lager_lief_nr 			as dcNo
							,zb.projekt_xd_id 			as projId
							,zb.tid          			as ord_tid
							,zlb.art_nr       			as artNo
							,zlb.var          			as varNo
							,zlb.gebi_nr      			as gebiNr
						    ,zlb.subsys_art_nr 			as subSysNo
							,zlb.liefer_menge    		as phyQty
                            ,zlb.bestell_menge   		as ordQty
							,zlb.verteilte_menge 		as distQty
							,zlb.ek_preis_eur  			as price
							,zlb.projektartikel_xd_id   as projArtId
		  					,zlb.artikel_status  		as articleStatus
		  					,zb.liefer_dat_letzt		as oldDelDay
                ,zb.vorbest_xd_id       as oldOrdNr
                ,nvl(zb.bestellung_xd_id,0) as wws_status_head
                ,nvl(zlb.bestellung_xd_id,0) as wws_status_child
                ,zlb.MARKT_BESTELL_ART_XD_ID  as newOrdNo
                
						from 
							 zb_bestellung  zb
							,zb_lief_bestellung zlb 
							,li_lieferant ll
						where 1               = 1 
						and   zb.tid          = zlb.tid
						and   zb.lief_nr      = ll.lief_nr
						and   zb.bestell_status != 'NEW'
						and   zlb.artikel_status   ='EXP' 
                        and   zlb.MARKT_BESTELL_ART_XD_ID =? 
    """

  val getTidsToDeleteDistribution = """
    
    select tid,tid_lief,art_nr ,var ,gebi_nr ,subsys_art_nr,soll_menge_1,akt_menge_1,markt_bestell_pos_1,markt_bestell_nr_1 , projektartikel_xd_id ,bestellung_zugeordnet ,status_export_store,status_export_mdls from zb_bkz_verteilung  where 
    tid_lief=? and projektartikel_xd_id=?  and AKT_MENGE_1>0 
    """

  /**
   * Query to insert a new PRED record into ZB_BKZ_VERTEILUNG.
   */
  val query4DistChildTab = """
			     
   			      insert into ZB_BKZ_VERTEILUNG 
												( 
												TID                           
												,TID_LIEF                       
												,ART_NR                         
												,VAR                            
												,GEBI_NR                        
												,SUBSYS_ART_NR                  
												,SOLL_MENGE_1                   
												,SOLL_MENGE_2                   
												,SOLL_MENGE_3                   
												,SOLL_MENGE_4                   
												,AKT_MENGE_1                    
												,AKT_MENGE_2                    
												,AKT_MENGE_3                    
												,AKT_MENGE_4                    
												,LETZTE_GES_MENGE               
												,MARKT_BESTELL_POS_1            
												,MARKT_BESTELL_POS_2            
												,MARKT_BESTELL_POS_3            
												,MARKT_BESTELL_POS_4            
												,MARKT_BESTELL_NR_1             
												,MARKT_BESTELL_NR_2             
												,MARKT_BESTELL_NR_3             
												,MARKT_BESTELL_NR_4             
												,MIAB_MENGE                     
												,VIELFACH_KZ                    
												,GESPERRT                       
												,VERTEIL_KZ                     
												,STATUS                         
												,EXPORT_NUMMER                  
												,STATUS_EXPORT_STORE            
												,STATUS_EXPORT_MDLS             
												,ERST_PERS_NR                   
												,ERST_DAT                       
												,AEND_PERS_NR                   
												,LETZ_AEND_DAT                  
												,PROJEKTARTIKEL_XD_ID           
												,BESTELLUNG_ZUGEORDNET          
												,WA_MENGE                       
												,WA_BOX                         
												) 
										values (
										        ?            ----TID                            
										       ,?             ----TID_LIEF                       
										       ,?             ----ART_NR                         
										       ,?             ----VAR                            
										       ,?             ----GEBI_NR                        
										       ,?             ----SUBSYS_ART_NR                  
										       ,?            ----SOLL_MENGE_1                   
										       ,0             ----SOLL_MENGE_2                   
										       ,0             ----SOLL_MENGE_3                   
										       ,0             ----SOLL_MENGE_4                   
										       ,?              ----AKT_MENGE_1                    
										       ,0             ----AKT_MENGE_2                    
										       ,0             ----AKT_MENGE_3                    
										       ,0             ----AKT_MENGE_4                    
										       ,null          ----LETZTE_GES_MENGE               
										       ,?             ----MARKT_BESTELL_POS_1            
										       ,0             ----MARKT_BESTELL_POS_2            
										       ,0             ----MARKT_BESTELL_POS_3            
										       ,0             ----MARKT_BESTELL_POS_4            
										       ,?             ----MARKT_BESTELL_NR_1             
										       ,0             ----MARKT_BESTELL_NR_2             
										       ,0             ----MARKT_BESTELL_NR_3             
										       ,0             ----MARKT_BESTELL_NR_4             
										       ,1             ----MIAB_MENGE                     
										       ,0             ----VIELFACH_KZ                    
										       ,0             ----GESPERRT                       
										       ,0             ----VERTEIL_KZ                     
										       ,null          ----STATUS 
                           ,2             ----EXPORT_NUMMER  
										       ,?             ----STATUS_EXPORT_STORE            
										       ,?             ----STATUS_EXPORT_MDLS             
										       ,?             ----ERST_PERS_NR                   
										       ,?             ----ERST_DAT                       
										       ,?             ----AEND_PERS_NR                   
										       ,?             ----LETZ_AEND_DAT                  
										       ,?             ----PROJEKTARTIKEL_XD_ID  
										       ,?             ----BESTELLUNG_ZUGEORDNET         
										       ,null          ----WA_MENGE                       
										       ,null          ----WA_BOX                         
										    )
        """

  /*Query to update  store assigned qty difference  in zb_lief_bestellung.verteilte_menge   */
  val updQry4SetBackStoc = """ 
						update zb_lief_bestellung zlb 
						       set zlb.verteilte_menge = greatest(nvl( verteilte_menge,0) + ( ? ) ,0) 
                                  ,zlb.aend_pers_nr  = ?
                                  ,zlb.letz_aend_dat = ?
  
						where 1                         = 1 
						and  zlb.tid                    = ?
						and  zlb.projektartikel_xd_id   = ?
  
"""

  /*
   *  query for the status update for deleted articles in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  val delArtAtOrdQuery = """ 
	   				update zb_lief_bestellung set artikel_status   = '""" + RootAppConstants.STATUS_PRE_DEL + """'
     											, bestell_menge    = 0
       											, liefer_menge     = null
     											, verteilte_menge  = 0
	   											, we_menge         = 0
	   											, we_box           = 0
	   											, bestell_menge_letzt = ?	   				
     											, aend_pers_nr     = ?
     										    , letz_aend_dat    = ?  
     										    ,bestellung_xd_id=0
 					where  1                  = 1 
 					and  bestell_nr           = ? 
 					and  projektartikel_xd_id = ?  
	   			"""

  /*
   *  query for the physical delete of the article which is just added and not yet exported. 
   */
  val delAddedArtOrdQuery = """ 
            delete zb_lief_bestellung  
          where  1                  = 1 
          and  bestell_nr           = ? 
          and  projektartikel_xd_id = ?
          and artikel_status   = '""" + RootAppConstants.STATUS_ADD + """'
	   			"""
  /*
   *  query for the status update for deleted articles in  zb_bkz_verteilung table based on the given  project article id   and order Nr 
   */
  val delArtAtDistQuery = """ 
						update  zb_bkz_verteilung zbv set zbv.status 			  = decode(zbv.status_export_mdls, '""" + RootAppConstants.STATUS_EXP + """', '""" + RootAppConstants.STATUS_PRE_DEL + """' 
																												  ,zbv.status
																												)
															 ,zbv.letzte_ges_menge = nvl( ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4),0)
     													 ,akt_menge_1             = 0
     													 ,akt_menge_2             = 0
     													 ,akt_menge_3             = 0
     													 ,akt_menge_4             = 0
     													 ,wa_menge                = 0
     													 ,wa_box                  = 0
     													 ,aend_pers_nr            = ?
     										    		 ,letz_aend_dat           = ?  
     										    		 ,bestellung_xd_id=0     
     										    		 
						where 1=1 
						and  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0
						and  zbv.tid_lief 				= ?
						and  zbv.projektartikel_xd_id   = ? 
						and  zbv.art_nr=?
            and  zbv.var = ?
            and  zbv.gebi_nr=?
	   			"""

  /* query for order if all the article under that order are  deleted. */
  val qry4CheckOrdDel = """
					select count(*)  as cnt
  					from zb_lief_bestellung 
					where 1=1 
					and ( artikel_status not in (   '""" + RootAppConstants.STATUS_PRE_DEL + """'   ,'""" + RootAppConstants.STATUS_DEL + """'  )    or  artikel_status  is   null ) 
					and tid = ?  
  """

  val qry4BBXDRUSHOrdDel = """
     select count(*) as cnt
      from ZB_BKZ_VERTEILUNG
      where 1=1
      and nvl(status ,'NEW') not in (   '""" + RootAppConstants.STATUS_PRE_DEL + """'   ,'""" + RootAppConstants.STATUS_DEL + """'  )
      and TID_LIEF=?
      """

  /*
   *  query for the status update for deleted order in  zb_bestellung table based on the given  order Nr 
   */
  val delOrdAtOrdQuery = """ 
	   				update zb_bestellung set bestell_status = '""" + RootAppConstants.STATUS_PRE_DEL + """'
     										, aend_pers_nr  = ?
     										, letz_aend_dat = ?  
     										,bestellung_xd_id=1
	     			where  1       = 1
	     			and bestell_nr = ?   
	   			"""

  val updQry4StocOrd = """
    
    update zb_lief_bestellung set 
		   									MARKT_BESTELL_ART_XD_ID = ?
		   									,aend_pers_nr  = ?
                        ,letz_aend_dat = ?
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
		   			and  projektartikel_xd_id = ?  
    """

  val updateQry4BBXDRUSHOrd = """ 
     update zb_lief_bestellung set 
		   									MARKT_BESTELL_ART_XD_ID = ?
		   									,aend_pers_nr  = ?
                        ,letz_aend_dat = ?
		   			where  1				  = 1 
		   			and  tid 		  = ? 
		   			and  projektartikel_xd_id = ? 
    """

  val updateHeadStatus = """
    update zb_bestellung set bestellung_xd_id=1  where bestell_nr =?
    """

  val upStatus4WSPreOrd = """
    update zb_lief_bestellung set  bestellung_xd_id=1
       where bestell_nr =?
       and nvl(artikel_status,'NEW') in ( 'ADD', 'UPD', 'PR_UPD', 'QU_UPD', 'PRE_DEL','PR_QU_UPD')
       and nvl(bestellung_xd_id,0)!=2
    """
  val updStatus4WSBBXDRUSHOrd = """
        update zb_bkz_verteilung set bestellung_xd_id=1 ,aend_pers_nr='WS_SUP_EXG',letz_aend_dat=sysdate
       where tid_lief = (SELECT tid FROM zb_bestellung where bestell_nr = ?)
       and art_nr = ?
       and var = ?
       and gebi_nr = ?
       and status in ('PRE_DEL', 'DEL')
     """

  val updatePreOrderQry = """ update zb_bestellung
    								set bestell_status=?,
    								bestell_dat= ?,
    								aend_pers_nr= ? , 
    								letz_aend_dat= sysdate 
    								where bestell_nr = ? """
  val updatePreOrdArtStatusQry = """ update zb_lief_bestellung 
    									set artikel_status=?, 
    									aend_pers_nr = ?, 
    									letz_aend_dat= sysdate 
    							where  projektartikel_xd_id = ? 
    							and bestell_nr = ? 
    							and NVL(artikel_status,'NEW') <> 'EXP' """

  val updateBBXDRUSHArtQry = """
    update  zb_bkz_verteilung zbv set zbv.status_export_mdls=?, zbv.status_export_store='EXP'
        where 1=1 
						and  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0
						and  zbv.tid_lief 				= (SELECT tid FROM zb_bestellung where bestell_nr = ?)
						and  zbv.projektartikel_xd_id   = ? 
    """

  val isRecExistQueryInTemp: String = """
						select count(*) as cnt  from ZB_TEMP_ARTVARGEBI zta
						where  zta.art_nr     = ?
						and    zta.var        = ?
						and    zta.gebi_nr    = ?
  			"""

  /*query to get the existing TID for the store of the same distribution delivery Day */
  val sqlToFetchExistingTID = """
	    select tid 
    	from  zb_bestellung zb
		where 1=1 
		and   zb.bestell_typ   = ?
		and trunc(zb.bestell_dat) = trunc(?)
		and trunc(zb.liefer_dat)  = trunc(?)
		and zb.lager_lief_nr      = ?
    
	  """

  /*query to get the existing TID for the store of the same distribution delivery Day */
  val sqlToChkExistArt = """
	    select tid as tid 
    	from  zb_lief_bestellung zb
		where 1=1 
		and   zb.tid   = ?
		and   zb.projektartikel_xd_id   = ?
	  """

  /**
   * Query to insert a new RUSH record into ZB_LIEF_BESTELLUNG.
   */
  val query4RUSUChildTab = """
			      insert into ZB_LIEF_BESTELLUNG 
												( 
												TID    
												,ART_NR                         
												,VAR                            
												,GEBI_NR
      											,SUBSYS_ART_NR
                                                ,EK_PREIS_EUR
                                                ,ERST_PERS_NR
												,ERST_DAT                       
												,AEND_PERS_NR                   
												,LETZ_AEND_DAT                  
												,PROJEKTARTIKEL_XD_ID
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
										        ?             ----TID                       
										       ,?             ----ART_NR                         
										       ,?             ----VAR                            
										       ,?             ----GEBI_NR
      										 ,?             ----SUBSYS_ART_NR
      										 ,?             ----EK_PREIS_EUR
										       ,?             ----ERST_PERS_NR                   
										       ,?             ----ERST_DAT                       
										       ,?             ----AEND_PERS_NR                   
										       ,?             ----LETZ_AEND_DAT                  
										       ,?             ----PROJEKTARTIKEL_XD_ID
                           ,?             ----MRP
                           ,?             ----STSTZ
                           ,?             ----EK_MWST
                           ,?             ----HSN
                           ,?             ----CGST
                           ,?             ----SGST
                           ,?             ----IGST
                           ,?             ----CESS          
										    )
      """

}