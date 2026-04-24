package net.metrosystems.ufm.common.webservice.vto

import java.util.Date
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.{ ListBuffer, HashMap }
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import java.sql.{ Connection, PreparedStatement, CallableStatement, SQLException }
import java.sql.ResultSet

class VTOOrdersDelDateUPDPositionLevelGlue {
  val currentDate = new Date()
  def getPositionLevelResponse(orderType: String, givenDelDate: Option[Date], orderEnty: DelDateOrder,
                               vtoOrdDelDateUpdGlue: VTOOrdersDelDateUPDGlue, vtoSupplierList: HashMap[Int, (String, Int)],
                               delDateUpdOrdPositionInfo: DelDateUpdOrdPositionInfo, ordDistInfoList: ListBuffer[DelDateUpdDistInfo],
                               orderMap: scala.collection.mutable.Map[(Long, java.util.Date), (Long, Long)], vtoOrderSSuppExGlue: VTOOrdersSupplierExchangeGlue, con: Connection): ListBuffer[DelDateOrdUpdResponseEnty] = {

    val delDateOrdUpdResponseEnty = new DelDateOrdUpdResponseEnty()
    val responseList = ListBuffer[DelDateOrdUpdResponseEnty]()
    try {
      val orderPositionDetails = vtoOrderSSuppExGlue.getOrderPositionInfo(orderEnty.getOrderNumber, orderEnty.getArtNumber,
        orderEnty.getVar, orderEnty.getBundle, con)

      val (isCloseOnSat, isCloseOnSun, isCloseOnHoli) = vtoOrdDelDateUpdGlue.isDCHoliday(delDateUpdOrdPositionInfo.dc, con)

      orderType match {
        /*In this process deals for both PRED & STAS for Position Level(Part B:) */
        case RootAppConstants.STOC_TYP => {
          //5.
          if (!DateUtil.isSameDay(givenDelDate.get, delDateUpdOrdPositionInfo.deliveryDate)) {
            //.6
            if (DateUtil.isSameDay(givenDelDate.get, currentDate) || givenDelDate.get.after(currentDate)) {
              val responseStr = CheckValidDate.checkIsGivenDateValid(givenDelDate.get, isCloseOnSat, isCloseOnSun, isCloseOnHoli)
              //7.
              if (responseStr.isEmpty()) {
                val modifiedDate = givenDelDate.get
                val updatedStocDistDelDate = CheckValidDate.getStocDistDelDate(modifiedDate)
                /*To check the given delivery date before the actual delivery date
                               * case 1: true
                               * case 2: false
                               * Again in case 2 to check the given order have any distribution if not case A if exist case B*/
                (modifiedDate.before(delDateUpdOrdPositionInfo.deliveryDate)) match {
                  //case 1:
                  case true => {
                    /*To check for given criteria already have any orders if exist use the same or else create new order*/
                    val (newOrderNo, tid) = (!orderMap.isEmpty && orderMap.isDefinedAt(orderEnty.getOrderNumber, givenDelDate.get)) match {
                      case true =>
                        orderMap.get(orderEnty.getOrderNumber, givenDelDate.get) match {
                          case Some(x) =>
                            vtoOrderSSuppExGlue.insertArticleRecords(x._2, x._1, orderPositionDetails, con, true); (x._1, x._2)
                          case None =>
                            val (newOrderNo, tid) = insertHeaderPosition(orderPositionDetails, orderType, modifiedDate, vtoOrderSSuppExGlue, con)
                            vtoOrdDelDateUpdGlue.orderMap += ((orderEnty.getOrderNumber.toLong, givenDelDate.get) -> (newOrderNo, tid))
                            (newOrderNo, tid)
                        }
                      case false =>
                        val (newOrderNo, tid) = insertHeaderPosition(orderPositionDetails, orderType, modifiedDate, vtoOrderSSuppExGlue, con)
                        vtoOrdDelDateUpdGlue.orderMap += ((orderEnty.getOrderNumber.toLong, givenDelDate.get) -> (newOrderNo, tid))
                        (newOrderNo, tid)
                    }
                    /*Update the new order no refference to the old order*/
                    vtoOrderSSuppExGlue.doUpdateNewStocOrder(orderPositionDetails, newOrderNo, con, true)
                    val flatEntyList = vtoOrderSSuppExGlue.getTid4StockOrder(newOrderNo, con)
                    flatEntyList.foreach(enty => {
                      val map4StocOrder = vtoOrderSSuppExGlue.getidMap((enty.ord_tid, enty.projArtId), con)
                      if (enty.distQty > 0) vtoOrderSSuppExGlue.insertStockDistRecords(map4StocOrder, tid, con, true)
                      doDeletePositionInfo(orderEnty, con)
                      deleteDist4OrdPosition(enty, con)
                      /**
                       * only when  all the articles are deleted from the order then
                       * update the bestell_status column in  zb_bestellung to 'PRE_DEL'
                       */

                      if (vtoOrderSSuppExGlue.canOrdDel(enty.ord_tid, orderType, con)) {
                        vtoOrderSSuppExGlue.canOrdDel4(enty.ordNo, con, true)
                      } // end of if 
                      vtoOrderSSuppExGlue.updateStatus4PreOrd(con, delDateUpdOrdPositionInfo.orderNo)
                      updatePreOrdArtStatus(newOrderNo, orderPositionDetails.projArtikel_xd_id, con)
                      con.commit()
                      /*Adding the response to the List*/
                      delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_SUCCESS)
                      delDateOrdUpdResponseEnty.setReason(RootAppConstants.NEW_ORDER + newOrderNo)
                      delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
                      responseList.+=(delDateOrdUpdResponseEnty)
                    })
                  }
                  //case 2:
                  case false => {
                    ordDistInfoList.isEmpty match {
                      //case A
                      case true =>
                        doDeletePositionInfo(orderEnty, con)
                        /*To check for given criteria already have any orders if exist use the same or else create new order*/
                        val (newOrderNo, tid) = (!orderMap.isEmpty && orderMap.isDefinedAt(orderEnty.getOrderNumber, givenDelDate.get)) match {
                          case true =>
                            orderMap.get(orderEnty.getOrderNumber, givenDelDate.get) match {
                              case Some(x) =>
                                vtoOrderSSuppExGlue.insertArticleRecords(x._2, x._1, orderPositionDetails, con, true); (x._1, x._2)
                              case None =>
                                val (newOrderNo, tid) = insertHeaderPosition(orderPositionDetails, orderType, modifiedDate, vtoOrderSSuppExGlue, con)
                                vtoOrdDelDateUpdGlue.orderMap += ((orderEnty.getOrderNumber.toLong, givenDelDate.get) -> (newOrderNo, tid))
                                (newOrderNo, tid)
                            }
                          case false =>
                            val (newOrderNo, tid) = insertHeaderPosition(orderPositionDetails, orderType, modifiedDate, vtoOrderSSuppExGlue, con)
                            vtoOrdDelDateUpdGlue.orderMap += ((orderEnty.getOrderNumber.toLong, givenDelDate.get) -> (newOrderNo, tid))
                            (newOrderNo, tid)
                        }
                        /*Update the new order no refference to the old order*/
                        vtoOrderSSuppExGlue.doUpdateNewStocOrder(orderPositionDetails, newOrderNo, con, true)
                        /**
                         * only when  all the articles are deleted from the order then
                         * update the bestell_status column in  zb_bestellung to 'PRE_DEL'
                         */

                        if (vtoOrderSSuppExGlue.canOrdDel(delDateUpdOrdPositionInfo.tid, orderType, con)) {
                          vtoOrderSSuppExGlue.canOrdDel4(delDateUpdOrdPositionInfo.orderNo, con, true)
                        } // end of if 
                        vtoOrderSSuppExGlue.updateStatus4PreOrd(con, delDateUpdOrdPositionInfo.orderNo)
                        updatePreOrdArtStatus(newOrderNo, orderPositionDetails.projArtikel_xd_id, con)
                        con.commit()
                        /*Adding the response to the List*/
                        delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_SUCCESS)
                        delDateOrdUpdResponseEnty.setReason(RootAppConstants.NEW_ORDER + newOrderNo)
                        delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
                        responseList.+=(delDateOrdUpdResponseEnty)
                      //case B
                      case false =>
                        val updatedStocDistDelDate = CheckValidDate.getStocDistDelDate(modifiedDate)
                        doDeletePositionInfo(orderEnty, con)
                        /*To check for given criteria already have any orders if exist use the same or else create new order*/
                        val (newOrderNo, tid) = (!orderMap.isEmpty && orderMap.isDefinedAt(orderEnty.getOrderNumber, givenDelDate.get)) match {
                          case true =>
                            orderMap.get(orderEnty.getOrderNumber, givenDelDate.get) match {
                              case Some(x) =>
                                vtoOrderSSuppExGlue.insertArticleRecords(x._2, x._1, orderPositionDetails, con, true); (x._1, x._2)
                              case None =>
                                val (newOrderNo, tid) = insertHeaderPosition(orderPositionDetails, orderType, modifiedDate, vtoOrderSSuppExGlue, con)
                                vtoOrdDelDateUpdGlue.orderMap += ((orderEnty.getOrderNumber.toLong, givenDelDate.get) -> (newOrderNo, tid))
                                (newOrderNo, tid)
                            }
                          case false =>
                            val (newOrderNo, tid) = insertHeaderPosition(orderPositionDetails, orderType, modifiedDate, vtoOrderSSuppExGlue, con)
                            vtoOrdDelDateUpdGlue.orderMap += ((orderEnty.getOrderNumber.toLong, givenDelDate.get) -> (newOrderNo, tid))
                            (newOrderNo, tid)
                        } /*Update the new order no refference to the old order*/
                        vtoOrderSSuppExGlue.doUpdateNewStocOrder(orderPositionDetails, newOrderNo, con, true)
                        /*update the delivery day for distributions*/
                        vtoOrdDelDateUpdGlue.doDelDayUpd(ordDistInfoList.filter(ele => (ele.artNo == orderEnty.getArtNumber && ele.bundleNo == orderEnty.getBundle && ele.varNo == orderEnty.getVar)),
                          updatedStocDistDelDate, con, true, true, tid)
                        /**
                         * only when  all the articles are deleted from the order then
                         * update the bestell_status column in  zb_bestellung to 'PRE_DEL'
                         */

                        if (vtoOrderSSuppExGlue.canOrdDel(delDateUpdOrdPositionInfo.tid, orderType, con)) {
                          vtoOrderSSuppExGlue.canOrdDel4(delDateUpdOrdPositionInfo.orderNo, con, true)
                        } // end of if 

                        vtoOrderSSuppExGlue.updateStatus4PreOrd(con, delDateUpdOrdPositionInfo.orderNo)
                        updatePreOrdArtStatus(newOrderNo, orderPositionDetails.projArtikel_xd_id, con)
                        if (RootAppConstants.PRED_TYP == "PRED") {
                          val result = exportPredOrders(con)
                          if (result == null) log.info("PRED Orders exported successfully")
                        } else if (RootAppConstants.STAS_TYP == "STAS") {
                          exportSTASOrders(delDateUpdOrdPositionInfo, con)
                        } else {}
                        con.commit()
                        /*Adding the response to the List*/
                        delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_SUCCESS)
                        delDateOrdUpdResponseEnty.setReason(RootAppConstants.NEW_ORDER + newOrderNo)
                        delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
                        responseList.+=(delDateOrdUpdResponseEnty)
                    }
                  }
                }
              } else {
                delDateOrdUpdResponseEnty.setReason(responseStr)
                delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
                delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
                log.info(s"The given order :${orderEnty.getOrderNumber} is not eligible for delverydate update :" + responseStr)
                responseList.+=(delDateOrdUpdResponseEnty)
              }
            } else {
              delDateOrdUpdResponseEnty.setReason(RootAppConstants.WS_GIVEN_DATE)
              delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
              delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
              log.info(s"The given order :${orderEnty.getOrderNumber} is not eligible for delverydate update :" + RootAppConstants.WS_GIVEN_DATE)
              responseList.+=(delDateOrdUpdResponseEnty)
            }
          } else {
            delDateOrdUpdResponseEnty.setReason(RootAppConstants.WS_DEL_DAY_DIFFERENT)
            delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
            delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
            log.info(s"The given updated delivery day is should be than the delivery date for :${orderEnty.getOrderNumber} :" + RootAppConstants.WS_DEL_DAY_DIFFERENT)
            responseList.+=(delDateOrdUpdResponseEnty)
          }
        }
        /*In this process deals for both BBXD & RUSH for Position Level(Part B:) */
        case RootAppConstants.BBSU_TYP | RootAppConstants.RUSU_TYP => {
          // val updatedDistDelDate = CheckValidDate.getStocDistDelDate(modifiedDate)
          val leadTimeDate = DateUtil.getShiftedDay(givenDelDate.get, scala.math.abs(RootApp.bbxdLeadTime.toInt))
          //5.
          if (!DateUtil.isSameDay(givenDelDate.get, vtoOrdDelDateUpdGlue.calLeadtimeCorrDelDateForDC(delDateUpdOrdPositionInfo.dc, delDateUpdOrdPositionInfo.deliveryDate, con))) {
            //6.
            if (DateUtil.isSameDay(givenDelDate.get, currentDate) || givenDelDate.get.after(currentDate)) {
              val responseStr = CheckValidDate.checkIsGivenDateValid(givenDelDate.get, isCloseOnSat, isCloseOnSun, isCloseOnHoli)
              //7.
              if (responseStr.isEmpty()) {
                val calculatedDate = CheckValidDate.checkIsValid(leadTimeDate)
                val (newOrderNo, tid) = (!orderMap.isEmpty && orderMap.isDefinedAt(orderEnty.getOrderNumber, givenDelDate.get)) match {
                  case true =>
                    orderMap.get(orderEnty.getOrderNumber, givenDelDate.get) match {
                      case Some(x) =>
                        vtoOrderSSuppExGlue.insertRUSHChildRecord(x._2, orderPositionDetails, con, true); (x._1, x._2)
                      case None =>
                        val (newOrderNo, tid) = createBBXDORRUSHOrder(orderPositionDetails, orderType, calculatedDate, vtoOrderSSuppExGlue, con)
                        vtoOrdDelDateUpdGlue.orderMap += ((orderEnty.getOrderNumber.toLong, givenDelDate.get) -> (newOrderNo, tid))
                        (newOrderNo, tid)
                    }
                  case false =>
                    val (newOrderNo, tid) = createBBXDORRUSHOrder(orderPositionDetails, orderType, calculatedDate, vtoOrderSSuppExGlue, con)
                    vtoOrdDelDateUpdGlue.orderMap += ((orderEnty.getOrderNumber.toLong, givenDelDate.get) -> (newOrderNo, tid))
                    (newOrderNo, tid)
                }
                /*update the delivery day for distributions*/
                vtoOrdDelDateUpdGlue.doDelDayUpd(ordDistInfoList.filter(ele => (ele.artNo == orderEnty.getArtNumber && ele.bundleNo == orderEnty.getBundle && ele.varNo == orderEnty.getVar)),
                  calculatedDate, con, true, false, tid)
                /*Update the new order no refference to the old order*/
                vtoOrderSSuppExGlue.updateNewOrderNumber(orderPositionDetails, newOrderNo, con, true)
                /**
                 * only when  all the articles are deleted from the order then
                 * update the bestell_status column in  zb_bestellung to 'PRE_DEL'
                 */

                if (vtoOrderSSuppExGlue.canOrdDel(delDateUpdOrdPositionInfo.tid, orderType, con)) {
                  vtoOrderSSuppExGlue.canOrdDel4(delDateUpdOrdPositionInfo.orderNo, con, true)
                } // end of if 
                //                vtoOrderSSuppExGlue.updateStatus4BBXDRUSH(orderPositionDetails, con)
                updateOrdStatus(newOrderNo, con)
                vtoOrderSSuppExGlue.updateBBXDRUSHOrdDistStatus(newOrderNo, orderPositionDetails.projArtikel_xd_id, con)
                //                vtoOrdDelDateUpdGlue.updateStatus4PreOrd(newOrderNo, tid, orderType, con)
                //                vtoOrdDelDateUpdGlue.updateStatus4PreOrd(delDateUpdOrdPositionInfo.orderNo, delDateUpdOrdPositionInfo.tid, orderType, con)
                con.commit()
                /*Adding the response to the List*/
                delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_SUCCESS)
                delDateOrdUpdResponseEnty.setReason(RootAppConstants.NEW_ORDER + newOrderNo)
                delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
                responseList.+=(delDateOrdUpdResponseEnty)
              } else {
                delDateOrdUpdResponseEnty.setReason(responseStr)
                delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
                delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
                log.info(s"The given order :${orderEnty.getOrderNumber} is not eligible for delverydate update :" + responseStr)
                responseList.+=(delDateOrdUpdResponseEnty)
              }
            } else {
              delDateOrdUpdResponseEnty.setReason(RootAppConstants.WS_GIVEN_DATE)
              delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
              delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
              log.info(s"The given order :${orderEnty.getOrderNumber} is not eligible for delverydate update :" + RootAppConstants.WS_GIVEN_DATE)
              responseList.+=(delDateOrdUpdResponseEnty)
            }
          } else {
            delDateOrdUpdResponseEnty.setReason(RootAppConstants.WS_DEL_DAY_DIFFERENT)
            delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
            delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
            log.info(s"The given updated delivery day is should be than the delivery date for :${orderEnty.getOrderNumber} :" + RootAppConstants.WS_DEL_DAY_DIFFERENT)
            responseList.+=(delDateOrdUpdResponseEnty)
          }
        }
        case _ => //Nothing
      }
    } catch {
      case e: Exception => {
        delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
        delDateOrdUpdResponseEnty.setReason(e.getMessage())
        delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
        log.info(s"ordernum:${orderEnty.getOrderNumber} is failed to update the delivery date:" + e.getMessage())
        responseList.+=(delDateOrdUpdResponseEnty)
        con.rollback()
      }
    }
    responseList
  } // end of getPositionLevelResponse

  def doDeletePositionInfo(orderEnty: DelDateOrder, con: Connection) = {
    var prstmt: PreparedStatement = null
    try {
      prstmt = con.prepareStatement(delArtAtOrdQuery)
      prstmt.setString(1, RootAppConstants.WS_DEL_DATE_USER)
      prstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
      prstmt.setLong(3, orderEnty.getOrderNumber)
      prstmt.setInt(4, orderEnty.getArtNumber)
      prstmt.setInt(5, orderEnty.getVar)
      prstmt.setInt(6, orderEnty.getBundle)
      prstmt.executeUpdate()
    } catch {
      case e: Exception =>
        log.error("doDeletePositionInfo() operation is failed:", e)
        throw new CustomExceptions(RootAppConstants.ORD_POSITION_STATUS_UPD_FAILED)

      case sqlE: SQLException =>
        log.error("doDeletePositionInfo() SQL operation is failed:", sqlE)
        throw new CustomExceptions(RootAppConstants.ORD_POSITION_STATUS_UPD_FAILED)

    } finally {
      if (prstmt != null) prstmt.close()
    }
  }

  def insertHeaderPosition(orderPositionDetails: VTOOrderPositionInfo, orderType: String, deliveryDate: Date, vtoOrderSSuppExGlue: VTOOrdersSupplierExchangeGlue, con: Connection): (Long, Long) = {
    var prstmt: PreparedStatement = null
    var TID, ordNr = -1L
    var isOrdExist = false
    try {
      prstmt = con.prepareStatement(insertHeaderTabQuery)
      ordNr = vtoOrderSSuppExGlue.getOrdNr(con)
      TID = vtoOrderSSuppExGlue.getTid(con)
      prstmt.setLong(1, TID) // ZB.TID
      prstmt.setLong(2, ordNr) // ZB.BESTELL_NR 
      prstmt.setString(3, orderType) // ZB.BESTELL_TYPE
      prstmt.setDate(4, DateUtil.toSqlDate(deliveryDate)) // ZB.LIEFER_DAT
      prstmt.setInt(5, orderPositionDetails.suppNo) // ZB.LIEF_NR
      prstmt.setInt(6, orderPositionDetails.dcNo) // ZB.LAGER_LIEF_NR
      prstmt.setInt(7, orderPositionDetails.eksg_xd_id)
      prstmt.setLong(8, orderPositionDetails.projectId) //zb_bestellung.projekt_xd_id	  		      
      prstmt.setInt(9, orderPositionDetails.project_vl_xd_id.toInt) //zb_bestellung.projekt_vl_xd_id
      //To set the maintenance fields 
      prstmt.setString(10, RootAppConstants.WS_DEL_DATE_USER)
      prstmt.setTimestamp(11, DateUtil.utilDateToSqlTimestamp(new Date()))
      prstmt.setString(12, RootAppConstants.WS_DEL_DATE_USER)
      prstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date()))

      val flag = prstmt.executeUpdate()
      isOrdExist = (flag > 0)
      if (isOrdExist && TID != -1 && ordNr != -1) {
        /*
 		   * Insert or update the articles into zb_lief_bestellung table
		   */
        val result = vtoOrderSSuppExGlue.insertArticleRecords(TID, ordNr, orderPositionDetails, con, true)
      }
    } catch {
      case e: Exception =>
        log.error("insertHeaderPosition() operation is failed:", e)
        throw new CustomExceptions(RootAppConstants.CREATE_STOCK_ORD_FAILED)

      case sqlE: SQLException =>
        log.error("insertHeaderPosition() SQL operation is failed:", sqlE)
        throw new CustomExceptions(RootAppConstants.CREATE_STOCK_ORD_FAILED)
    } finally {
      if (prstmt != null) prstmt.close()
    }
    (ordNr, TID)
  }

  def updatePreOrdArtStatus(orderNo: Long, projArtId: Long, con: Connection) = {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(updatePreOrdArtStatusQry)
      pStmt.setString(1, RootAppConstants.STATUS_WWS) // new Exp status
      pStmt.setString(2, RootAppConstants.WS_DEL_DATE_USER)
      /** where Clause  */
      pStmt.setLong(3, projArtId)
      pStmt.setLong(4, orderNo)
      pStmt.executeUpdate()
      log.debug(" article status are updated to EXP done .. for ordNr[ " + orderNo + "]")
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

  def deleteDist4OrdPosition(ordEnt: VTOOrderFlatEnty, con: Connection) = {
    var pstmtDist: PreparedStatement = null
    var isExcuteDist = false
    val deleteArtList = ListBuffer(ordEnt)
    try {
      pstmtDist = con.prepareStatement(delArtAtDistQuery) //zb_bkz_verteilung
      deleteArtList.foreach(artEle => {
        artEle.distQty > 0 match {
          case false => log.debug("")
          case true => {
            isExcuteDist = true
            log.debug(" delArtAtDistQuery=> " + delArtAtDistQuery)
            /* To set the auditing fields */

            //  val userId = filterEnty.userID.substring(0, 11)
            pstmtDist.setString(1, RootAppConstants.WS_DEL_DATE_USER)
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
      })
      if (isExcuteDist) pstmtDist.executeBatch()
    } catch {
      case sqlE: SQLException =>
        log.error("deleteDist4OrdPosition() SQL operation is failed: ", sqlE)
        throw new CustomExceptions(RootAppConstants.ORD_POSITION_STATUS_UPD_FAILED)
      case e: Throwable =>
        log.error("deleteDist4OrdPosition() operation is failed: ", e)
        throw new CustomExceptions(RootAppConstants.ORD_POSITION_STATUS_UPD_FAILED)
    } finally {
      /* do finally operations */
      if (pstmtDist != null) pstmtDist.close()
    }
  }

  def createBBXDORRUSHOrder(orderInfo: VTOOrderPositionInfo, orderType: String, deliveryDate: Date, vtoOrderSSuppExGlue: VTOOrdersSupplierExchangeGlue, con: Connection): (Long, Long) = {
    var pstmtHead: PreparedStatement = null
    var TID, ordNr = -1L
    try {
      pstmtHead = con.prepareStatement(query4DistHeaderIns)
      TID = vtoOrderSSuppExGlue.getTid(con)
      ordNr = vtoOrderSSuppExGlue.genRUSHOrderNumber(con)
      pstmtHead.setLong(1, TID)
      pstmtHead.setLong(2, ordNr)
      pstmtHead.setString(3, RootAppConstants.RUSU_TYP)
      pstmtHead.setDate(4, DateUtil.toSqlDate(deliveryDate))
      pstmtHead.setInt(5, orderInfo.suppNo)
      pstmtHead.setInt(6, orderInfo.dcNo)
      pstmtHead.setObject(7, null)
      pstmtHead.setString(8, RootAppConstants.STATUS_NEW)
      pstmtHead.setString(9, null)
      pstmtHead.setLong(10, orderInfo.projectId)
      pstmtHead.setObject(11, null)
      pstmtHead.setObject(12, null)
      pstmtHead.setObject(13, RootApp.vl_HierLfd)
      pstmtHead.setString(14, RootAppConstants.FAX_STATUS)
      pstmtHead.setString(15, RootAppConstants.WS_DEL_DATE_USER)
      pstmtHead.setTimestamp(16, DateUtil.utilDateToSqlTimestamp(new Date()))
      pstmtHead.setString(17, RootAppConstants.WS_DEL_DATE_USER)
      pstmtHead.setTimestamp(18, DateUtil.utilDateToSqlTimestamp(new Date()))
      pstmtHead.setInt(19, orderInfo.eksg_xd_id)
      pstmtHead.execute()

      vtoOrderSSuppExGlue.isArticleExistInLiefBestellung(TID, orderInfo.projArtikel_xd_id, con) match {
        case -1 =>
          vtoOrderSSuppExGlue.insertRUSHChildRecord(TID, orderInfo, con, true)
        case _ =>
      }
    } catch {
      case sqlE: SQLException =>
        log.error("createBBXDORRUSHOrder is failed:", sqlE)
        throw new CustomExceptions(RootAppConstants.WS_NEW_BBXDRUSH_ORD)
      case e: Throwable =>
        log.error("createBBXDORRUSHOrder is failed:", e)
        throw new CustomExceptions(RootAppConstants.WS_NEW_BBXDRUSH_ORD)
    } finally {
      if (pstmtHead != null) pstmtHead.close()
    }
    (ordNr, TID)
  }

  def updateOrdStatus(newOrderNum: Long, con: Connection) = {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(updateOrderStatusQry)
      pStmt.setString(1, RootAppConstants.STATUS_EXP)
      pStmt.setDate(2, DateUtil.toSqlDate(new Date()))
      pStmt.setString(3, RootAppConstants.WS_DEL_DATE_USER) // updated persion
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
  }

  def exportPredOrders(con: Connection): String = {
    var stmt: CallableStatement = null

    /** Get the In Memory Article Information */ //export_105_predistribution
    try {
      log.debug("Start exportPredOrders ...")

      stmt = con.prepareCall("{? = call ZB150K01.export_105_rush_pred(?,trunc(?))}")
      log.debug(" exportPredOrders: procedure  { ? = call ZB150K01.export_105_rush_pred(?,?)} ")
      log.debug("Export a PRED order with Order day : " + DateUtil.toSqlDate())
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
      //set Input parameters
      stmt.setString(2, RootAppConstants.PRED_TYP)
      stmt.setDate(3, DateUtil.toSqlDate())
      // Execute the procedure call 
      stmt.execute();

      val msg = stmt.getString(1)
      msg
    } catch {
      case sqlE: SQLException => {
        log.error("exportPredOrders() operation is failed")
        throw new CustomExceptions(RootAppConstants.WS_PRED_ORD_EXPORT_FAILED)
      }
      case e: Exception => {
        log.error("exportPredOrders() operation is failed")
        throw new CustomExceptions(RootAppConstants.WS_PRED_ORD_EXPORT_FAILED)
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
  } //end of exportPredOrders

  def exportSTASOrders(delDateUpdOrdPositionInfo: DelDateUpdOrdPositionInfo, con: Connection) = {
    var stmt: CallableStatement = null
    try {
      stmt = con.prepareCall("{call ZB150K01.export_105_predistribution(?,?,?,?,?,?,?,?,?)}")
      stmt.setLong(1, delDateUpdOrdPositionInfo.projectId)
      stmt.setDate(2, DateUtil.toSqlDate(delDateUpdOrdPositionInfo.orderDate))
      stmt.setDate(3, DateUtil.toSqlDate(delDateUpdOrdPositionInfo.deliveryDate))
      stmt.setInt(4, RootApp.vl_HierLfd)
      stmt.setInt(5, 1)
      stmt.setInt(6, delDateUpdOrdPositionInfo.puar)
      stmt.setInt(7, delDateUpdOrdPositionInfo.suppNo)
      stmt.setInt(8, delDateUpdOrdPositionInfo.dc)
      stmt.setInt(9, 12)
      stmt.execute()
    } catch {
      case sqlE: SQLException => {
        log.error("exportPredOrders() operation is failed")
        throw new CustomExceptions(RootAppConstants.WS_STAS_ORD_EXPORT_FAILED)
      }
      case e: Exception => {
        log.error("exportPredOrders() operation is failed")
        throw new CustomExceptions(RootAppConstants.WS_STAS_ORD_EXPORT_FAILED)
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
  }

  /*
   *  query for the status update for deleted articles in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  val delArtAtOrdQuery = """ 
	   				update zb_lief_bestellung set artikel_status   = '""" + RootAppConstants.STATUS_PRE_DEL + """'
     											, bestell_menge    = 0
       										,liefer_menge     = null
     											, verteilte_menge  = 0
	   											, we_menge         = 0
	   											, we_box           = 0  				
     											, aend_pers_nr     = ?
     										  , letz_aend_dat    = ?  
     										  ,bestellung_xd_id=1
 					where  1                  = 1 
 					and  bestell_nr           = ? 
 					and  ART_NR = ?
          and VAR=?
          and GEBI_NR=?  
	   			"""

  val insertHeaderTabQuery = """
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
        ,?     --  BESTELL_TYP   3                                                      
        ,trunc(sysdate) --  BESTELL_DAT                                                        
        ,?          --  LIEFER_DAT   4                                                      
        ,null       --  ERSTE_ZWEITE_LIEF_KZ                                               
        ,?          --  LIEF_NR    5                                                     
        ,?          --  LAGER_LIEF_NR    6                                                 
        ,'INITIAL'  --  STATUS                                                             
        ,'EXP'       --  BESTELL_STATUS                                                     
        ,null       --  BESTELL_ART
        ,?          ---eksg_xd_id  7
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
       
        )
     """

  val updatePreOrdArtStatusQry = """ update zb_lief_bestellung 
    									set artikel_status=?, 
    									aend_pers_nr = ?, 
    									letz_aend_dat= sysdate 
    							where  projektartikel_xd_id = ? 
    							and bestell_nr = ? 
    							and NVL(artikel_status,'NEW') <> 'EXP' """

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

  val updateOrderStatusQry = """ update zb_bestellung
    								set bestell_status=?,
    								bestell_dat= ?,
    								aend_pers_nr= ? , 
    								letz_aend_dat= sysdate 
    								where bestell_nr = ? """

}