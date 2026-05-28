package net.metrosystems.ufm.common.webservice.vto

import net.metrosystems.base.web.RootAppConstants
import java.sql.{ Connection, PreparedStatement, SQLException }
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.HashMap
import java.util.Date
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootAppConstants._
import scala.collection.JavaConversions.asJavaList
import java.sql.ResultSet
import net.metrosystems.ufm.sendmessage.entity.SendMessageGlue
import net.metrosystems.base.web.welcome.entity.UserPreferedData
import net.metrosystems.ufm.sendmessage.entity.MessageEntity
import scala.collection.mutable.ArrayBuffer
import com.google.gson.Gson
import java.sql.CallableStatement

class VTOOrdersDelDateUPDGlue {
  val vtoOrderSSuppExGlue = new VTOOrdersSupplierExchangeGlue()
  val orderMap = scala.collection.mutable.Map[(Long, java.util.Date), (Long, Long)]()
  def getResponse(orders: List[DelDateOrder]): DelDateOrdUpdResponseAllEnty = {
    var con: Connection = null
    val currentDate = new Date()
    val delDateOrdUpdResponseAllEnty = new DelDateOrdUpdResponseAllEnty()
    val responseList = ListBuffer[DelDateOrdUpdResponseEnty]()
    val positionLevelDelDateUpdGlue = new VTOOrdersDelDateUPDPositionLevelGlue()
    val notificationData = ListBuffer[(Long, Int, Int, Int, Date, Date)]()
    try {
      con = RootApp.datasource.getConnection
      con.setAutoCommit(false)
      val vtoSupplierList = getVTOSuppList(con)
      orders.foreach(orderEnty => {
        val delDateOrdUpdResponseEnty = new DelDateOrdUpdResponseEnty()
        try {
          val orderType = getOrderType(orderEnty.getOrderNumber, con)
          val givenDelDate = CheckValidDate.strToDate(orderEnty.getDeliveryDate)
          val resultStr = givenOrdValid(orderEnty.getOrderNumber, con)
          val delDateUpdOrdPositionInfo = getOrderInfo(orderEnty.getOrderNumber, orderType, con)
          val ordDistInfoList = getDistInfoForOrder(orderEnty.getOrderNumber, orderType, con)
          /*Based on the given input validate the input ex: 1, 2, 3, 4, 5, 6, 7*/
          //1.
          if (resultStr.isEmpty()) {
            //2.
            if (givenDelDate.isDefined) {
              //3.
              if (delDateUpdOrdPositionInfo != null) {
                val (isCloseOnSat, isCloseOnSun, isCloseOnHoli) = isDCHoliday(delDateUpdOrdPositionInfo.dc, con)
                //4.
                if (vtoSupplierList.contains(delDateUpdOrdPositionInfo.suppNo)) {
                  /*Part A: Order Level service
                     * Here only two input parameters required i.e OrderNo  & modified delivery date
                     * remaining parameters AVG kept as zero
                     * */
                  if (orderEnty.getArtNumber == 0 && orderEnty.getVar == 0 && orderEnty.getBundle == 0) {
                    orderType match {
                      /*In this process deals for both PRED & STAS for Order Level(Part A:) */
                      case RootAppConstants.STOC_TYP => {
                        //5.
                        if (!DateUtil.isSameDay(givenDelDate.get, delDateUpdOrdPositionInfo.deliveryDate)) {
                          //6.
                          if (DateUtil.isSameDay(givenDelDate.get, currentDate) || givenDelDate.get.after(currentDate)) {
                            val responseStr = CheckValidDate.checkIsGivenDateValid(givenDelDate.get, isCloseOnSat, isCloseOnSun, isCloseOnHoli)
                            //7.
                            if (responseStr.isEmpty()) {
                              val modifiedDate = givenDelDate.get
                              /*To get updated stoc dist deldate*/
                              val updatedStocDistDelDate = CheckValidDate.getStocDistDelDate(modifiedDate)
                              /*To check the given delivery date before the actual delivery date
                               * case 1: true
                               * case 2: false
                               * Again in case 2 to check the given order have any distribution if not case A if exist case B*/
                              (modifiedDate.before(delDateUpdOrdPositionInfo.deliveryDate)) match {
                                //case 1:
                                case true => {
                                  /*set the linked orders for the given order*/
                                  setLinkedOrds(delDateUpdOrdPositionInfo, con)
                                  /*In the delivery preponement update the delivery day of the stoc order only because no need to update distributions*/
                                  doOrdDelDayUpd(delDateUpdOrdPositionInfo, modifiedDate, orderType, false, con)
                                  updateStatus4PreOrd(delDateUpdOrdPositionInfo.orderNo, delDateUpdOrdPositionInfo.tid, orderType, con)
                                  con.commit()
                                  /*Adding the response to notification List*/
                                  notificationData.+=((delDateUpdOrdPositionInfo.orderNo, delDateUpdOrdPositionInfo.dc, delDateUpdOrdPositionInfo.puar, delDateUpdOrdPositionInfo.suppNo, delDateUpdOrdPositionInfo.deliveryDate, modifiedDate))
                                 /*Adding the response to the List*/
                                  delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_SUCCESS)
                                  delDateOrdUpdResponseEnty.setReason(RootAppConstants.WS_DEL_DAY_UPD_SUCCESSFULLY)
                                  delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
                                  responseList.+=(delDateOrdUpdResponseEnty)
                                }
                                //case 2:
                                case false => {
                                  ordDistInfoList.isEmpty match {
                                    //case A
                                    case true =>
                                      /*set the linked orders for the given order*/
                                      setLinkedOrds(delDateUpdOrdPositionInfo, con);
                                      /*update the delivery day of the stoc order only because no distributions exist*/
                                      doOrdDelDayUpd(delDateUpdOrdPositionInfo, modifiedDate, orderType, false, con)
                                      updateStatus4PreOrd(delDateUpdOrdPositionInfo.orderNo, delDateUpdOrdPositionInfo.tid, orderType, con)
                                      con.commit()
                                      /*Adding the response to notification List*/
                                      notificationData.+=((delDateUpdOrdPositionInfo.orderNo, delDateUpdOrdPositionInfo.dc, delDateUpdOrdPositionInfo.puar, delDateUpdOrdPositionInfo.suppNo, delDateUpdOrdPositionInfo.deliveryDate, modifiedDate))
                                     /*Adding the response to the List*/
                                      delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_SUCCESS)
                                      delDateOrdUpdResponseEnty.setReason(RootAppConstants.WS_DEL_DAY_UPD_SUCCESSFULLY)
                                      delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
                                      responseList.+=(delDateOrdUpdResponseEnty)
                                      //case B
                                    case false => {
                                      /*update the delivery day for distributions*/
                                      doDelDayUpd(ordDistInfoList, updatedStocDistDelDate, con)
                                      /*set the linked orders for the given order*/
                                      setLinkedOrds(delDateUpdOrdPositionInfo, con);
                                      /*update the delivery day of the stoc order*/
                                      doOrdDelDayUpd(delDateUpdOrdPositionInfo, modifiedDate, orderType, true, con)
                                      updateStatus4PreOrd(delDateUpdOrdPositionInfo.orderNo, delDateUpdOrdPositionInfo.tid, orderType, con)
                                      con.commit()
                                      /*Adding the response to notification List*/
                                      notificationData.+=((delDateUpdOrdPositionInfo.orderNo, delDateUpdOrdPositionInfo.dc, delDateUpdOrdPositionInfo.puar, delDateUpdOrdPositionInfo.suppNo, delDateUpdOrdPositionInfo.deliveryDate, modifiedDate))
                                      /*Adding the response to the List*/
                                      delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_SUCCESS)
                                      delDateOrdUpdResponseEnty.setReason(RootAppConstants.WS_DEL_DAY_UPD_SUCCESSFULLY)
                                      delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
                                      responseList.+=(delDateOrdUpdResponseEnty)
                                    }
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
                      /*In this process deals for both BBXD & RUSH for Order Level(Part A:) */
                      case RootAppConstants.BBSU_TYP | RootAppConstants.RUSU_TYP => {
                        val leadTimeDate = DateUtil.getShiftedDay(givenDelDate.get, scala.math.abs(RootApp.bbxdLeadTime.toInt))
                        //5.
                        if (!DateUtil.isSameDay(givenDelDate.get, calLeadtimeCorrDelDateForDC(delDateUpdOrdPositionInfo.dc, delDateUpdOrdPositionInfo.deliveryDate, con))) {
                          //6.
                          if (DateUtil.isSameDay(givenDelDate.get, currentDate) || givenDelDate.get.after(currentDate)) {
                            val responseStr = CheckValidDate.checkIsGivenDateValid(givenDelDate.get, isCloseOnSat, isCloseOnSun, isCloseOnHoli)
                            //7.
                            if (responseStr.isEmpty()) {
                              val calculatedDate = CheckValidDate.checkIsValid(leadTimeDate)
                               /*update the delivery day of the BBXD/RUSH order*/
                              doOrdDelDayUpd(delDateUpdOrdPositionInfo, calculatedDate, orderType, true, con)
                              /*update the delivery day for distributions*/
                              doDelDayUpdForBBXDAndRUSH(ordDistInfoList, calculatedDate, con)
                              updateStatus4PreOrd(delDateUpdOrdPositionInfo.orderNo, delDateUpdOrdPositionInfo.tid, orderType, con)
                              con.commit()
                              /*Adding the response to notification List */
                              notificationData.+=((delDateUpdOrdPositionInfo.orderNo, delDateUpdOrdPositionInfo.dc, delDateUpdOrdPositionInfo.puar, delDateUpdOrdPositionInfo.suppNo, delDateUpdOrdPositionInfo.deliveryDate, leadTimeDate))
                               /*Adding the response to the List*/
                              delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_SUCCESS)
                              delDateOrdUpdResponseEnty.setReason(RootAppConstants.WS_DEL_DAY_UPD_SUCCESSFULLY)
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
                      case _ => // Nothing
                    }
                  } /*Part B: Position Level service
                     * Here all the input parameters required i.e OrderNo, modified delivery date & AVG
                     * */ else if (orderEnty.getArtNumber != 0 && orderEnty.getVar != 0 && orderEnty.getBundle != 0) {
                    val (suppNo, count) = vtoOrderSSuppExGlue.isValidOrderPosition(orderEnty.getOrderNumber, orderEnty.getArtNumber, orderEnty.getVar, orderEnty.getBundle, orderType, con)
                    if (count == 1) {
                      responseList.++=(positionLevelDelDateUpdGlue.getPositionLevelResponse(orderType, givenDelDate, orderEnty,
                        this, vtoSupplierList, delDateUpdOrdPositionInfo, ordDistInfoList, orderMap, vtoOrderSSuppExGlue, con))
                    } else {
                      delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
                      delDateOrdUpdResponseEnty.setReason(RootAppConstants.WS_ORDER_POSITION_INVALID)
                      delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
                      log.info(s"The given order :${orderEnty.getOrderNumber} is not eligible for delverydate update :" + RootAppConstants.WS_ORDER_INVALID)
                      responseList.+=(delDateOrdUpdResponseEnty)
                    }
                  } else {
                    delDateOrdUpdResponseEnty.setReason(RootAppConstants.WS_INPUT_NOT_VALID)
                    delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
                    delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
                    log.info(s"The given order :${orderEnty.getOrderNumber} is not eligible for delverydate update :" + RootAppConstants.WS_INPUT_NOT_VALID)
                    responseList.+=(delDateOrdUpdResponseEnty)
                  }
                } else {
                  delDateOrdUpdResponseEnty.setReason(RootAppConstants.WS_SUP_NOT_TO_TYP)
                  delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
                  delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
                  log.info(s"The supplier is not a TO type for this order :${orderEnty.getOrderNumber} :" + RootAppConstants.WS_SUP_NOT_TO_TYP)
                  responseList.+=(delDateOrdUpdResponseEnty)
                }
              } else {
                delDateOrdUpdResponseEnty.setReason(RootAppConstants.WS_ORDER_INVALID)
                delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
                delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
                log.info(s"The given order :${orderEnty.getOrderNumber} is not eligible for delverydate update :" + RootAppConstants.WS_ORDER_INVALID)
                responseList.+=(delDateOrdUpdResponseEnty)
              }
            } else {
              delDateOrdUpdResponseEnty.setReason(RootAppConstants.WS_DELIVERY_DATE_WRONG_FORMAT)
              delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
              delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
              log.info(s"The given delivery day is not a correct format for this order :${orderEnty.getOrderNumber} :" + RootAppConstants.WS_DELIVERY_DATE_WRONG_FORMAT)
              responseList.+=(delDateOrdUpdResponseEnty)
            }
          } else {
            delDateOrdUpdResponseEnty.setReason(resultStr)
            delDateOrdUpdResponseEnty.setStatus(RootAppConstants.WS_STATUS_FAIL)
            delDateOrdUpdResponseEnty.setDelDateOrder(orderEnty)
            log.info(s"The deliverydate update failed for :${orderEnty.getOrderNumber} :" + resultStr)
            responseList.+=(delDateOrdUpdResponseEnty)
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
      })
      if (notificationData.size > 0) {
        if (pushNotification(notificationData, con) == 1) notificationData.clear()
        con.commit()
      }
    } catch {
      case e: Exception       => log.error("getResponse() has Failed")
      case sqle: SQLException => log.error("getResponse() has failed")
    } finally {
      if (con != null) con.close()
    }
    delDateOrdUpdResponseAllEnty.setOrders(asJavaList(responseList))
    delDateOrdUpdResponseAllEnty
  } // end of getResponse

  def calLeadtimeCorrDelDateForDC(dcNum: Int, delDay: Date, con: Connection): Date = {
    var stmt: CallableStatement = null
    val date = new java.util.Date()
    var delDate: Date = null
    /** Get the In Memory Article Information */
    try {
      log.debug("Start exportPredOrders ...")
      stmt = con.prepareCall("{? = call zb020k01.GET_DC_DEL_DATE(?,?,?)}")
      log.debug(" calLeadtimeCorrDelDateForDC: function  call zb020k01.GET_DC_DEL_DATE(?,?,?) ")
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.DATE)
      //set Input parameters
      stmt.setInt(2, dcNum)
      stmt.setDate(3, DateUtil.toSqlDate(date))
      stmt.setDate(4, DateUtil.toSqlDate(delDay))
      // Execute the procedure call 
      stmt.execute()
      delDate = stmt.getDate(1)
    } catch {
      case sqlE: SQLException => log.error("calLeadtimeCorrDelDateForDC() operation is  failed:", sqlE)
      case e: Exception       => log.error("calLeadtimeCorrDelDateForDC() operation is  failed:", e)
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
    delDate
  }
  def givenOrdValid(OrderNo: Long, con: Connection): String = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var result = ""
    try {
      pStmt = con.prepareStatement(validateOrdQry)
      pStmt.setLong(1, OrderNo)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        val best_status = rs.getString("bestell_status")
        val delDay = rs.getDate("delDay")
        if (best_status == "NEW" || best_status == "IWO") result = RootAppConstants.WS_ORDER_NEW
        else if (best_status == "DEL") result = RootAppConstants.WS_ORDER_DEL
        else if (DateUtil.isHistoryDate(DateUtil.toUtilDate(delDay))) result = RootAppConstants.WS_HISTORY_ORD
        else result
      }
    } catch {
      case sqlE: SQLException => log.error("isValidOrder() operation is  failed:", sqlE)
      case e: Exception       => log.error("isValidOrder() operation is failed:", e)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    result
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

  def getDistInfoForOrder(orderNo: Long, orderType: String, con: Connection): ListBuffer[DelDateUpdDistInfo] = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val delDateUpdDistInfo = ListBuffer[DelDateUpdDistInfo]()
    val query = orderType match {
      case RootAppConstants.STOC_TYP => distInfoQry4STOC
      case RootAppConstants.BBSU_TYP | RootAppConstants.RUSU_TYP => distInfoQry4BBXD
      case _ => ""
    }
    try {
      pStmt = con.prepareStatement(query)
      pStmt.setLong(1, orderNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val delDateUpdDistInfoEnty = DelDateUpdDistInfo(rs.getLong("bestell_nr"),
          rs.getLong("tid"),
          rs.getLong("tid_lief"),
          rs.getLong("PROJEKT_XD_ID"),
          rs.getInt("PROJEKTARTIKEL_XD_ID"),
          rs.getInt("art_nr"),
          rs.getInt("var"),
          rs.getInt("gebi_nr"),
          rs.getInt("subsys_art_nr"),
          rs.getInt("LIEF_NR"),
          rs.getInt("LAGER_LIEF_NR"),
          rs.getInt("EKSG_XD_ID"),
          rs.getInt("HIER_LFD"),
          rs.getDate("stocorderdate"),
          rs.getDate("stocdeldate"),
          rs.getDate("distorderdate"),
          rs.getDate("distdeldate"),
          rs.getString("BESTELL_TYP"))
        delDateUpdDistInfo.+=(delDateUpdDistInfoEnty)
      }
    } catch {
      case e: Exception => {
        log.error("getDistInfoForOrder() has Failed")
        throw new CustomExceptions(RootAppConstants.WS_DIST_INFO_FAILED)
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    delDateUpdDistInfo
  }

  def getOrderInfo(orderNo: Long, orderType: String, con: Connection): DelDateUpdOrdPositionInfo = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var delDateUpdOrdPositionInfo: DelDateUpdOrdPositionInfo = null
    val query = orderType match {
      case RootAppConstants.STOC_TYP => validOrderCheckQry4STOC
      case RootAppConstants.BBSU_TYP | RootAppConstants.RUSU_TYP => validOrderCheckQry4BBXDOrRUSH
      case _ => ""
    }
    try {
      pStmt = con.prepareStatement(query)
      pStmt.setLong(1, orderNo)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        val projectId = rs.getLong("PROJEKT_XD_ID")
        val orderNo = rs.getLong("BESTELL_NR")
        val tid = rs.getLong("tid")
        val suppNo = rs.getInt("LIEF_NR")
        val dcNo = rs.getInt("LAGER_LIEF_NR")
        val orderDate = rs.getDate("BESTELL_DAT")
        val delDate = rs.getDate("LIEFER_DAT")
        val ordType = rs.getString("BESTELL_TYP")
        val puar = rs.getInt("eksg")
        delDateUpdOrdPositionInfo = DelDateUpdOrdPositionInfo(projectId, orderNo, tid, suppNo, dcNo, puar, orderDate, delDate, ordType)
      }
    } catch {
      case e: Exception => {
        log.error("checkIsValidOrder() has Failed")
        throw new CustomExceptions(RootAppConstants.WS_ORD_INFO_FAILED)
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    delDateUpdOrdPositionInfo
  }

  /**
   * set the linked orders for the given order
   */
  def setLinkedOrds(orderInfo: DelDateUpdOrdPositionInfo, con: Connection) = {
    val pStmt = con.prepareStatement(qry2GetLinkedOrds)
    var rs: java.sql.ResultSet = null
    try {
      log.debug("getDistDelDays:" + qry2GetLinkedOrds)
      pStmt.setLong(1, orderInfo.orderNo)
      pStmt.setLong(2, orderInfo.orderNo)
      pStmt.setLong(3, orderInfo.orderNo)
      pStmt.setLong(4, orderInfo.orderNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        if (orderInfo.orderNo != rs.getInt(1)) {
          orderInfo.linkedOrdnrs.+=(rs.getLong(1))
          val ordEntity = DelDateUpdOrdPositionInfo(rs.getLong(3), rs.getLong(1), rs.getLong(2), orderInfo.suppNo,
            orderInfo.dc, 0, orderInfo.orderDate, orderInfo.deliveryDate, orderInfo.orderType)
          // if (ordNrSet.contains(rs.getInt(1))) ordEntity.isOrdExistInList = true
          orderInfo.linkedOrds.+=(ordEntity)
        }
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("setLinkedOrds()  failed:", sqlE)
        throw new CustomExceptions(RootAppConstants.WS_LINKED_ORDERS_FAILED)
      }
      case e: Exception => {
        log.error("setLinkedOrds()  failed:", e)
        throw new CustomExceptions(RootAppConstants.WS_LINKED_ORDERS_FAILED)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
  } // end of setLinkedOrds  

  /*get all the distribution are made for the order which are in status 'NEW'*/
  def getDist2Ord(tid: Long, con: Connection): ListBuffer[(Int, Int)] = {
    var liDistProjArtId = new ListBuffer[(Int, Int)]
    var pstmt: PreparedStatement = null
    try {
      log.debug("qry2GetDist :=> " + qryToGetNewDistributions)
      pstmt = con.prepareStatement(qryToGetNewDistributions)
      pstmt.setLong(1, tid)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        liDistProjArtId.append((rs.getInt("dist"), rs.getInt("projArtId")))
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("canDistUpd2Zero ()  Getting  tid  failed  :", sqlE)
        throw new CustomExceptions(RootAppConstants.WS_NEW_DIST_INFO_FAILED)
      }
      case e: Throwable => {
        log.error("canDistUpd2Zero ()  Getting  tid failed :", e)
        throw new CustomExceptions(RootAppConstants.WS_NEW_DIST_INFO_FAILED)
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    liDistProjArtId
  } // end of canDistUpd2Zero

  def setBackStock(stockDiff: Float, tid: Long, projArtId: Int, con: Connection): Unit = {
    var pstmt: PreparedStatement = null
    try {
      /*set back the deleted qty in zb_lief_bestellung.verteilte_menge column*/
      log.debug(" updQry4SetBackStoc: " + updQry4SetBackStoc)

      log.debug(" setBackStock() => stockDiff: " + stockDiff)
      log.debug(" setBackStock() => tid: " + tid)
      log.debug(" setBackStock() => projArtId: " + projArtId)

      pstmt = con.prepareStatement(updQry4SetBackStoc)
      /* Updating the deleted stoc in  zb_lief_bestellung.verteilte_menge column  */
      pstmt.setFloat(1, stockDiff.unary_-) // akt_menge_1
      /* To set the auditing fields */
      pstmt.setString(2, RootAppConstants.WS_DEL_DATE_USER)
      pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
      /*where clauss*/
      pstmt.setLong(4, tid) // tid_lief
      pstmt.setInt(5, projArtId) // projektartikel_xd_id
      pstmt.execute()
      log.debug("setBackStock()   successfully done .. for tid[ " + tid + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("setBackStock() SQL operation is failed:", sqlE)
        throw new CustomExceptions(RootAppConstants.WS_FAILED_SET_BACK)
      }
      case e: Throwable => {
        log.error("setBackStock() operation is failed:", e)
        throw new CustomExceptions(RootAppConstants.WS_FAILED_SET_BACK)
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
  } // end of setBackStock

  def delDist4Ord(ordEnt: DelDateUpdOrdPositionInfo, con: Connection) {
    var pstmt: PreparedStatement = null
    try {
      /**
       *  get the distributions for the order
       *  parameter tid, con
       *  return: listbuffer of tupple of (sum of the dist and projArtId )
       *
       */
      val liDist2Ord = getDist2Ord(ordEnt.tid, con)
      liDist2Ord.size > 0 match {
        /*update the distribution to zero for the order in case distributions exists */
        case true => {
          pstmt = con.prepareStatement(updDistQty2ZeroQry)
          log.debug(" updDist2ZeroQuery=>" + updDistQty2ZeroQry)

          liDist2Ord.foreach(ele => {
            /* To set the auditing fields */
            pstmt.setString(1, RootAppConstants.WS_DEL_DATE_USER)
            pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
            /* where Clause  */
            pstmt.setLong(3, ordEnt.tid)
            pstmt.setLong(4, ele._2)
            pstmt.addBatch()
          })
          pstmt.executeBatch()

          /* set back the distribution zb_lief_bestellung */
          liDist2Ord.foreach(ele => {
            setBackStock(ele._1, ordEnt.tid, ele._2, con)
          })
          log.debug(" disrtibution update to zero   successfully  .. for ordNr[ " + ordEnt.orderNo + "]")
        }
        case _ => /*nothing to do */
      } // end of match 
    } catch {
      case sqlE: SQLException => {
        log.error("delDist4Ord() SQL operation is failed:", sqlE)
        throw new CustomExceptions(RootAppConstants.WS_UPD_DIST_FAILED)
      }
      case e: Throwable => {
        log.error("delDist4Ord() operation is failed:", e)
        throw new CustomExceptions(RootAppConstants.WS_UPD_DIST_FAILED)
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
  } // end of delDist4Ord

  /* update the delivery date for the order */
  def doOrdDelDayUpd(ordEnt: DelDateUpdOrdPositionInfo, deliveryDate: Date, orderType: String, isDistributions: Boolean = false, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(qtyOrdDelDayUpd)
      log.debug(" qtyOrdDelDayUpd=> " + qtyOrdDelDayUpd)

      pstmt.setDate(1, DateUtil.toSqlDate(deliveryDate)) //liefer_dat
      pstmt.setDate(2, DateUtil.toSqlDate(ordEnt.deliveryDate)) //liefer_dat_letzt
      /* To set the auditing fields */
      pstmt.setString(3, RootAppConstants.WS_DEL_DATE_USER)
      pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date())) //

      /* where Clause  */
      pstmt.setLong(5, ordEnt.orderNo)
      pstmt.executeUpdate()
      log.debug(" Order del day  upd successfully done .. for ordNr[ " + ordEnt.orderNo + "]")

      if (orderType == RootAppConstants.STOC_TYP && isDistributions) {
        delDist4Ord(ordEnt, con)

        /**
         *  To do the Delivery date update for Linked orders in back end
         */
        ordEnt.linkedOrds.filter(!_.isOrdExistInList).foreach(ordEntity => {
          pstmt.setDate(1, DateUtil.toSqlDate(deliveryDate)) //liefer_dat
          pstmt.setDate(2, DateUtil.toSqlDate(ordEnt.deliveryDate)) //liefer_dat_letzt
          /* To set the auditing fields */
          pstmt.setString(3, RootAppConstants.WS_DEL_DATE_USER)
          pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date())) //

          /* where Clause  */
          pstmt.setLong(5, ordEntity.orderNo)
          pstmt.executeUpdate()
          log.debug(" Order del day  upd successfully done .. for ordNr[ " + ordEntity.orderNo + "]")

          delDist4Ord(ordEntity, con)
        })
      }
    } catch {
      case sqlE: SQLException => {
        log.error("doOrdDelDayUpd() SQL operation is failed:", sqlE)
        throw new CustomExceptions(RootAppConstants.WS_DEL_DATE_UPD_FAILED)
      }
      case e: Throwable => {
        log.error("doOrdDelDayUpd() operation is failed:", e)
        throw new CustomExceptions(RootAppConstants.WS_DEL_DATE_UPD_FAILED)
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doOrdDelDayUpd

  /* To get the sales line id by giving project ID */
  def getProjectVlXdId(projXdId: Long, con: Connection): Int = {
    var result: Int = -1
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(sqlToFetchProjVlXdId)
      log.debug(" sqlToFetchProjVlXdId=> " + sqlToFetchProjVlXdId)
      pstmt.setLong(1, projXdId)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("PROJEKT_VL_XD_ID")
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getProjectVlXdId 

  /**
   * Generate sequence ID  for the table zb_bestellung table from the sequence  TID_SEQ
   */
  def getTID(con: Connection): Long = {
    var seq: Long = -1;
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(query4TID)
      log.debug(" query4TID =>" + query4TID)
      if (con != null) {
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("tid")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getTID() is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getTID() is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    seq
  } //end of getTID

  /* get the existing tid for the existing distribution store */
  def getExistingTID(stHierLfd: Int, projVLID: Int, dcNo: Int, delDay: Date, distDay: Date, con: Connection, distTyp: String = RootAppConstants.PRED_TYP): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    try {
      log.debug(" sqlToFetchExistingTID=> " + sqlToFetchExistingTID)
      pstmt = con.prepareStatement(sqlToFetchExistingTID)
      pstmt.setDate(1, DateUtil.toSqlDate(distDay)) // distribution order day
      pstmt.setDate(2, DateUtil.toSqlDate(delDay)) // distribution delivery day
      pstmt.setInt(3, dcNo)
      pstmt.setInt(4, stHierLfd)
      pstmt.setInt(5, projVLID)
      pstmt.setString(6, distTyp)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("tid")
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" getExistingTID ()  Getting  tid  failed  :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error(" getExistingTID ()  Getting  tid failed :", e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getExistingTID 

  def doDelDayUpd(distList: ListBuffer[DelDateUpdDistInfo], newDistDeliveryDate: Date, con: Connection, isNewOrd: Boolean = false, isSTOC: Boolean = false, isNewTid: Long = 0) = {
    var isExcHeadIns, isExcChildIns, isExcPREDDist = false
    var pstmtHead, pstmtChildDist, pstmtUpdDist: PreparedStatement = null
    try {
      isExcPREDDist = true
      /*insert into header table zb_bestellung*/
      pstmtHead = con.prepareStatement(qry4PredAndSTASHeaderTab)
      pstmtUpdDist = con.prepareStatement(qry2UpdDistWithDelDay)
      pstmtChildDist = con.prepareStatement(qry4XDDistIns)
      log.debug("doDelDayUpd()=>  query4DistHeaderTab: " + qry4PredAndSTASHeaderTab)
      log.debug("doDelDayUpd()=>  qry4XDDistIns: " + qry4XDDistIns)
      log.debug("doDelDayUpd()=>  qry2UpdDistWithDelDay: " + qry2UpdDistWithDelDay)
      distList.groupBy(ele => (ele.artNo, ele.varNo, ele.bundleNo, ele.projectId)).foreach(ele => {
        val projVLID = getProjectVlXdId(ele._1._4, con)
        ele._2.foreach(eleDistEnty => {
          var tid = getExistingTID(eleDistEnty.hierLfd, projVLID, eleDistEnty.dc, DateUtil.toSqlDate(newDistDeliveryDate), DateUtil.toSqlDate(eleDistEnty.distOrderDate), con, eleDistEnty.ordType)
          /*if record already exists in header table skip the insert in header table */
          if (tid == -1) {
            /* Get the TID from the sequence TID_SEQ  */
            tid = getTID(con)
            /*setting required parameter to header table zb_bestellung */
            pstmtHead.setLong(1, tid) //TID
            pstmtHead.setString(2, eleDistEnty.ordType)
            pstmtHead.setDate(3, DateUtil.toSqlDate(DateUtil.getDate(""))) // distribution order Day .In addArticle case always it is current bussiness day  
            pstmtHead.setDate(4, DateUtil.toSqlDate(newDistDeliveryDate))
            pstmtHead.setInt(5, eleDistEnty.dc) //LAGER_LIEF_NR
            pstmtHead.setString(6, STATUS_INITIAL)
            pstmtHead.setLong(7, eleDistEnty.projectId) //PROJEKT_XD_ID
            pstmtHead.setInt(8, projVLID) //projekt_vl_xd_id
            pstmtHead.setInt(9, eleDistEnty.hierLfd) // HIER_LFD    (store id)  
            pstmtHead.setInt(10, RootApp.vl_HierLfd) // HIER_LFD    (store id) 
            pstmtHead.setString(11, FAX_STATUS)
            /* To set the maintenance fields */
            pstmtHead.setString(12, RootAppConstants.WS_DEL_DATE_USER)
            pstmtHead.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtHead.setString(14, RootAppConstants.WS_DEL_DATE_USER)
            pstmtHead.setTimestamp(15, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtHead.setDate(16, DateUtil.toSqlDate(eleDistEnty.distDeliveryDate))
            pstmtHead.setInt(17, eleDistEnty.puarId)
            pstmtHead.addBatch()
            isExcHeadIns = true
          }
          /** update the distribution status with UPD in zb_bkz_verteilung for each store distribution record */
          pstmtUpdDist.setString(1, RootAppConstants.WS_DEL_DATE_USER)
          pstmtUpdDist.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
          pstmtUpdDist.setLong(3, eleDistEnty.tid) // existing TID
          pstmtUpdDist.setLong(4, eleDistEnty.tid_lief) // existing order reference 
          pstmtUpdDist.setLong(5, eleDistEnty.projArtID) // project article ID 
          pstmtUpdDist.addBatch()

          /** insert the new distribution in zb_bkz_verteilung with Dat_upd status for each store distribution record */

          pstmtChildDist.setLong(1, tid) //TID
          pstmtChildDist.setLong(2, if (isNewOrd) isNewTid else eleDistEnty.tid_lief) //TID_LIEF

          pstmtChildDist.setLong(3, 0) // MARKT_BESTELL_POS_1
          pstmtChildDist.setLong(4, 0) // MARKT_BESTELL_POS_2
          pstmtChildDist.setLong(5, 0) // MARKT_BESTELL_POS_3
          pstmtChildDist.setLong(6, 0) // MARKT_BESTELL_POS_4

          pstmtChildDist.setLong(7, 0) // MARKT_BESTELL_NR_1
          pstmtChildDist.setLong(8, 0) // MARKT_BESTELL_NR_2
          pstmtChildDist.setLong(9, 0) // MARKT_BESTELL_NR_3
          pstmtChildDist.setLong(10, 0) // MARKT_BESTELL_NR_4

          pstmtChildDist.setString(11, if (isNewOrd) null else RootAppConstants.STATUS_DAT_UPD) // STATUS
          pstmtChildDist.setString(12, if (isSTOC) STATUS_EPR else STATUS_EXP) // STATUS_EXPORT_STORE
          pstmtChildDist.setString(13, if (isSTOC) STATUS_EPR else STATUS_EXP) // STATUS_EXPORT_MDLS

          pstmtChildDist.setString(14, RootAppConstants.WS_DEL_DATE_USER)
          pstmtChildDist.setTimestamp(15, DateUtil.utilDateToSqlTimestamp(new Date()))
          pstmtChildDist.setString(16, RootAppConstants.WS_DEL_DATE_USER)
          pstmtChildDist.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))

          /* where clause parameter setting */
          pstmtChildDist.setLong(18, eleDistEnty.tid) //TID
          pstmtChildDist.setLong(19, eleDistEnty.tid_lief) //TID_LIEF
          pstmtChildDist.setInt(20, eleDistEnty.projArtID) //Project art id
          pstmtChildDist.addBatch()

          isExcChildIns = true
        })
        if (isExcHeadIns) pstmtHead.executeBatch()
        if (isExcChildIns) pstmtChildDist.executeBatch()
        if (isExcPREDDist) pstmtUpdDist.executeBatch()
      })
    } catch {
      case sqlE: SQLException => {
        log.error("doDelDayUpd() SQL operation is failed:", sqlE)
        throw new CustomExceptions(RootAppConstants.WS_DEL_UPD_FAILED_FOR_DIST)
      }
      case e: Throwable => {
        log.error("doDelDayUpd() operation is failed:", e)
        throw new CustomExceptions(RootAppConstants.WS_DEL_UPD_FAILED_FOR_DIST)
      }
    } finally {
      /* do finally operations */
      if (pstmtHead != null) pstmtHead.close()
      if (pstmtUpdDist != null) pstmtUpdDist.close()
      if (pstmtChildDist != null) pstmtChildDist.close()
    }
  }

  def doDelDayUpdForBBXDAndRUSH(distList: ListBuffer[DelDateUpdDistInfo], newDistDeliveryDate: Date, con: Connection) = {
    var pstmtDistHead, pstmtUpdDist: PreparedStatement = null
    var isExcHeadIns, isExcChildIns = false
    try {
      pstmtDistHead = con.prepareStatement(qry4PredAndSTASHeaderTab)
      pstmtUpdDist = con.prepareStatement(qry4BBXDDistDelDayUpd)
      distList.groupBy(ele => (ele.artNo, ele.varNo, ele.bundleNo, ele.projectId)).foreach(ele => {
        val projVLID = getProjectVlXdId(ele._1._4, con)
        ele._2.foreach(eleDistEnty => {
          var tid = getExistingTID(eleDistEnty.hierLfd, projVLID, eleDistEnty.dc, DateUtil.toSqlDate(newDistDeliveryDate), DateUtil.toSqlDate(eleDistEnty.distOrderDate), con, eleDistEnty.ordType)
          /*if record already exists in header table skip the insert in header table */
          if (tid == -1) {
            tid = getTID(con)
            pstmtDistHead.setLong(1, tid)
            pstmtDistHead.setString(2, eleDistEnty.ordType)
            pstmtDistHead.setDate(3, DateUtil.toSqlDate(eleDistEnty.distOrderDate))
            pstmtDistHead.setDate(4, DateUtil.toSqlDate(newDistDeliveryDate))
            pstmtDistHead.setInt(5, eleDistEnty.dc)
            pstmtDistHead.setString(6, null) //status
            pstmtDistHead.setLong(7, eleDistEnty.projectId)
            pstmtDistHead.setInt(8, projVLID)
            pstmtDistHead.setInt(9, eleDistEnty.hierLfd)
            pstmtDistHead.setObject(10, RootApp.vl_HierLfd)
            pstmtDistHead.setString(11, FAX_STATUS)
            pstmtDistHead.setString(12, RootAppConstants.WS_DEL_DATE_USER)
            pstmtDistHead.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtDistHead.setString(14, RootAppConstants.WS_DEL_DATE_USER)
            pstmtDistHead.setTimestamp(15, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtDistHead.setDate(16, DateUtil.toSqlDate(eleDistEnty.distDeliveryDate))
            pstmtDistHead.setInt(17, eleDistEnty.puarId)
            pstmtDistHead.addBatch()
            isExcHeadIns = true
          }

          pstmtUpdDist.setLong(1, tid)
          pstmtUpdDist.setString(2, RootAppConstants.WS_DEL_DATE_USER)
          pstmtUpdDist.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
          pstmtUpdDist.setObject(4, null) // existing markt_bestell_nr_1 value null                        
          pstmtUpdDist.setLong(5, eleDistEnty.tid) // existing TID
          pstmtUpdDist.setLong(6, eleDistEnty.tid_lief) // existing order reference 
          pstmtUpdDist.setLong(7, eleDistEnty.projArtID) // project article ID 

          pstmtUpdDist.addBatch()
          isExcChildIns = true
        })
        if (isExcHeadIns) pstmtDistHead.executeBatch()
        if (isExcChildIns) pstmtUpdDist.executeBatch()
      })
    } catch {

      case sqlE: SQLException => {
        log.error("doDelDayUpdForBBXDAndRUSH() SQL operation is failed:", sqlE)
        throw new CustomExceptions(RootAppConstants.WS_DEL_UPD_FAILED_FOR_DIST)
      }
      case e: Throwable => {
        log.error("doDelDayUpdForBBXDAndRUSH() operation is failed:", e)
        throw new CustomExceptions(RootAppConstants.WS_DEL_UPD_FAILED_FOR_DIST)
      }

    } finally {
      /* do finally operations */
      if (pstmtDistHead != null) pstmtDistHead.close()
      if (pstmtUpdDist != null) pstmtUpdDist.close()

    }
  }

  def updateStatus4PreOrd(orderNo: Long, tid: Long, orderType: String, con: Connection) = {
    var pStmtHead, pStmt: PreparedStatement = null
    try {
      pStmtHead = con.prepareStatement(updateHeadStatus)
      pStmtHead.setLong(1, orderNo)
      pStmtHead.executeUpdate()
      if (orderType == RootAppConstants.BBSU_TYP || orderType == RootAppConstants.RUSU_TYP) {
        pStmt = con.prepareStatement(updateDistStatus)
        pStmt.setLong(1, tid)
        pStmt.executeUpdate()
      }
    } catch {
      case e: Exception =>
        log.error("updateStatus4PreOrd() has Failed", e)
        throw new CustomExceptions(RootAppConstants.WS_PRE_ORDER_STATUS_UPD_FAILED)
    } finally {
      if (pStmt != null) pStmt.close()
      if (pStmtHead != null) pStmtHead.close()
    }
  }

  def isDCHoliday(dc: Int, con: Connection): (Boolean, Boolean, Boolean) = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var (isColseOnSat, isCloseOnSun, isCloseOnHoli) = (false, false, false)
    try {
      pstmt = con.prepareStatement("select close_on_sat as sat,close_on_sun as sun,close_on_hol as holi from zb_laeger where lief_nr=?")
      pstmt.setInt(1, dc)
      rs = pstmt.executeQuery()
      if (rs.next()) {
        isColseOnSat = if (rs.getInt(1) == 1) true else false
        isCloseOnSun = if (rs.getInt(2) == 1) true else false
        isCloseOnHoli = if (rs.getInt(3) == 1) true else false
      }
    } catch {
      case sqlE: SQLException => {
        log.error("isDCHoliday() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("isDCHoliday() operation is failed ")
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    }
    (isColseOnSat, isCloseOnSun, isCloseOnHoli)
  }

  def pushNotification(notificationData: ListBuffer[(Long, Int, Int, Int, Date, Date)], con: Connection): Int = {
    var pstmt, prepareStmt: PreparedStatement = null
    var seq = 0
    var result = -1
    var gson = new Gson()
    try {
      val l_eksg_m = notificationData.groupBy(e => e._3)
      l_eksg_m.foreach { e =>
        prepareStmt = con.prepareStatement("select zb_notification_seq.nextval as id from dual")
        var rs = prepareStmt.executeQuery()
        if (rs.next()) seq = rs.getInt("id")
        if (rs != null) rs.close()
        val l_notif_id = seq

        val menty = MessageEntity(ArrayBuffer(e._1.toString()), Set(e._1), "Buyers", false, true, "", new ListBuffer[Int](), "medium",
          DateUtil.df.parse(DateUtil.df.format(new Date())), "Delivery Day Update of POs via WS", "")
        val msg1 = "Delivery date is Updated via WS for orders, orderNo:DC:SupplierNo:OldDelDay:NewDelDay => \n"
        val msg2 = e._2.map { f => f._1 + ":" + f._2 + ":" + f._4 + ":" + DateUtil.formatDate(f._5) + ":" + DateUtil.formatDate(f._6) }.mkString(", ")
        val finalMessage = msg1 + msg2
        menty.message = if (finalMessage.length() > 4000) finalMessage.substring(0, 4000) else finalMessage
        val jsonObject = menty.toJsonObject("WS_UPDATE")
        jsonObject.messageId = l_notif_id
        val json = gson.toJson(jsonObject)

        pstmt = con.prepareStatement(InsertMessageQuery)
        pstmt.setInt(1, l_notif_id)
        pstmt.setString(2, jsonObject.headLine)
        pstmt.setString(3, json)
        pstmt.setString(4, RootAppConstants.WS_DEL_DATE_USER)
        pstmt.setInt(5, jsonObject.priority.toInt)
        pstmt.setDate(6, DateUtil.toSqlDate(DateUtil.today))
        pstmt.setDate(7, DateUtil.toSqlDate(DateUtil.today))
        pstmt.setString(8, RootAppConstants.WS_DEL_DATE_USER)
        pstmt.setTimestamp(9, DateUtil.utilDateToSqlTimestamp(new Date())) //START_DAT
        result = pstmt.executeUpdate()
      }

    } catch {
      case sqlE: SQLException => {
        log.error("pushNotification() SQL operation is failed " + sqlE)
        throw sqlE
        result = -1
      }
      case e: Throwable => {
        log.error("pushNotification() operation is failed " + e)
        throw e
        result = -1
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (prepareStmt != null) prepareStmt.close()
    }
    result
  }

  val InsertMessageQuery = """
     INSERT INTO zb_notification_xd(id,subject,message,sender,priority,gueltig_ab,gueltig_bis,erst_pers_nr,erst_dat) values(?,?,?,?,?,?,?,?,?)
    """

  /********************************SQL Queries************************************/

  val vtoSupQry = """ SELECT LIEF_NR as vtoSup,supp_type suppType, WS_KZ as wsFlag  FROM ZB_supplier """

  val validOrderCheckQry4STOC = """
   SELECT DISTINCT  zb.PROJEKT_XD_ID, zb.BESTELL_NR, zb.tid, zb.LIEF_NR, zb.LAGER_LIEF_NR, zb.BESTELL_DAT, zb.LIEFER_DAT, zb.BESTELL_TYP
   ,eksg.eksg eksg
    FROM zb_bestellung zb, ZB_LIEF_BESTELLUNG zlb, zb_eksg_xd  eksg
    where 1=1
    And zb.BESTELL_NR=?
    And zb.tid=zlb.tid 
    And eksg.eksg_xd_id =zb.eksg_xd_id
    And zb.bestell_status='EXP'
    And zb.LIEFER_DAT>=trunc(sysdate)
    And zlb.ARTIKEL_STATUS='EXP'
     """

  val validOrderCheckQry4BBXDOrRUSH = """
     select DISTINCT o.PROJEKT_XD_ID, o.BESTELL_NR, o.tid, o.LIEF_NR, o.LAGER_LIEF_NR, o.BESTELL_DAT, o.LIEFER_DAT, o.BESTELL_TYP
      ,eksg.eksg eksg
from zb_bestellung o,zb_bkz_verteilung sa, zb_eksg_xd  eksg
where 1=1
and o.tid=sa.tid_lief
and eksg.eksg_xd_id =o.eksg_xd_id
And o.LIEFER_DAT>=trunc(sysdate)
and o.bestell_typ in ('BBSU','RUSU')
AND o.bestell_status='EXP'
AND sa.status_export_mdls='EXP'
And o.BESTELL_NR=?
and sa.akt_menge_1>0
     """

  /**
   *        update the delivery day of the order
   */
  val qtyOrdDelDayUpd = """ 
	   				update zb_bestellung set bestell_status = '""" + RootAppConstants.STATUS_DAT_UPD + """'   
		   										, liefer_dat      = ? 
		   										, liefer_dat_letzt = ?
	   											, aend_pers_nr       = ?
		   										, letz_aend_dat      = ? 
												,bestellung_xd_id=1 
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
	   			"""

  val qry2GetLinkedOrds = """
                 select  bestell_nr, tid, projekt_xd_id from zb_bestellung zb
                    where 1=1 
                    and zb.bestell_typ='STOC'
                    and zb.bestell_status <>'CLO'
                    and zb.bestell_nr=?
                    union
                    select  bestell_nr, tid, projekt_xd_id from zb_bestellung zb
                    where 1=1 
                    and zb.bestell_typ='STOC'
                    and zb.bestell_status <>'CLO'
                    and (   zb.vorbest_xd_id =? 
                           or zb.bestell_nr in ( select  vorbest_xd_id 
                                                 from zb_lief_bestellung zbi 
                                                 where 1=1
                                                and zb.bestell_typ='STOC'
                                                and zb.bestell_status <>'CLO'
                                                 and zbi.bestell_nr =? 
                                                 )       
                      )    
                    UNION
                    select  bestell_nr, tid, projekt_xd_id from zb_bestellung zb
                    where 1=1 
                    and zb.bestell_typ='STOC'
                    and zb.bestell_status <>'CLO'
                    and   zb.vorbest_xd_id in ( select  vorbest_xd_id
                                                from zb_lief_bestellung zbi 
                                                where 1=1 
                                                and zb.bestell_typ='STOC'
                                                and zb.bestell_status <>'CLO'
                                                and  zbi.bestell_nr =?                            
                                                )
    
     
               """

  val qryToGetNewDistributions = """
  select sum( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) dist
        					,projektartikel_xd_id projArtId
  					from zb_bkz_verteilung 
					where 1=1 
						and  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0
						and wa_menge is null					
						and  tid_lief 				= ?
            and status_export_mdls = 'NEW'
            group by projektartikel_xd_id
  """

  /*
	 * If order delivery day is modified then if the distribution is exists   then update  the distributions to 0                             
	 */
  val updDistQty2ZeroQry = """
  	update  zb_bkz_verteilung zbv  set
   															zbv.status 			  = decode(zbv.status_export_mdls,'""" + RootAppConstants.STATUS_EXP + """', '""" + RootAppConstants.STATUS_QU_UPD + """'
																												  ,zbv.status
																												)
														 ,akt_menge_1             = 0
     													 ,akt_menge_2             = 0
     													 ,akt_menge_3             = 0
     													 ,akt_menge_4             = 0
     													 ,aend_pers_nr            = ?
     										    		 ,letz_aend_dat           = ?  
     										    		 ,bestellung_xd_id=0     
						where 1=1 
						and  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0
						and   wa_menge is null 
						and  tid_lief 				= ?
					    and  zbv.projektartikel_xd_id   = ? 	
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

  val distInfoQry4STOC = """
    SELECT o.bestell_nr, sa.tid, sa.tid_lief, o.PROJEKT_XD_ID, oa.PROJEKTARTIKEL_XD_ID,
sa.art_nr, sa.var, sa.gebi_nr, sa.subsys_art_nr, o.LIEF_NR, o.LAGER_LIEF_NR,
o.EKSG_XD_ID, s.HIER_LFD, o.bestell_dat as stocorderdate, o.LIEFER_DAT as stocdeldate,
s.bestell_dat as distorderdate, s.LIEFER_DAT as distdeldate, s.BESTELL_TYP     
  FROM zb_bestellung s, zb_bkz_verteilung sa,zb_bestellung o ,zb_lief_bestellung oa
 WHERE s.tid = sa.tid 
    and o.tid = sa.tid_lief
    and o.BESTELL_NR=?
    and o.tid=oa.TID
    and o.BESTELL_TYP='STOC'
    and oa.PROJEKTARTIKEL_XD_ID=sa.PROJEKTARTIKEL_XD_ID
    and s.bestell_typ in ('STAS','PRED')
    and sa.AKT_MENGE_1>0
    and sa.STATUS_EXPORT_MDLS in ('EXP', 'EPR')
    and oa.ARTIKEL_STATUS='EXP'
    and o.LIEFER_DAT>=trunc(sysdate)
    and o.bestell_status='EXP'
    """

  val distInfoQry4BBXD = """
    
 SELECT o.bestell_nr, sa.tid, sa.tid_lief, o.PROJEKT_XD_ID, oa.PROJEKTARTIKEL_XD_ID,
sa.art_nr, sa.var, sa.gebi_nr, sa.subsys_art_nr, o.LIEF_NR, o.LAGER_LIEF_NR,
o.EKSG_XD_ID, s.HIER_LFD, o.bestell_dat as stocorderdate, o.LIEFER_DAT as stocdeldate,
s.bestell_dat as distorderdate, s.LIEFER_DAT as distdeldate, s.BESTELL_TYP
FROM zb_bestellung s, zb_bkz_verteilung sa,zb_bestellung o ,zb_lief_bestellung oa
where 1=1
and o.TID=sa.TID_LIEF
and o.TID=oa.TID
and s.TID = sa.TID
and o.BESTELL_NR=?
and oa.PROJEKTARTIKEL_XD_ID=sa.PROJEKTARTIKEL_XD_ID
and o.bestell_typ in ('BBSU','RUSU')
and o.bestell_status='EXP'
and sa.AKT_MENGE_1>0
and sa.STATUS_EXPORT_MDLS in ('EXP', 'EPR')
    """

  val qry4PredAndSTASHeaderTab =
    """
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
						          LETZ_AEND_DAT,
    							  LIEFER_DAT_LETZT,
    							  EKSG_XD_ID 
						    	) values(
						    	 ?			    --  TID          1
						        ,null 			--  BESTELL_NR                                                           
						        ,?      --'""" + PRED_TYP + """'     --  BESTELL_TYP  2                                                       
						        ,?             --  BESTELL_DAT  3                                                      
						        ,?             --  LIEFER_DAT   4                                                       
						        ,1       	   --  ERSTE_ZWEITE_LIEF_KZ                                               
						        ,null          --  LIEF_NR                                                         
						        ,?             --  LAGER_LIEF_NR    5                                                  
						        ,? --'""" + STATUS_INITIAL + """'     --  STATUS  6                                                           
						        ,null          --  BESTELL_STATUS                                                     
						        ,null          --  BESTELL_ART                                                         
						        ,?          --  PROJEKT_XD_ID    7                                               
						        ,?          --  PROJEKT_VL_XD_ID 8                                                       
						        ,?          --  HIER_LFD    (store id) 9                                              
						        ,?          --  HIER_LFD_VL             10                                           
						        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
						        ,null       --  LIEFER_DAT_NAECHST                                                 
						        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
						        ,?       --  FAX_STATUS 11                                                        
						        ,null       --  KOMMENTAR                                                          
						        ,?          --  ERST_PERS_NR  12                                    
						        ,?          --  ERST_DAT      13                                                      
						        ,?          --  AEND_PERS_NR  14                                                       
						        ,?         --  LETZ_AEND_DAT 15
						        ,?         --  LIEFER_DAT_LETZT 16
						        ,?           --  EKSG_XD_ID 17
						        )
						        		"""

  /* query to update status  fields to EPR for the export trigger, @tobedone */
  val qry2UpdDistWithDelDay = """ 
						 update    zb_bkz_verteilung zbv 
								set zbv.status = '""" + RootAppConstants.STATUS_PRE_DEL + """'	
								   ,akt_menge_1             = 0
     							   ,akt_menge_2             = 0
     							   ,akt_menge_3             = 0
     							   ,akt_menge_4             = 0								
                                 ,zbv.aend_pers_nr   = ?
                                 ,zbv.letz_aend_dat  = ?
                                 ,zbv.bestellung_xd_id=1
                                 
								 
                        where 1          				= 1 
						and nvl(zbv.markt_bestell_nr_1,0) != 0
						and  zbv.tid                    = ?
		                and  zbv.tid_lief               = ?
                        and  zbv.projektartikel_xd_id   = ?
				"""

  val qry4XDDistIns = """
						insert into zb_bkz_verteilung 
								select  
								
								 ?  -- TID                            
								,?  -- TID_LIEF                       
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
								,? --MARKT_BESTELL_POS_1            
								,? --MARKT_BESTELL_POS_2            
								,? --MARKT_BESTELL_POS_3            
								,? --MARKT_BESTELL_POS_4            
								,? --MARKT_BESTELL_NR_1             
								,? --MARKT_BESTELL_NR_2             
								,? --MARKT_BESTELL_NR_3             
								,? --MARKT_BESTELL_NR_4             
								,MIAB_MENGE                     
								,VIELFACH_KZ                    
								,GESPERRT                       
								,VERTEIL_KZ                     
								,? -- STATUS                         
								,EXPORT_NUMMER                  
								,? -- STATUS_EXPORT_STORE            
								,? -- STATUS_EXPORT_MDLS             
								,? -- ERST_PERS_NR                   
								,? -- ERST_DAT                       
								,? -- AEND_PERS_NR                   
								,? -- LETZ_AEND_DAT                  
								,MARKT_BESTELL_ART_XD_ID        
								,MARKT_BESTELL_ART_LIEF_XD_ID   
								,PROJEKTARTIKEL_XD_ID           
								,MARKT_BESTELL_XD_ID            
								,BESTELLUNG_XD_ID               
								,MARKT_BEST_DAT_STATUS_XD_ID    
								,MARKT_BESTELL_VORBEST_XD_ID    
								,VORBEST_ART_XD_ID              
								,BESTELLUNG_ZUGEORDNET          
								,WA_MENGE                       
								,WA_BOX 
								,NULL--VK_SKU_GEBI_NR                         
								from zb_bkz_verteilung 
								where 1=1 
								and tid = ?
								and tid_lief = ?
								and projektartikel_xd_id = ? 
	  """

  /* Query to get the sales line id by giving the sales line number */
  val sqlToFetchProjVlXdId = """
	    select a.PROJEKT_VL_XD_ID from zb_PROJEKTE_VL_XD a , zb_projekte_xd b
		where b.PROJEKT_XD_ID = ?
		and a.PROJEKT_XD_ID  = b.PROJEKT_XD_ID 
		and b.status != '""" + STATUS_CLO + """'
	  """

  /* Query to get the TID of ZB_BESTELLUNG table*/
  val query4TID = "SELECT TID_SEQ.NEXTVAL as tid FROM dual"

  /*query to get the existing TID for the store of the same distribution delivery Day */
  val sqlToFetchExistingTID = """
	    select tid as tid 
    	from  zb_bestellung zb
		where 1=1 
		and trunc(bestell_dat) = ?
		and trunc(liefer_dat)  = ?
		and lager_lief_nr      = ? 
		and hier_lfd           = ?
		and projekt_vl_xd_id   = ?
    	and zb.bestell_typ     = ?
	  """

  val updateHeadStatus = """
    update zb_bestellung set bestellung_xd_id=1  where bestell_nr =?
    """

  val updateDistStatus = """
      update ZB_BKZ_VERTEILUNG set BESTELLUNG_XD_ID=1 where TID_LIEF=?
       and STATUS_EXPORT_MDLS='WWS'
       and nvl(bestellung_xd_id,0)!=2
    """

  /*in case of delivery day update , updating BBXD/RUSH   distribution records   */

  val qry4BBXDDistDelDayUpd = """  update    zb_bkz_verteilung zbv 
								    set zbv.tid = ?    												
								  -- ,zbv.status_export_mdls = '""" + RootAppConstants.STATUS_EPR + """'								   								   
						           ,zbv.aend_pers_nr      = ?
						           ,zbv.letz_aend_dat      = ?
								   ,zbv.markt_bestell_nr_1= ?
								   ,zbv.bestellung_xd_id=0
								 
						where  1 = 1					    
    					and zbv.tid          			= ? 	
						and zbv.tid_lief     			= ?
                        and zbv.projektartikel_xd_id   = ? 
						
		"""

  val validateOrdQry = """
  select bestell_status, liefer_dat delDay from zb_bestellung where bestell_nr=?
  """
}