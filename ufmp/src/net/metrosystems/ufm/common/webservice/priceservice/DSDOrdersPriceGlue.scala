package net.metrosystems.ufm.common.webservice.priceservice

import java.util.Date
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.JavaConversions.asJavaList
import java.text.{ParseException, SimpleDateFormat}
import java.sql.{Connection, ResultSet, SQLException, PreparedStatement}

class DSDOrdersPriceGlue {
  
  val responseEnty = new DSDResponseEnty()
  val dateTimeFormat = new SimpleDateFormat("dd.MM.yyyy HH:mm:ss")
  
  def getDSDOrders(fromDate: String, toDate: String): DSDResponseEnty = {
    var con: Connection = null
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val listBuffer = ListBuffer[DSDOrderEnty]()
    try {
      val resultQry = (!fromDate.isEmpty() & !toDate.isEmpty()) match {
        case true  => (qryForExpRec + whereCondForBothFromAndToDates)
        case false => (qryForExpRec + whereCondFromDateOnly)
      }
      con = RootApp.datasource.getConnection
      pStmt = con.prepareStatement(resultQry)
      pStmt.setString(1, fromDate)
      if (!toDate.isEmpty()) pStmt.setString(2, toDate)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val storeId = rs.getInt("bkz")
        val articleNo = rs.getInt("art_nr")
        val variant = rs.getInt("var")
        val salesBundleNo = rs.getInt("vk_gebi_nr")
        val supplier = rs.getInt("lief_nr")
        val orderNumber = rs.getInt("best_nr")
        val invoiceBuyingPrice = rs.getFloat("stgrp")
        listBuffer += (new DSDOrderEnty(storeId, articleNo, variant, salesBundleNo, supplier, orderNumber, invoiceBuyingPrice))
      }
      responseEnty.setOrdersData(asJavaList(listBuffer))
      responseEnty.setStatusMessage(if(listBuffer.nonEmpty)"Ok" else "No Data available at the moment")
    } catch {
      case e: Exception       => log.error("getDSDOrders() operation is  failed:", e)
      case sqle: SQLException => log.error("getDSDOrders() operation is  failed:", sqle)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
    responseEnty
  }


  def validateFromDate(fromDate: String)={
    var fromDtStr: Option[String] = None
    val message = new StringBuffer()
    try {
      if (fromDate != null && fromDate.nonEmpty) {
        val fromDt = dateTimeFormat.parse(fromDate)
        fromDtStr = Some(dateTimeFormat.format(fromDt))
      }
    } catch {
      case pe: ParseException => log.error(""); message.append("From Date is in wrong fromat")
    }
    (fromDtStr, message)
  }
  
  def validateToDate(toDate: String) = {
    var toDtStr: Option[String] = None
    val message = new StringBuffer()
    try {
      if (toDate != null && toDate.nonEmpty) {
        val fromDt = dateTimeFormat.parse(toDate)
        toDtStr = Some(dateTimeFormat.format(fromDt))
      }
    } catch {
      case pe: ParseException => log.error(""); message.append("TO Date is in wrong fromat")
    }
    (toDtStr, message)
  }
  
 /**********************************SQL Queries************************************/
  
  val qryForExpRec = "select bkz, art_nr, var, vk_gebi_nr, lief_nr, best_nr, stgrp from ZB_T_EXPORT_TD where TRANS_OUT_KZ=2 and ufm_exp_typ=6 "

  val whereCondFromDateOnly = "and LETZ_AEND_DAT>=TO_DATE(?,'DD.MM.YYYY HH24:MI:SS')"
  
  val whereCondForBothFromAndToDates = "and LETZ_AEND_DAT between TO_DATE(?,'DD.MM.YYYY HH24:MI:SS') and TO_DATE(?,'DD.MM.YYYY HH24:MI:SS')"
}