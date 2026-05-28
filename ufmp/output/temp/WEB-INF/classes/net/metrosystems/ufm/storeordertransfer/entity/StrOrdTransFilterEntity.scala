package net.metrosystems.ufm.storeordertransfer.entity

import java.util.Date
import scala.collection.mutable.ArrayBuffer
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil.getQueryDate
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil

@serializable
case class StrOrdTransFilterEntity(var sl: String,
								   var puar: String,
								   var ordDay: Date) {

 /* *//** This method checks whether the order day is specified or not*//*
  def isValidCriteria(): Boolean = {
    if ((ordDay == null || ordDay.equals(""))) false else true
  }*/

  def getWhereClause(): StringBuffer = {
    var resultQuery = new StringBuffer()
    /**Order day is given*/
    if (ordDay != null) {
      resultQuery.append(" AND s.bestell_dat = \'" + DateUtil.getQueryDate(ordDay) + "\'")
    }
    /**PUAR is given*/
    if (puar != null) {
      resultQuery.append(" AND eksg.eksg = " + puar)
    }
    resultQuery.append(" )  GROUP BY zeitpunkt_markt_import, bkz,hier_lfd, erste_zweite_lief_kz")
    resultQuery.append(" ORDER BY bkz, zeitpunkt_markt_import")
    resultQuery
  }
}