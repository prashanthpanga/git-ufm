package net.metrosystems.ufm.preordering.entity

import net.metrosystems.base.util.DateUtil

import java.util.Date
case class PreOrderSelFilterEntity(
  var projektID: Int,
  var assrtName: String,
  var puar: Int,
  var SalesDateValidFrom: java.util.Date = new Date,
  var SalesDateValidUntill: java.util.Date = new Date,
  var SaesCaptureDateValidFrom: java.util.Date = new Date,
  var SalesCaptureDateValidUntill: java.util.Date = new Date,
  var storeGroup: String,
  var _status: String,
  var flowType: String,
  var execId: Int = 0) {
  var orderDay: java.util.Date = new java.util.Date()
  var userID = ""
  var storeGroupID: Option[Int] = None
  var storeGroupName: String = ""
  var assortType: Int = 0
  var saAssortExpStatus: Int = 0

  def status = _status
  def status_=(s: String): Unit = {
    // setChangeType(StateChangeType.UPDATE)
    _status = s
  }

  /* To get the where clause based on the selected filter values */
  def getWhereClause(): StringBuffer = {

    val resultQuery = new StringBuffer()

    if (puar != 0) {
      resultQuery.append(" and ek.eksg=" + puar
        + "")
    }
    if (status != "" && status != null) {
      resultQuery.append("  and pre.status= \'" + status.trim()
        + "\'")
    }
    if (execId != 0) {
      resultQuery.append(" and pre.preord_id= " + execId
        + "")
    }

    /*delDayFrom and DelDayUntil are given*/
    if (SalesDateValidFrom != null) {

      resultQuery.append(" AND trunc(pre.store_sales_from) >= \'" + DateUtil.getQueryDate(SalesDateValidFrom) + "\'")
    }
    if (SalesDateValidUntill != null) {
      resultQuery.append(" AND trunc(pre.store_sales_to) <= \'" + DateUtil.getQueryDate(SalesDateValidUntill) + "\'")
    }

    resultQuery
  }

}