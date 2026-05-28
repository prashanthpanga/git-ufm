package net.metrosystems.ufm.preorderstore.entity

import net.metrosystems.base.util.DateUtil
/**
 * PreOrderStoreFilterEntity hold's filter info
 */
case class PreOrderStoreFilterEntity(private var projectID: Long,
                                     private var projectName: String,
                                     private var _puar: Int,
                                     private var _sid: String,
                                     private var _capturingPeriod: String,
                                     private var _salesPeriod: String,
                                     private var _salesDescription: String) {

  private var _userId: String = ""

  /*
   * setters & getters
   * */
  def puar = _puar
  def puar_=(value: Int): Unit = {
    _puar = value
  }

  def sid = _sid
  def sid_=(value: String): Unit = {
    _sid = value
  }

  def capturingPeriod = _capturingPeriod
  def capturingPeriod_=(value: String): Unit = {
    _capturingPeriod = value
  }

  def salesPeriod = _salesPeriod
  def salesPeriod_=(value: String): Unit = {
    _salesPeriod = value
  }

  def salesDescription = _salesDescription
  def salesDescription_=(value: String): Unit = {
    _salesDescription = value
  }

  def getUserId = _userId
  def setUserId_=(value: String): Unit = {
    _userId = value
  }

  /*
   * where cluase for select filter
   * */
  def getWhereClause(): StringBuffer = {
    var resultQuery = new StringBuffer()
    (salesPeriod != null && !salesPeriod.equals("")) match {
      case true => resultQuery.append(s"and trunc(po.store_sales_from) = TO_DATE('${DateUtil.toSqlDate(salesPeriod.split("-")(0).trim())}', 'YYYY-MM-DD') and trunc(po.store_sales_to) = TO_DATE('${DateUtil.toSqlDate(salesPeriod.split("-")(1).trim())}', 'YYYY-MM-DD')") //resultQuery.append("")
      case _    => //Nothing
    }

    (capturingPeriod != null && !capturingPeriod.equals("")) match {
      case true => resultQuery.append(s" and trunc(po.store_capture_from) = TO_DATE('${DateUtil.toSqlDate(capturingPeriod.split("-")(0).trim())}', 'YYYY-MM-DD') and trunc(po.store_capture_to) = TO_DATE('${DateUtil.toSqlDate(capturingPeriod.split("-")(1).trim())}', 'YYYY-MM-DD') ")
      case _    => //Nothing
    }

    (salesDescription != null && !salesDescription.equals("")) match {
      case true => resultQuery.append(s" AND REPLACE( sales_desc,'''','') = '${salesDescription}'")
      case _    => //Nothing
    }

    resultQuery
  } // end of getWhereClause

}