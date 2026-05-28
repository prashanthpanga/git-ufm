package net.metrosystems.ufm.preorderingDistribution.entity

import scala.collection.mutable.ListBuffer
import java.util.Date
import net.metrosystems.base.util.DateUtil
@serializable
case class PreOrderSelFilterEntity(var _puar: Int,
  var assortment: String,
  var _salesPeriod:String,
  var capturePeriod:String,
  var salesDesc:String,
  var _status:String,
  var _defId:String
    ) {

  var eksg:Int=0
  var assortmentID=0
  
   def puar = _puar
  def puar_=(value: Int): Unit = {
    _puar = value
  }
 
   def capturingPeriod = capturePeriod
  def capturingPeriod_=(value: String): Unit = {
    capturePeriod = value
  }

  def salesPeriod = _salesPeriod
  def salesPeriod_=(value: String): Unit = {
    _salesPeriod = value
  }

  def salesDescription = salesDesc
  def salesDescription_=(value: String): Unit = {
    salesPeriod = value
  }
  
  def status = _status
  def status_=(value: String): Unit = {
    _status = value
  }
  
  def defId = _defId
  def defId_=(value: String): Unit = {
    _defId = value
  }
  
  /*
   * where cluase for select filter
   * */
  def getWhereClause(): StringBuffer = {
    var resultQuery = new StringBuffer()
  if(_defId != null && !_defId.equals("")) { 
    (_defId != null && !_defId.equals("")) match {
      case true => resultQuery.append(s" AND PO.PREORD_ID = '${_defId}'")
      case _    => //Nothing
    }
  }
  else{
    
    (salesPeriod != null && !salesPeriod.equals("")) match {
      case true => resultQuery.append(s"and trunc(po.store_sales_from) = TO_DATE('${DateUtil.toSqlDate(salesPeriod.split("-")(0).trim())}', 'YYYY-MM-DD') and trunc(po.store_sales_to) = TO_DATE('${DateUtil.toSqlDate(salesPeriod.split("-")(1).trim())}', 'YYYY-MM-DD')") //resultQuery.append("")
      case _    => //Nothing
    }

    (capturePeriod != null && !capturePeriod.equals("")) match {
      case true => resultQuery.append(s" and trunc(po.store_capture_from) = TO_DATE('${DateUtil.toSqlDate(capturePeriod.split("-")(0).trim())}', 'YYYY-MM-DD') and trunc(po.store_capture_to) = TO_DATE('${DateUtil.toSqlDate(capturePeriod.split("-")(1).trim())}', 'YYYY-MM-DD') ")
      case _    => //Nothing
    }

    (salesDesc != null && !salesDesc.equals("")) match {
      case true => resultQuery.append(s" AND REPLACE( sales_desc,'''','') = '${salesDesc}'")
      case _    => //Nothing
    }
    
   /* (_status != null && !_status.equals("")) match {
      case true => resultQuery.append(s" AND PO.STATUS = '${_status}'")
      case _    => //Nothing
    }*/
    
  }

    resultQuery
  } // end of getWhereClause
 
  
}