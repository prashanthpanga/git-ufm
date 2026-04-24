package net.metrosystems.ufm.orderimport.entity

import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil

@serializable
case class OIFilterEntity(var puar: Int,
  var loadedDate: Date,
  var fileName: String) {

  /* To get the where clause based on the selected filter values */
  def getWhereClause(): StringBuffer = {
    val resultQuery = new StringBuffer()
    /* This sub query will execute only when puar is not null */
    if (puar != 0) resultQuery.append(" and eksg = " + puar)
    if (loadedDate != null) resultQuery.append(" and trunc(start_dat) = \'" + DateUtil.getQueryDate(loadedDate) + "\'") 
    resultQuery
  } // end of getWhereClause 
  
    var osDelDayCheck:Boolean = false
    var priceCheck:Boolean = false

  private var loggedInUsrID = ""

  /* To set the logged in user id */
  def loggedInUserID = loggedInUsrID 
  def loggedInUserID_=(s: String): Unit = {
    loggedInUsrID = s
  }
  
  def isCurrentDate():Boolean = DateUtil.isCurrentDate(loadedDate)
  def isHistoryDate():Boolean = DateUtil.isHistoryDate(loadedDate)
  def isFutureDate():Boolean  = (!isCurrentDate && !isHistoryDate)

} // end of OIFilterEntity