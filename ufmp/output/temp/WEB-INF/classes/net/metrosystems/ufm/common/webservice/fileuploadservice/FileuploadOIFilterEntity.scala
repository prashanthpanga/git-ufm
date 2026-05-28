package net.metrosystems.ufm.common.webservice.fileuploadservice

import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil

@serializable
case class FileuploadOIFilterEntity(var puar: Int,
  var loadedDate: Date) {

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