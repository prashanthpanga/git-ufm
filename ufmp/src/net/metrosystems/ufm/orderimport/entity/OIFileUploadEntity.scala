package net.metrosystems.ufm.orderimport.entity

import java.util.Date
import scala.annotation.serializable

@serializable
case class OIFileUploadEntity(var fileName: String) {

    private var loggedInUsrID = ""
    
    var osDelDayCheck:Boolean = false
    var priceCheck:Boolean = false

  /* To set the logged in user id */
  def loggedInUserID = loggedInUsrID 
  def loggedInUserID_=(s: String): Unit = {
    loggedInUsrID = s
  }

} // end of OIFileUploadEntity