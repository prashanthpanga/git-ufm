package net.metrosystems.ufm.mms.domain

import java.util.Date
object MMSStore{
  def apply() = new MMSStore(None,None,None,None,None,None)
}

@serializable
/**
 * This class is used to store information on stores
 * from MMS
 */
case class MMSStore(
  var storeHierLfd: Option[Long],
  var storeId: Option[Long],
  var storeName: Option[String],
  var storeSalesLine: Option[Int],
  var validFromDate: Option[Date],
  var validToDate: Option[Date]) {

}

