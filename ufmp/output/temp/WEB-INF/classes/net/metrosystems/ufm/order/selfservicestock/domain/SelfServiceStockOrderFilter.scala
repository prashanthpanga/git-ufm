package net.metrosystems.ufm.order.selfservicestock.domain

import java.util.Date
import net.metrosystems.base.util._
/**
 * This class is used in order to
 * store search criteria for SelfServiceStockOrder feature
 */
object SelfServiceStockOrderFilter {
  def apply() = new SelfServiceStockOrderFilter(None, None, None, None, None, None, "",None,"")
}
case class SelfServiceStockOrderFilter(
  var articleNumber: Option[String],
  var salesLine: Option[Int],
  var purchaseArea: Option[Int],
  var storeId: Option[String],
  var orderDay: Option[Date],
  var storeHierLfd: Option[Int],
  var merchGrp:String,
  var deliveryDay: Option[Date], 
  var loggedInUserID: String) {
  
  def getDeliveryDay(): Date = {
    deliveryDay.getOrElse(new Date())
  }
  def setDeliveryDay(deliveryDayParameter: Date) {
    deliveryDay = Option(deliveryDayParameter)
  }
  
  def setOrderDay(orderDayParameter: Date) {
    orderDay = Option(orderDayParameter)
  }
  def getOrderDay(): Date = {
    orderDay.getOrElse(new Date())
  }

  def getPurchaseArea(): String = {
    purchaseArea.getOrElse(0).toString()
  }
  
  def getPurchaseAreaAsInt(): Int = {
    purchaseArea.getOrElse(0)
  }
  def setPurchaseArea(purchaseAreaParameter: String) {
    purchaseArea =if(purchaseAreaParameter!=null && purchaseAreaParameter.size>0) Option(purchaseAreaParameter.toInt) else None
  }

  def getStoreId(): String = {
    storeId.getOrElse(0).toString()
  }
  def setStoreId(storeIdParameter: String) {
    storeId = Option(storeIdParameter)
  }
  

  def isHistoryMode = {
    !DateUtil.isCurrentDate(getOrderDay)
  }


}