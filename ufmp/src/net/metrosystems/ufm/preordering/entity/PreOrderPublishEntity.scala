package net.metrosystems.ufm.preordering.entity

import java.util.Date
import scala.collection.mutable.ListBuffer

case class PreOrderPublishEntity (
     var preOrderId:Long,
     var preOrd_avg_id:Long,
     var salesDay_from:java.util.Date,
     var salesDay_to:java.util.Date,
     var fixedstoreDelDays:String,
     var fixedPlatformDeldays : String="",
     var store_grp_id:Long){
  
  private var _storeDcDelDaysList = new ListBuffer[(Date, Date)]()
  
  def getStoreDCDeldayList = _storeDcDelDaysList
  def setStoreDCDeldayList_=(value: ListBuffer[(Date, Date)]): Unit = {
    _storeDcDelDaysList = value
  }
  
  private var _salesDaysList = new ListBuffer[Date]()
  def getSalesDaysList = _salesDaysList
  def setSalesDaysList_=(value:ListBuffer[Date]): Unit = {
    _salesDaysList = value
  }
  
  
}