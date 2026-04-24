package net.metrosystems.ufm.storequantities.entity

import java.util.Date
import net.metrosystems.base.util.DateUtil

case class SQAdlOrderInfoEntity(var artNr:Int,
                              var varNr:Int,
                              var gebiNr:Int,
                              var suppNr:String=null,
                              var orderDays:String="",
                              var delivaryDays:String="",
                              var leadTime:Int=0,
                              var nextOrderDay:Date=DateUtil.today,
                              var nextDeliveryDate:Date=DateUtil.today,
                              var nextDeliveryDate2:Date=DateUtil.today,
                              var overNextOrderDay:Date=DateUtil.today,
                              var overNextDeliveryDate:Date=DateUtil.today,
                              var overNextDeliveryDate2:Date=DateUtil.today
                              ) {
  var suppName:String = ""
  var menge_stk:Float=0.0f
  
}