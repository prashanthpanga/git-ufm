package net.metrosystems.ufm.storequantities.entity

import java.util.Date

case class SQOpenOrderEntity(var sgNr:Int,
                              var openOrders:Int,
                              var deliveryDate:Date,
                              var OrdQty:Float,
                              var promoId:Int) {
  
}