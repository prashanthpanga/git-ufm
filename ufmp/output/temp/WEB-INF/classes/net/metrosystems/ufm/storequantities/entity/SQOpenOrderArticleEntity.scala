package net.metrosystems.ufm.storequantities.entity

import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb

case class SQOpenOrderArticleEntity(var sgNr:Int,
                              var artNr:Int,
                              var varNr:Int,
                              var gebiNr:Int,
                              var ordType:String= "",
                              var openOrders:Float =0,
                              var orderDate: Date,
                              var deliveryDate:Date,
                              var wishQty:Float = 0f,
                              var OrdQty:Float,
                              var promoId:Long,
                              var orderNr:Long,
                              var status:String ="",
                              var colorCode:String = "",
                              var storeHierLfd:Int = 0) {
  val avg = ArtVarGeb(artNr,varNr,gebiNr)
   var artDesc:  String="" 
   var varDesc:  String=""
   var subSysNr = 0
   var skuBdl:String="0"
  
}