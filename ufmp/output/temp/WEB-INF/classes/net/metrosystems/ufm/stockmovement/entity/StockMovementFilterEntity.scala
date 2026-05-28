package net.metrosystems.ufm.stockmovement.entity

import java.util.Date
import scala.collection.mutable.ArrayBuffer

@serializable
case class StockMovementFilterEntity(var puar: Int,
                                     var dcList: ArrayBuffer[String] =  ArrayBuffer[String] (),
                                     var artNr: String,
                                     var subSysNr: String,
                                     var artDesc: String,
                                     var suppNr: String,
                                     var ordNr: String) {
  var userID = ""
  var fromDay = new Date()
  var untilDay = new Date()
  var ordType = ""
  //var onlyRecentUpdates = true

}