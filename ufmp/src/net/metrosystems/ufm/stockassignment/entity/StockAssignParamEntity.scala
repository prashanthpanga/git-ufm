package net.metrosystems.ufm.stockassignment.entity

import java.util.Date
import net.metrosystems.base.util.DateUtil

@serializable
case class StockAssignParamEntity(
  var puar: Int,
  var projektID: Int,
  var assrtName: String,
  var selDC:String = ""
  ) {  
  var orderDay: Date = null
  var deliveryDaySID: String = ""     // Date string 
  var cutOffTime: String     = "1"
  var artWithQuant           = false
  var storesWithQuant        = false
  var quantityGap            = ""
}