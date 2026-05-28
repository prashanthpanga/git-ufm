package net.metrosystems.ufm.preorderingDistribution.entity
import java.util.Date
import scala.collection.mutable.ListBuffer
@serializable
case class PreOrderExportEntity(var isSA:Boolean,
   var proId:String,
   var proName:String,
   var cutOff:Int,
   var puar:Int,
   var slHierNo:Int,
   var slNo:Int,
   var ordDate:Date,
   var delDate:Date,
   var corrDcDelDay:Date,
   var ordType:String,
   var mode:String,
   var view:String,
   var articlesWithQuantitiesEnabled:Boolean,
   var storesWithQuantitiesEnabled:Boolean,
   var isPreOrder:Boolean,
   var proType:Int,
   var preOrderID:Int,
   var storeGroupID:String="") {
  
  var isSplitAllowed=false
  var stocOrdersForDelDay =ListBuffer[Long]()
  var strlfd = 0

var isSTAS = (proType ==2)
var isDSD =  (proType==4)
var isRUSH = (proType ==0  || proType ==1 || proType==3 )
}





