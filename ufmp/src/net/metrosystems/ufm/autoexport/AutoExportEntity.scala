package net.metrosystems.ufm.autoexport

import java.util.Date

case class AutoExportEntity(
   var isSA:Boolean,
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
   var storeGroupID:String,
   var AutoExport_flagStatus:Int,
   var cot:String,
   var isAutoExport:Boolean,
   var proType:Int
){
var isSplitAllowed=false
var pushThrough =false
var isSTAS = (proType ==2)
var isBBXD = (proType ==0  || proType ==1 || proType==3 || proType==4)
//var isDSD = (proType==4)
}