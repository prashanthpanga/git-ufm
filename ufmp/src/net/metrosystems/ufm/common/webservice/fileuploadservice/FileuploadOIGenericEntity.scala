package net.metrosystems.ufm.common.webservice.fileuploadservice

import java.util.Date

case class FileuploadOIGenericEntity(   
  var puar:Int, 
  var execId:Long= -1l,
  var ordNo:Long=  -1l,
  var ordDay:Date=null,
  var delDay:Date=null,
  var suppNo:Int,
  var ordTyp:String="", 
  var ord_status:String="",
  var sid:Int= 0  
){  
  
  var projId:Long=0L
  
  var dcDeldate:Date=null
}