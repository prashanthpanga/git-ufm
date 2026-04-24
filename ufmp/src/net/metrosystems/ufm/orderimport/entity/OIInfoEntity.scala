package net.metrosystems.ufm.orderimport.entity

import java.util.Date

import scala.annotation.serializable

@serializable
case class OIInfoEntity(var puar: Int,
  var fileName: String,
  var startDate:String,
  var endDate:String,
  var status:String,
  var execId:Long,
  var createdBy:String,
  var isErrExists :Boolean =false , 
  var isSendBtnEnable:Boolean = false,
  var isOSCheck:Boolean=false
){
  
  var isSelectedRow = false
}
  
  
