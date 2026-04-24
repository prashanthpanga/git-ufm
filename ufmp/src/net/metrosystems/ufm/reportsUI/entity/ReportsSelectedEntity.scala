package net.metrosystems.ufm.reportsUI.entity

import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.web.RootAppConstants

/**
 * Reports UI screen selected entity
 */

@serializable
case class ReportsSelectedEntity(var rType:String,
					  	   	var puar:Int,
					  	   	var sl:Int,
					  	   	var ordDayFrm:Date,
					  	   	var ordDayTill:Date,
					  	   	var delDayFrm:Date,
					  	   	var delDayTill:Date,
					  	   	var assrt:String,
					  	   	var suplrNos:String,
					  	   	var artNos:String,
					  	   	var stores:String,
					  	   	var prices:Boolean,
					  	   	var subSysArt:Boolean,
					  	   	var ean:Boolean,
					  	   	var rFormat:String = RootAppConstants.REPORT_EXCEL_MIMETYPE) extends StateChange {
  var assrtNameWithStatus = ""
  var rptTypVal = ""
  var dcNo = "" 

}