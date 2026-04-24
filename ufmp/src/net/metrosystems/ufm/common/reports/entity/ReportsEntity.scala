package net.metrosystems.ufm.common.reports.entity

import java.util.Date
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.web.RootAppConstants
/**
 * Main reports Entity for report generation(Used by report framework)
 */
@serializable
case class ReportsEntity(   var rType:String,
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
					  	   	var rFormat:String = RootAppConstants.REPORT_EXCEL_MIMETYPE,
					  	   	var dcNo:Int,
					  	   	var rptDefName:String = null) extends StateChange {

}