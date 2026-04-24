package net.metrosystems.ufm.orderstatus

import net.metrosystems.ufm.common.reports.entity.ReportDescription
import java.util.Calendar
import java.util.TimeZone
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.reports.ReportProxy
import net.metrosystems.ufm.common.reports.ResourceLoader
import java.util.Locale

class OrderStatusServiceHelper {
	
/**After redesign of the supplier Assignment and Home page, remove this class,no need */
	

  def initRepDesc(typ: String,userId:String,loc:Locale): String = {
	ResourceLoader.locale_=(loc)
    val rd = new ReportDescription(userId)
    try {
      val rptName = typ match {
        case "menu_order_status_notified" => {
          rd.addProp("TYPE", RootAppConstants.SUPPLIERS_NOTIFIED)
          "Order-Status-Notified"
        }
        case "menu_order_status_ordered" => {
          rd.addProp("TYPE", RootAppConstants.SUPPLIERS_ORDERED)
          "Order-Status-Ordered"
        }
        case "menu_order_status_open" => {
          rd.addProp("TYPE", RootAppConstants.OPEN_ORDERS)
          "Order-Status-Open"
        }
        case _ => log.info("No values matching" + typ); ""
      }
      if (rptName != "") {
        rd.onInitialize("r", RootAppConstants.REPORT_EXCEL, rptName)
        rd.mimeType_=(RootAppConstants.REPORT_EXCEL_MIMETYPE)
        rd.mainScreen_=(null)
        rd.addProp("MESSAGES", new ListBuffer[String])
        rd.parentView_=(RootAppConstants.ORDER_HELPER_VIEW)

        val repMsg = ReportProxy.userReports.filter(ele => ele.reportName.equals(rd.reportName) & ele.mimeType.equals(rd.mimeType)).isEmpty match {
          case true => { ReportProxy.userReports.append(rd); ResourceLoader.getKeyVal("info_report_begining") + rd.reportName + ResourceLoader.getKeyVal("info_report_started") }
          case false => ResourceLoader.getKeyVal("info_report_begining") + rd.reportName + ResourceLoader.getKeyVal("info_report_already_started")
        }
        repMsg
      } else {
        "No data found for specified criteria"
      }
    } catch {
      case e: Exception => log.error("Failed in OrderStatusHelper Report description creation,due to " ,e); ""
    }
  }

}