package net.metrosystems.ufm.orderstatus

import net.metrosystems.ufm.common.reports.entity.ReportDescription
import java.util.Calendar
import java.util.TimeZone
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootWebpage
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.base.web.RootAppConstants

class OrderStatusHelper(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  def pageCaption(): String = { "Order Status" }

  /** Yellow Panel and Button Panel */
  def yellowPanel = new EmptyPanel("yellowPanel")

  def buttonPanel = new EmptyPanel("buttonPanel")
  
  val menuKey = pageParameters.get("menuKey").toString()
  if (menuKey != null && !menuKey.equals("")) initRepDesc(menuKey)

  def initRepDesc(typ: String): String = {
    val rd = new ReportDescription(rootSession.userId)
    var mesg = ""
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
        rd.mainScreen_=(Some(this))
        rd.addProp("MESSAGES", new ListBuffer[String])
        rd.parentView_=(RootAppConstants.ORDER_HELPER_VIEW)
        val success = rootSession.reportProxy.addReportDescription(rd)
        if (success != null) {
          mesg = success
        } else {
          mesg = "No data found for specified criteria"
        }
      }else {
        log.error("No matching condition in order status menu")
      }
    } catch {
      case e: Exception => log.error("Failed in OrderStatusHelper Report description creation,due to ",e)
    }
    mesg
  }

}