package net.metrosystems.ufm.common.reports

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.reports.entity.{ ReportsGlue, ReportsEntity }
import java.util.{ Calendar, TimeZone, Locale }
import net.metrosystems.base.web.{ RootAppConstants, RootWebpage, RootApp }
import net.metrosystems.ufm.common.reports.entity.{ ReportDescription, ReportsRsltEntity }
import de.mgi.mms.ufm2.reporting.core.{ DataModelReflector, ReportGenerator, HeaderDataReflector }
import scala.collection.mutable.ListBuffer
import scala.collection.immutable.TreeMap
import de.mgi.mms.ufm2.reporting.core.ReportType
import net.metrosystems.base.util.DateUtil
import scala.collection.JavaConversions._
import scala.annotation.serializable
import net.metrosystems.ufm.reportsUI.ReportsScreen
import net.metrosystems.ufm.orderstatus.OrderStatusHelper
import org.apache.wicket.model.ResourceModel
import net.metrosystems.ufm.suppliercommunication.SCScreen
import net.metrosystems.ufm.suppliercommunication.handlers.SCOperationHandlerExport

/**
 * Common Report creation class for all screen that uses reports
 */
@serializable
class Reports(rd: ReportDescription) extends Reportable {

  var reportGlue: ReportsGlue = null
  val ms = rd.mainScreen

  /**
   * Actual report creation method for all screen and for all report types
   */

  def prepareReport(): String = {
    log.debug("runReport method start")
    val rptMsg = rd.parentView match {
      case RootAppConstants.REPORT_SCREEN_VIEW => createReport4ReportScreen()
      case RootAppConstants.ORDER_HELPER_VIEW => createReport4OrderStatus()
      case RootAppConstants.SUPPLIER_COMMUNICATION_VIEW => createReport4ScScreen()
      case RootAppConstants.FILEUPLOAD_SCREEN_VIEW => createReport4FileUploadScreen()
      case _ => {
        log.error("Parent Screen not Matchin , for " + rd.parentView)
        "Parent Screen not Matching"
      }
    }
    log.debug("runReport method end")
    rptMsg
  }

  /**  create The Report for OrderStatus*/

  def createReport4OrderStatus(): String = {
    var rptMsg = ""
    try {
      val gen = getReportGeneration("OrderStatusXLS.xml")
      val hdr = new HeaderDataReflector()
      val typ = rd.props.get("TYPE").get.asInstanceOf[Integer]
      hdr.setTitle(getOrdStatusHeader(typ))
      val reportData = getreportGlue().getTodaysOrdStatData(typ)
      //if (!reportData.isEmpty) {
        gen.addDataModelReflector(getDataModelReflector(reportData.toList, hdr, "SuppliersOpenNotifiedOrderedStatus"))
        rptMsg = runReport(ReportType.XLS, gen)
     /* } else {
        rptMsg = "No Data Availble for report data"
      }*/
    } catch {
      case e: Exception =>
        log.error("Report creation Failed in Order status,  Due to :" ,e)
        rptMsg = "Reprot creation Failed "
    }
    rptMsg
  }

  /**  Create The Report for Report Screen*/

  def createReport4ReportScreen(): String = {
    var rptMsg = ""
    var hdr: HeaderDataReflector = null
    var dmr: DataModelReflector[ReportsRsltEntity] = null
    try {
      val reportEnty = rd.props.get("ReportEntity").get.asInstanceOf[ReportsEntity]
      val repResultList = getreportGlue().getReportData(rd)

      // if (!repResultList.isEmpty) {
      val rptDescName = reportEnty.rptDefName.toLowerCase().substring(0, 1).toUpperCase() + reportEnty.rptDefName.toLowerCase().substring(1) + ".xml"
      val gen = getReportGeneration(rptDescName)
      gen.add("showprice", getBooleanValue(rd.props.get("showPrices")))
      gen.add("showsubsys", getBooleanValue(rd.props.get("showSubSysArt")))
      gen.add("showean", getBooleanValue(rd.props.get("showEan")))

      var runRpt = false
      if (!reportEnty.rptDefName.trim().equals(RootAppConstants.REPORT_TYPE_SOQ)) {
        var groupedMap = TreeMap[String, ListBuffer[ReportsRsltEntity]]()

        /** QC 30529 -> DEV list - strange behaviour when unsing Assortment as criteria 
         * If repResultList is empty then the generated report is not opening properly so for that providing an empty dmr to report generation */
        repResultList.isEmpty match {
          case true => {
            hdr = new HeaderDataReflector()
            dmr = getDataModelReflector(repResultList.toList, hdr, reportEnty.rptDefName)
            if (dmr != null) {
              gen.addDataModelReflector(dmr)
              runRpt = true
            }
          }
          case false => {
        repResultList.foreach(rsltEnty => {
          val ordDelDate = if (reportEnty.rptDefName.trim().equals(RootAppConstants.REPORT_TYPE_DEVLIST))
            String.valueOf(rsltEnty.orderDate.getTime() + rsltEnty.deliveryDate.getTime())
          else if (reportEnty.rptDefName.trim().equals(RootAppConstants.REPORT_TYPE_PAXD))
            rsltEnty.supplierNumber + "_" + rsltEnty.deliveryDate.getTime()
          else {
            log.error("Invalid Report Type")
            ""
          }
          var lvo = groupedMap.get(ordDelDate)
          if (lvo == None) {
            lvo = Some(ListBuffer[ReportsRsltEntity]())
            groupedMap.+=(ordDelDate -> lvo.get)
          }
          if (lvo != None) lvo.get.+=(rsltEnty)
        })
        groupedMap.keySet.foreach(key => {
          val ordDelLst = groupedMap.get(key).get
          val vo = ordDelLst.head
          hdr = new HeaderDataReflector()
          if (reportEnty.rptDefName.trim().equals(RootAppConstants.REPORT_TYPE_DEVLIST))
            hdr.setOrderDate(vo.orderDate)
          else if (reportEnty.rptDefName.trim().equals(RootAppConstants.REPORT_TYPE_PAXD)) {
            hdr.setSupplierNumber(vo.supplierNumber.toString())
            hdr.setSupplierName(vo.supplierNumber.toString() + "'s Name")
          } else {
            log.error("Invalid Report Type")
          }
          hdr.setDeliveryDate(vo.deliveryDate)
          dmr = getDataModelReflector(ordDelLst.toList, hdr, reportEnty.rptDefName)
          if (dmr != null) {
            gen.addDataModelReflector(dmr)
            runRpt = true
          }
        })
          }
        }
      } else {
        hdr = new HeaderDataReflector()
        hdr.setDeliveryDate(DateUtil.getCurrentDate())
        dmr = getDataModelReflector(repResultList.toList, hdr, reportEnty.rptDefName)
        if (dmr != null) {
          gen.addDataModelReflector(dmr)
          runRpt = true
        }
      }
      if (runRpt) rptMsg = runReport(ReportType.XLS, gen)
      //} else rptMsg = RootAppConstants.NO_REPORT_DATA
    } catch {
      case e: Exception =>
        log.error("Report creation Failed in Report Screen, Due to :" ,e)
        rptMsg = "Reprot creation Failed"
    }
    rptMsg
  }

  /**To get Boolean value from Option */
  def getBooleanValue(optValue: Option[Any]): Boolean = {
    optValue match {
      case Some(x) => optValue.get.toString().toBoolean
      case _ => false
    }
  }
  /**
   * create the Report for SCSScreen
   */
  def createReport4ScScreen(): String = {
    var rptMsg = ""
    if (ms.isInstanceOf[SCScreen]) {
      try {
        val scScreen = ms.asInstanceOf[SCScreen]
        scScreen.getSCOperationHandler.runReport(rd)
      } catch {
        case e: Exception =>
          log.error("Report creation Failed in Supplier communication, Due to :" ,e)
          rptMsg = "Reprot creation Failed"
      }
    } else {
      log.error("Instance matching problem in Reports for supplier Communiction")
      rptMsg = "Instance matching problem in Reports for supplier Communiction"
    }
    rptMsg
  }
  
  
   /**
   * create the Report for FileUploadScreen
   */
  def createReport4FileUploadScreen(): String = {
    var rptMsg = ""
    if (true) {
      try {
        val scOperationHandlerExport = rd.props.get("FILEUPLOADEXPORT").get.asInstanceOf[SCOperationHandlerExport]
        scOperationHandlerExport.runReport(rd)
        
      } catch {
        case e: Exception =>
          log.error("Report creation Failed in FileUpload screen, Due to :" ,e)
          rptMsg = "Reprot creation Failed"
      }
    } else {
      log.error("Instance matching problem in Reports for FileUpload screen")
      rptMsg = "Instance matching problem in Reports for FileUpload screen"
    }
    rptMsg
  }

  /**
   * prepares and returns ReportGenarator used by Report Framework
   */

  def getReportGeneration(rptDescName: String): ReportGenerator = {
    val locale = if (ms != null) ms.rootSession.getLocale() else Locale.getDefault
    val gen = new ReportGenerator(rptDescName, locale, new ReportsOutputStream(rd))
    gen.addResource("net.metrosystems.base.web.config.reports")
    gen.addResource("net.metrosystems.base.web.config.reports", new Locale("en", "US"))
    gen
  }

  /**
   * prepares and returns DataModelReflector used by Report Framework
   */

  def getDataModelReflector(reportData: List[ReportsRsltEntity], hdr: HeaderDataReflector, repName: String): DataModelReflector[ReportsRsltEntity] = {
    val dmr = new DataModelReflector[ReportsRsltEntity](reportData.toList, repName)
    dmr.addAdditionalProperties(hdr)
    dmr
  }

  /**
   * runs the report generation process by calling run(repType) method of Report Framework
   */

  def runReport(repType: ReportType, gen: ReportGenerator): String = {
    var rptMsg = ""
    try {
      gen.run(repType)
    } catch {
      case e: Exception =>
        log.error("Error generation in report run method" ,e)
        rptMsg = "Error generation in report run method"
    }
    rptMsg
  }

  /**
   * gives the order status header information based on report type
   */

  def getOrdStatusHeader(typ: Int): String = {
    val repHeader = typ match {
      case RootAppConstants.SUPPLIERS_ORDERED => ResourceLoader.getKeyVal("report_status_header") + ": " + ResourceLoader.getKeyVal("header_suppliers_ordered")
      case RootAppConstants.SUPPLIERS_NOTIFIED => ResourceLoader.getKeyVal("report_status_header") + ": " + ResourceLoader.getKeyVal("header_suppliers_notified")
      case RootAppConstants.OPEN_ORDERS => ResourceLoader.getKeyVal("report_status_header") + ": " + ResourceLoader.getKeyVal("header_open_orders")
      case _ => log.info("Matching condition happend"); ""
    }
    repHeader
  }

  /**create Glue object with selected criteria*/

  def getreportGlue() = {
    if (reportGlue == null) {
      val repEnty = if (ms != null && ms.isInstanceOf[ReportsScreen]) rd.props.get("ReportEntity").get.asInstanceOf[ReportsEntity] else null
      reportGlue = new ReportsGlue(repEnty)
    }
    reportGlue
  } //end of getreportGlue

}