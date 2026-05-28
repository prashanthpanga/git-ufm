package net.metrosystems.ufm.stockorder.comp

import java.io.{ BufferedOutputStream, FileOutputStream, IOException, ObjectOutput, ObjectOutputStream, OutputStream }
import java.lang.Override
import java.util.Date
import java.text.NumberFormat
import java.util.Locale
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ListMap }
import scala.math.BigDecimal.double2bigDecimal
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import org.apache.wicket.model.Model
import org.apache.wicket.request.{ IRequestCycle, IRequestHandler }
import org.apache.wicket.request.mapper.parameter.PageParameters
import javax.servlet.http.HttpServletResponse
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.label.{ MSLabel , MSFloatLabel}
import net.metrosystems.base.web.component.link.MSIndicatingAjaxSortLink
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.stockorder.entity.StkOrdReportDisplayEntity
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.link.Link
import java.text.SimpleDateFormat
import net.metrosystems.base.web.RootApp
import org.apache.wicket.markup.html.basic.Label

class StockOrderReportPanel(val reportPageParam: PageParameters = new PageParameters()) extends RootWebpage(reportPageParam) {

  /* Page Caption and Title Set */
  def pageCaption: String = getKeyVal("lStOSReportCaption")
  override def title = getKeyVal("lStOSReportCaption")

  /* Filter -- Yellow Panel */
  def yellowPanel = new EmptyPanel("yellowPanel")
  def buttonPanel = new EmptyPanel("buttonPanel")

  /**
   * Initial method fired. Sets the menu item not visible
   */
  override def onInitialize() {
    super.onInitialize()
    this.menulv.setVisible(false)
  }

  /**
   * Add the WMC
   */
  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  add(mainwmc)

  /**
   * Returns the current date minus the no of days requested as parameter
   */
  def returnDate(x: Int): java.util.Date = {
    var dateKey = new Date()
    dateKey = new Date(lpDate.getYear(), lpDate.getMonth(), lpDate.getDate() - x)
    return dateKey
  }

  var lpDate = DateUtil.getDate(DateUtil.dateFormat.format(new Date()))

  val dateFormat = new SimpleDateFormat("dd.MM")
  val sysDateFormat = new SimpleDateFormat("dd.MM.yyyy HH:mm:ss")

  /**
   * method to write to a file. not used currently
   */
  def writeArticleInfoToFile(): Unit = {
    try {
      val file: OutputStream = new FileOutputStream("C:\\INIT\\StoreOrder.csv")
      val buffer: OutputStream = new BufferedOutputStream(file)
      val output: ObjectOutput = new ObjectOutputStream(buffer)

      val data1 = lbReport.toList

      try {
        output.writeObject()
      } finally {
        output.close()
      }
    } catch {
      case io: IOException => log.error("Cannot perform wirte operation." ,io)
      case _: Throwable => log.debug("Cannot perform wirte operation.")
    }

  } //end of writeArticleInfoToFile

  val lblSg = getKeyVal("lStOSReportSG")
  val lblArtNr = getKeyVal("lStOSReportArtNr")
  val lblVarNr = getKeyVal("lStOSReportVarNr")
  val lblGebiNr = getKeyVal("lStOSReportGebiNr")
  val lblSubsys = getKeyVal("lStOSReportSubsys")
  val lblArtDesc = getKeyVal("lStOSReportArtDesc")
  val lblSortText = getKeyVal("lStOSReportSortText")
  val lblSizeText = getKeyVal("lStOSReportSizeText")
  val lblCbb = getKeyVal("lStOSReportCbb")
  val lblDc = getKeyVal("lStOSReportDc")
  val lblMerchandiseGroup = getKeyVal("lStOSReportMerchandiseGroup")
  val lblAssortment = getKeyVal("lStOSReportAssortment")
  val lblSalesBundleQuantity = getKeyVal("lStOSReportSalesBundleQuantity")

  val lblDay1 = display(returnDate(0).getDay()) + ":" + dateFormat.format(returnDate(0))
  val lblDay2 = display(returnDate(1).getDay()) + ":" + dateFormat.format(returnDate(1))
  val lblDay3 = display(returnDate(2).getDay()) + ":" + dateFormat.format(returnDate(2))
  val lblDay4 = display(returnDate(3).getDay()) + ":" + dateFormat.format(returnDate(3))
  val lblDay5 = display(returnDate(4).getDay()) + ":" + dateFormat.format(returnDate(4))
  val lblDay6 = display(returnDate(5).getDay()) + ":" + dateFormat.format(returnDate(5))
  val lblDay7 = display(returnDate(6).getDay()) + ":" + dateFormat.format(returnDate(6))
  val lblDay8 = display(returnDate(7).getDay()) + ":" + dateFormat.format(returnDate(7))
  val lblDay9 = display(returnDate(8).getDay()) + ":" + dateFormat.format(returnDate(8))
  val lblDay10 = display(returnDate(9).getDay()) + ":" + dateFormat.format(returnDate(9))
  val lblDay11 = display(returnDate(10).getDay()) + ":" + dateFormat.format(returnDate(10))
  val lblDay12 = display(returnDate(11).getDay()) + ":" + dateFormat.format(returnDate(11))
  val lblDay13 = display(returnDate(12).getDay()) + ":" + dateFormat.format(returnDate(12))
  val lblDay14 = display(returnDate(13).getDay()) + ":" + dateFormat.format(returnDate(13))
  val lblDay15 = display(returnDate(14).getDay()) + ":" + dateFormat.format(returnDate(14))
  val lblDay16 = display(returnDate(15).getDay()) + ":" + dateFormat.format(returnDate(15))
  val lblDay17 = display(returnDate(16).getDay()) + ":" + dateFormat.format(returnDate(16))
  val lblDay18 = display(returnDate(17).getDay()) + ":" + dateFormat.format(returnDate(17))
  val lblDay19 = display(returnDate(18).getDay()) + ":" + dateFormat.format(returnDate(18))
  val lblDay20 = display(returnDate(19).getDay()) + ":" + dateFormat.format(returnDate(19))
  val lblDay21 = display(returnDate(20).getDay()) + ":" + dateFormat.format(returnDate(20))
  val lblDay22 = display(returnDate(21).getDay()) + ":" + dateFormat.format(returnDate(21))
  val lblDay23 = display(returnDate(22).getDay()) + ":" + dateFormat.format(returnDate(22))
  val lblDay24 = display(returnDate(23).getDay()) + ":" + dateFormat.format(returnDate(23))
  val lblDay25 = display(returnDate(24).getDay()) + ":" + dateFormat.format(returnDate(24))
  val lblDay26 = display(returnDate(25).getDay()) + ":" + dateFormat.format(returnDate(25))
  val lblDay27 = display(returnDate(26).getDay()) + ":" + dateFormat.format(returnDate(26))
  val lblDay28 = display(returnDate(27).getDay()) + ":" + dateFormat.format(returnDate(27))
  val lblDay29 = display(returnDate(28).getDay()) + ":" + dateFormat.format(returnDate(28))
  val lblDay30 = display(returnDate(29).getDay()) + ":" + dateFormat.format(returnDate(29))
  val lblDay31 = display(returnDate(30).getDay()) + ":" + dateFormat.format(returnDate(30))
  val lblDay32 = display(returnDate(31).getDay()) + ":" + dateFormat.format(returnDate(31))
  val lblDay33 = display(returnDate(32).getDay()) + ":" + dateFormat.format(returnDate(32))
  val lblDay34 = display(returnDate(33).getDay()) + ":" + dateFormat.format(returnDate(33))
  val lblDay35 = display(returnDate(34).getDay()) + ":" + dateFormat.format(returnDate(34))
  val lblDay36 = display(returnDate(35).getDay()) + ":" + dateFormat.format(returnDate(35))

  val lblMinSalesBundle = getKeyVal("lStOSReportMinSalesBundle")
  val lblMaxSalesBundle = getKeyVal("lStOSReportMaxSalesBundle")

  val lblMinBuyingBundle = getKeyVal("lStOSReportMinBuyingBundle")
  val lblMaxBuyingBundle = getKeyVal("lStOSReportMaxBuyingBundle")

  /**
   * Export link , which onclick , exports the report to a csv file
   */

  var exportCSV = new Link("ExportCSV") {

    override def onClick() {
      getRequestCycle().scheduleRequestHandlerAfterCurrent(new IRequestHandler() {

        override def detach(requestCycle: IRequestCycle) {}

        override def respond(requestCycle: IRequestCycle) {
          try {
            val httpResponse = requestCycle.getResponse().getContainerResponse().asInstanceOf[HttpServletResponse]
            httpResponse.setContentType("text/csv")
            httpResponse.setHeader("Content-disposition", "attachment; filename=" + "StoreOrderHistory.csv")
            val res = httpResponse.getOutputStream()
            //To make Excel recognize the CSV file is encoded in UTF-8 
            //BOM is added at the start of the file   
            val bom = Array(239.toByte, 187.toByte, 191.toByte)
            res.write(bom)
            res.write(createExportData.toString().getBytes("UTF-8"))
          } catch {
            case e: IllegalStateException => log.error("")
            case _: Throwable => log.error("")
          }
        }
      });
    } // End of onClick method				   
  } // End of ExportCSV

  exportCSV.setOutputMarkupId(true)
  mainwmc add (exportCSV)
  exportCSV.setVisible(true)

  /**
   * Prepares the data for exporting the report to csv file
   */
  def createExportData(): StringBuffer = {

    /* Code for future enhancement , if needed to support the locale.*/
    //liExport.append(quotes+ele._varDesc.replace("\"","")+quotes)   
    //val nf = NumberFormat.getInstance(rootSession.getLocale()));
    //nf.setGroupingUsed(true);

    /* Fetches the current list to display */
    val data1 = lbReport.toList
    val liExport = new ListBuffer[Any]()
    val numFormater = NumberFormat.getInstance(RootApp.getDBLocale4Number)

    liExport.clear()
    var sb = new StringBuffer("sep=;\n")

    val firstPart = lblSg + ";" + lblArtNr + ";" + lblVarNr + ";" + lblGebiNr + ";" + lblSubsys + ";" + lblArtDesc + ";" + lblSortText + ";" +
      lblSizeText + ";" + lblCbb + ";" + lblDc + ";" + lblMerchandiseGroup + ";" + lblAssortment + ";" + lblSalesBundleQuantity + ";"
    val lbDays = lblDay1 + ";" + lblDay2 + ";" + lblDay3 + ";" + lblDay4 + ";" + lblDay5 + ";" + lblDay6 + ";" + lblDay7 + ";" + lblDay8 + ";" +
      lblDay9 + ";" + lblDay10 + ";" + lblDay11 + ";" + lblDay12 + ";" + lblDay13 + ";" + lblDay14 + ";" 
    val lbDays1=  lblDay15 + ";" + lblDay16 + ";" + lblDay17 + ";" + lblDay18 + ";" + lblDay19 + ";" + lblDay20 + ";" +
      lblDay21 + ";" + lblDay22 + ";" + lblDay23 + ";" + lblDay24 + ";" + lblDay25 + ";" + lblDay26 + ";" +
      lblDay27 + ";" + lblDay28 + ";" + lblDay29 + ";" + lblDay30 + ";" + lblDay31 + ";" + lblDay32 + ";" + lblDay33 + ";" + lblDay34 + ";" + lblDay35 + ";" + lblDay36 + ";"
    val lbDays2 = lblMinSalesBundle + ";" + lblMaxSalesBundle + ";" + lblDay1 + ";" + lblDay2 + ";" + lblDay3 + ";" + lblDay4 + ";" + lblDay5 + ";" +
      lblDay6 + ";" + lblDay7 + ";" + lblDay8 + ";" + lblDay9 + ";" + lblDay10 + ";" + lblDay11 + ";" + lblDay12 + ";" + lblDay13 + ";" 
    val lbDays3 =   lblDay14 + ";" + lblDay15 + ";" + lblDay16 + ";" + lblDay17 + ";" + lblDay18 + ";" + lblDay19 + ";" + lblDay20 + ";" +
      lblDay21 + ";" + lblDay22 + ";" + lblDay23 + ";" + lblDay24 + ";" + lblDay25 + ";" + lblDay26 + ";" 
    val lbDays4 = lblDay27 + ";" + lblDay28 + ";" + lblDay29 + ";" + lblDay30 + ";" + lblDay31 + ";" + lblDay32 + ";" + lblDay33 + ";" + lblDay34 + ";" + lblDay35 + ";" + lblDay36 + ";" +
      lblMinBuyingBundle + ";" + lblMaxBuyingBundle
    sb.append( firstPart + lbDays + lbDays1 + lbDays2 + lbDays3 + lbDays4)

    sb.append("\n")
    val quotes = """""""
    data1.foreach(ele => {
      liExport.append(quotes + (if (ele.sg != null) ele.sg else "") + quotes)
      liExport.append(quotes + ele.artNr + quotes)
      liExport.append(quotes + ele.varNr + quotes)
      liExport.append(quotes + ele.gebiNr + quotes)
      liExport.append(quotes + ele.subsys + quotes)
      liExport.append(quotes + (if (ele.artDesc != null) ele.artDesc else "") + quotes)
      liExport.append(quotes + (if (ele.sortText != null) ele.sortText else "") + quotes)
      liExport.append(quotes + (if (ele.sizeText != null) ele.sizeText else "") + quotes)
      liExport.append(quotes + (if (ele.cbb != null) ele.cbb else "") + quotes)
      liExport.append(quotes + ele.dc + quotes)
      liExport.append(quotes + (if (ele.merchandiseGroup != null) ele.merchandiseGroup else "") + quotes)
      liExport.append(quotes + (if (ele.assortment != null) ele.assortment else "") + quotes)
      
      liExport.append(quotes + numFormater.format(ele.salesBundleQuantity) + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty1 != 0f) numFormater.format(ele.salesBundleQty1) else "") + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty2 != 0f) numFormater.format(ele.salesBundleQty2) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty3 != 0f) numFormater.format(ele.salesBundleQty3) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty4 != 0f) numFormater.format(ele.salesBundleQty4) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty5 != 0f) numFormater.format(ele.salesBundleQty5) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty6 != 0f) numFormater.format(ele.salesBundleQty6) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty7 != 0f) numFormater.format(ele.salesBundleQty7) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty8 != 0f) numFormater.format(ele.salesBundleQty8) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty9 != 0f) numFormater.format(ele.salesBundleQty9) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty10 != 0f) numFormater.format(ele.salesBundleQty10) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty11 != 0f) numFormater.format(ele.salesBundleQty11) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty12 != 0f) numFormater.format(ele.salesBundleQty12) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty13 != 0f) numFormater.format(ele.salesBundleQty13) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty14 != 0f) numFormater.format(ele.salesBundleQty14) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty15 != 0f) numFormater.format(ele.salesBundleQty15) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty16 != 0f) numFormater.format(ele.salesBundleQty16) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty17 != 0f) numFormater.format(ele.salesBundleQty17) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty18 != 0f) numFormater.format(ele.salesBundleQty18) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty19 != 0f) numFormater.format(ele.salesBundleQty19) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty20 != 0f) numFormater.format(ele.salesBundleQty20) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty21 != 0f) numFormater.format(ele.salesBundleQty21) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty22 != 0f) numFormater.format(ele.salesBundleQty22) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty23 != 0f) numFormater.format(ele.salesBundleQty23) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty24 != 0f) numFormater.format(ele.salesBundleQty24) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty25 != 0f) numFormater.format(ele.salesBundleQty25) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty26 != 0f) numFormater.format(ele.salesBundleQty26) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty27 != 0f) numFormater.format(ele.salesBundleQty27) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty28 != 0f) numFormater.format(ele.salesBundleQty28) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty29 != 0f) numFormater.format(ele.salesBundleQty29) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty30 != 0f) numFormater.format(ele.salesBundleQty30) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty31 != 0f) numFormater.format(ele.salesBundleQty31) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty32 != 0f) numFormater.format(ele.salesBundleQty32) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty33 != 0f) numFormater.format(ele.salesBundleQty33) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty34 != 0f) numFormater.format(ele.salesBundleQty34) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty35 != 0f) numFormater.format(ele.salesBundleQty35) else "")  + quotes)
      liExport.append(quotes + (if (ele.salesBundleQty36 != 0f) numFormater.format(ele.salesBundleQty36) else "")  + quotes)
      liExport.append(quotes + (if (ele.minSalesBundle != 0f) numFormater.format(ele.minSalesBundle) else "")  + quotes)
      liExport.append(quotes + (if (ele.maxSalesBundle != 0f) numFormater.format(ele.maxSalesBundle) else "")  + quotes)
      
      liExport.append(quotes + (if (ele.buyingBundleQty1 != 0f) numFormater.format(ele.buyingBundleQty1) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty2 != 0f) numFormater.format(ele.buyingBundleQty2) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty3 != 0f) numFormater.format(ele.buyingBundleQty3) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty4 != 0f) numFormater.format(ele.buyingBundleQty4) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty5 != 0f) numFormater.format(ele.buyingBundleQty5) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty6 != 0f) numFormater.format(ele.buyingBundleQty6) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty7 != 0f) numFormater.format(ele.buyingBundleQty7) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty8 != 0f) numFormater.format(ele.buyingBundleQty8) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty9 != 0f) numFormater.format(ele.buyingBundleQty9) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty10 != 0f) numFormater.format(ele.buyingBundleQty10) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty11 != 0f) numFormater.format(ele.buyingBundleQty11) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty12 != 0f) numFormater.format(ele.buyingBundleQty12) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty13 != 0f) numFormater.format(ele.buyingBundleQty13) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty14 != 0f) numFormater.format(ele.buyingBundleQty14) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty15 != 0f) numFormater.format(ele.buyingBundleQty15) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty16 != 0f) numFormater.format(ele.buyingBundleQty16) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty17 != 0f) numFormater.format(ele.buyingBundleQty17) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty18 != 0f) numFormater.format(ele.buyingBundleQty18) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty19 != 0f) numFormater.format(ele.buyingBundleQty19) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty20 != 0f) numFormater.format(ele.buyingBundleQty20) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty21 != 0f) numFormater.format(ele.buyingBundleQty21) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty22 != 0f) numFormater.format(ele.buyingBundleQty22) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty23 != 0f) numFormater.format(ele.buyingBundleQty23) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty24 != 0f) numFormater.format(ele.buyingBundleQty24) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty25 != 0f) numFormater.format(ele.buyingBundleQty25) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty26 != 0f) numFormater.format(ele.buyingBundleQty26) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty27 != 0f) numFormater.format(ele.buyingBundleQty27) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty28 != 0f) numFormater.format(ele.buyingBundleQty28) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty29 != 0f) numFormater.format(ele.buyingBundleQty29) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty30 != 0f) numFormater.format(ele.buyingBundleQty30) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty31 != 0f) numFormater.format(ele.buyingBundleQty31) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty32 != 0f) numFormater.format(ele.buyingBundleQty32) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty33 != 0f) numFormater.format(ele.buyingBundleQty33) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty34 != 0f) numFormater.format(ele.buyingBundleQty34) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty35 != 0f) numFormater.format(ele.buyingBundleQty35) else "")  + quotes)
      liExport.append(quotes + (if (ele.buyingBundleQty36 != 0f) numFormater.format(ele.buyingBundleQty36) else "")  + quotes)
      liExport.append(quotes + (if (ele.minBuyingBundle != 0f) numFormater.format(ele.minBuyingBundle) else "")  + quotes)
      liExport.append(quotes + (if (ele.maxBuyingBundle != 0f) numFormater.format(ele.maxBuyingBundle) else "")  + quotes)

      sb.append(liExport.mkString(";"))
      sb.append("\n")
      liExport.clear()

    })
    sb
  } // End of createReportData

  mainwmc add (new MSLabel("lblsysdate", VarModel(sysDateFormat.format(new Date()))))

  /*Adding labels to the past 36 order days to display the Day */
  mainwmc add (new MSLabel("lblSalesBundleDay1", VarModel(lblDay1)))
  mainwmc add (new MSLabel("lblSalesBundleDay2", VarModel(lblDay2)))
  mainwmc add (new MSLabel("lblSalesBundleDay3", VarModel(lblDay3)))
  mainwmc add (new MSLabel("lblSalesBundleDay4", VarModel(lblDay4)))
  mainwmc add (new MSLabel("lblSalesBundleDay5", VarModel(lblDay5)))
  mainwmc add (new MSLabel("lblSalesBundleDay6", VarModel(lblDay6)))
  mainwmc add (new MSLabel("lblSalesBundleDay7", VarModel(lblDay7)))
  mainwmc add (new MSLabel("lblSalesBundleDay8", VarModel(lblDay8)))
  mainwmc add (new MSLabel("lblSalesBundleDay9", VarModel(lblDay9)))
  mainwmc add (new MSLabel("lblSalesBundleDay10", VarModel(lblDay10)))
  mainwmc add (new MSLabel("lblSalesBundleDay11", VarModel(lblDay11)))
  mainwmc add (new MSLabel("lblSalesBundleDay12", VarModel(lblDay12)))
  mainwmc add (new MSLabel("lblSalesBundleDay13", VarModel(lblDay13)))
  mainwmc add (new MSLabel("lblSalesBundleDay14", VarModel(lblDay14)))
  mainwmc add (new MSLabel("lblSalesBundleDay15", VarModel(lblDay15)))
  mainwmc add (new MSLabel("lblSalesBundleDay16", VarModel(lblDay16)))
  mainwmc add (new MSLabel("lblSalesBundleDay17", VarModel(lblDay17)))
  mainwmc add (new MSLabel("lblSalesBundleDay18", VarModel(lblDay18)))
  mainwmc add (new MSLabel("lblSalesBundleDay19", VarModel(lblDay19)))
  mainwmc add (new MSLabel("lblSalesBundleDay20", VarModel(lblDay20)))
  mainwmc add (new MSLabel("lblSalesBundleDay21", VarModel(lblDay21)))
  mainwmc add (new MSLabel("lblSalesBundleDay22", VarModel(lblDay22)))
  mainwmc add (new MSLabel("lblSalesBundleDay23", VarModel(lblDay23)))
  mainwmc add (new MSLabel("lblSalesBundleDay24", VarModel(lblDay24)))
  mainwmc add (new MSLabel("lblSalesBundleDay25", VarModel(lblDay25)))
  mainwmc add (new MSLabel("lblSalesBundleDay26", VarModel(lblDay26)))
  mainwmc add (new MSLabel("lblSalesBundleDay27", VarModel(lblDay27)))
  mainwmc add (new MSLabel("lblSalesBundleDay28", VarModel(lblDay28)))
  mainwmc add (new MSLabel("lblSalesBundleDay29", VarModel(lblDay29)))
  mainwmc add (new MSLabel("lblSalesBundleDay30", VarModel(lblDay30)))
  mainwmc add (new MSLabel("lblSalesBundleDay31", VarModel(lblDay31)))
  mainwmc add (new MSLabel("lblSalesBundleDay32", VarModel(lblDay32)))
  mainwmc add (new MSLabel("lblSalesBundleDay33", VarModel(lblDay33)))
  mainwmc add (new MSLabel("lblSalesBundleDay34", VarModel(lblDay34)))
  mainwmc add (new MSLabel("lblSalesBundleDay35", VarModel(lblDay35)))
  mainwmc add (new MSLabel("lblSalesBundleDay36", VarModel(lblDay36)))

  mainwmc add (new MSLabel("lblBuyingBundleDay1", VarModel(lblDay1)))
  mainwmc add (new MSLabel("lblBuyingBundleDay2", VarModel(lblDay2)))
  mainwmc add (new MSLabel("lblBuyingBundleDay3", VarModel(lblDay3)))
  mainwmc add (new MSLabel("lblBuyingBundleDay4", VarModel(lblDay4)))
  mainwmc add (new MSLabel("lblBuyingBundleDay5", VarModel(lblDay5)))
  mainwmc add (new MSLabel("lblBuyingBundleDay6", VarModel(lblDay6)))
  mainwmc add (new MSLabel("lblBuyingBundleDay7", VarModel(lblDay7)))
  mainwmc add (new MSLabel("lblBuyingBundleDay8", VarModel(lblDay8)))
  mainwmc add (new MSLabel("lblBuyingBundleDay9", VarModel(lblDay9)))
  mainwmc add (new MSLabel("lblBuyingBundleDay10", VarModel(lblDay10)))
  mainwmc add (new MSLabel("lblBuyingBundleDay11", VarModel(lblDay11)))
  mainwmc add (new MSLabel("lblBuyingBundleDay12", VarModel(lblDay12)))
  mainwmc add (new MSLabel("lblBuyingBundleDay13", VarModel(lblDay13)))
  mainwmc add (new MSLabel("lblBuyingBundleDay14", VarModel(lblDay14)))
  mainwmc add (new MSLabel("lblBuyingBundleDay15", VarModel(lblDay15)))
  mainwmc add (new MSLabel("lblBuyingBundleDay16", VarModel(lblDay16)))
  mainwmc add (new MSLabel("lblBuyingBundleDay17", VarModel(lblDay17)))
  mainwmc add (new MSLabel("lblBuyingBundleDay18", VarModel(lblDay18)))
  mainwmc add (new MSLabel("lblBuyingBundleDay19", VarModel(lblDay19)))
  mainwmc add (new MSLabel("lblBuyingBundleDay20", VarModel(lblDay20)))
  mainwmc add (new MSLabel("lblBuyingBundleDay21", VarModel(lblDay21)))
  mainwmc add (new MSLabel("lblBuyingBundleDay22", VarModel(lblDay22)))
  mainwmc add (new MSLabel("lblBuyingBundleDay23", VarModel(lblDay23)))
  mainwmc add (new MSLabel("lblBuyingBundleDay24", VarModel(lblDay24)))
  mainwmc add (new MSLabel("lblBuyingBundleDay25", VarModel(lblDay25)))
  mainwmc add (new MSLabel("lblBuyingBundleDay26", VarModel(lblDay26)))
  mainwmc add (new MSLabel("lblBuyingBundleDay27", VarModel(lblDay27)))
  mainwmc add (new MSLabel("lblBuyingBundleDay28", VarModel(lblDay28)))
  mainwmc add (new MSLabel("lblBuyingBundleDay29", VarModel(lblDay29)))
  mainwmc add (new MSLabel("lblBuyingBundleDay30", VarModel(lblDay30)))
  mainwmc add (new MSLabel("lblBuyingBundleDay31", VarModel(lblDay31)))
  mainwmc add (new MSLabel("lblBuyingBundleDay32", VarModel(lblDay32)))
  mainwmc add (new MSLabel("lblBuyingBundleDay33", VarModel(lblDay33)))
  mainwmc add (new MSLabel("lblBuyingBundleDay34", VarModel(lblDay34)))
  mainwmc add (new MSLabel("lblBuyingBundleDay35", VarModel(lblDay35)))
  mainwmc add (new MSLabel("lblBuyingBundleDay36", VarModel(lblDay36)))

  /**
   * Returns the Day label , if the day is passed
   */
  def display(intDay: Int) = intDay match {
    case (1) => getKeyVal("lStOSMon")
    case (2) => getKeyVal("lStOSTue")
    case (3) => getKeyVal("lStOSWed")
    case (4) => getKeyVal("lStOSThu")
    case (5) => getKeyVal("lStOSFri")
    case (6) => getKeyVal("lStOSSat")
    case (0) => getKeyVal("lStOSSun")
    case _ => " - "
  }

  /* Create table header List */
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();

  mainwmc add (createIndicatingAjaxLink("sgLink", linkMap, classOf[String]))
  mainwmc add (createIndicatingAjaxLink("artNrLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("varNrLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("gebiNrLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("subsysLink", linkMap, classOf[String]))
  mainwmc add (createIndicatingAjaxLink("artDescLink", linkMap, classOf[String]))
  mainwmc add (createIndicatingAjaxLink("sortTextLink", linkMap, classOf[String]))
  mainwmc add (createIndicatingAjaxLink("sizeTextLink", linkMap, classOf[String]))
  mainwmc add (createIndicatingAjaxLink("cbbLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("dcLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("merchandiseGroupLink", linkMap, classOf[String]))
  mainwmc add (createIndicatingAjaxLink("assortmentLink", linkMap, classOf[String]))
  mainwmc add (createIndicatingAjaxLink("salesBundleQuantityLink", linkMap, classOf[String]))

  /* To handle ajax links click operation*/
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Clear and append the existing parent list to temp list*/
        tempParentLiBuf.clear(); tempParentLiBuf.appendAll(parentList)
        parentList.clear

        var sortingAlg = this.getId() match {
          case ("sgLink") if ascendingSort => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.sg < a2.sg)
          case ("sgLink") => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.sg > a2.sg)
          
          case ("artNrLink") if ascendingSort => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.artNr < a2.artNr)
          case ("artNrLink") => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.artNr > a2.artNr)

          case ("varNrLink") if ascendingSort => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.varNr < a2.varNr)
          case ("varNrLink") => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.varNr > a2.varNr)

          case ("gebiNrLink") if ascendingSort => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.gebiNr < a2.gebiNr)
          case ("gebiNrLink") => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.gebiNr > a2.gebiNr)
          
          case ("subsysLink") if ascendingSort => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.gebiNr < a2.gebiNr)
          case ("subsysLink") => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.gebiNr > a2.gebiNr)
          
          case ("artDescLink") if ascendingSort => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.artDesc < a2.artDesc)
          case ("artDescLink") => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.artDesc > a2.artDesc)
          
          case ("sortTextLink") if ascendingSort => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.sortText < a2.sortText)
          case ("sortTextLink") => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.sortText > a2.sortText)
          
          case ("sizeTextLink") if ascendingSort => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.sizeText < a2.sizeText)
          case ("sizeTextLink") => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.sizeText > a2.sizeText)
          
          case ("cbbLink") if ascendingSort => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.cbb < a2.cbb)
          case ("cbbLink") => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.cbb > a2.cbb)

          case ("dcLink") if ascendingSort => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.dc < a2.dc)
          case ("dcLink") => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.dc > a2.dc)

          case ("merchandiseGroupLink") if ascendingSort => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.merchandiseGroup < a2.merchandiseGroup)
          case ("merchandiseGroupLink") => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.merchandiseGroup > a2.merchandiseGroup)
          
          case ("assortmentLink") if ascendingSort => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.assortment < a2.assortment)
          case ("assortmentLink") => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.assortment > a2.assortment)
          
          case ("salesBundleQuantityLink") if ascendingSort => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.salesBundleQuantity < a2.salesBundleQuantity)
          case ("salesBundleQuantityLink") => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => (a1.salesBundleQuantity > a2.salesBundleQuantity)
          
          case _ => (a1: StkOrdReportDisplayEntity, a2: StkOrdReportDisplayEntity) => true
        } //end of match

        ascendingSort = !ascendingSort
        parentList.appendAll(tempParentLiBuf.sortWith(sortingAlg))
        target.add(mainwmc)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /* Get the result data to be displayed from the Session set in the StockOrderScreen.scala */
  val lbReport = this.getSession().getAttribute("lbReport").asInstanceOf[ListBuffer[StkOrdReportDisplayEntity]]

  /* Model list of parent table (parent) */
  var parentList: ListBuffer[StkOrdReportDisplayEntity] = new ListBuffer()
  var tempParentLiBuf = new ListBuffer[StkOrdReportDisplayEntity]

  parentList.clear()
  parentList.appendAll(lbReport)

  /**
   * Repeater to represent the data records
   */
  var stldv = new ListDataProvider[StkOrdReportDisplayEntity](parentList)
  var addReport = createDataView(stldv)

  def createDataView(ldv: ListDataProvider[StkOrdReportDisplayEntity]): DataView[StkOrdReportDisplayEntity] = {
    var storeReportDataView = new DataView[StkOrdReportDisplayEntity]("reportRV", stldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[StkOrdReportDisplayEntity]) {

        val reportEntity = item.getModelObject()
        /* Wicket binding and column binding value object */

        item add (new MSLabel("sg", VarModel(reportEntity.sg)))
        item add (new MSLabel("artNr", VarModel(reportEntity.artNr.toString())))
        item add (new MSLabel("varNr", VarModel(reportEntity.varNr.toString())))
        item add (new MSLabel("gebiNr", VarModel(reportEntity.gebiNr.toString())))
        item add (new MSLabel("subsys", VarModel(reportEntity.subsys)))
        item add (new MSLabel("artDesc", VarModel(reportEntity.artDesc)))
        item add (new MSLabel("sortText", VarModel(reportEntity.sortText)))
        item add (new MSLabel("sizeText", VarModel(reportEntity.sizeText)))
        item add (new MSLabel("cbb", VarModel(reportEntity.cbb)))
        item add (new MSLabel("dc", VarModel(reportEntity.dc.toString())))
        item add (new MSLabel("merchandiseGroup", VarModel(reportEntity.merchandiseGroup)))
        item add (new MSLabel("assortment", VarModel(reportEntity.assortment)))
        
        item add (createLabel("salesBundleQuantity", reportEntity.salesBundleQuantity))
        item add (createLabel("salesBundleOrdQty1", reportEntity.salesBundleQty1))
        item add (createLabel("salesBundleOrdQty2", reportEntity.salesBundleQty2))
        item add (createLabel("salesBundleOrdQty3", reportEntity.salesBundleQty3))
        item add (createLabel("salesBundleOrdQty4", reportEntity.salesBundleQty4))

        item add (createLabel("salesBundleOrdQty5", reportEntity.salesBundleQty5))
        item add (createLabel("salesBundleOrdQty6", reportEntity.salesBundleQty6))
        item add (createLabel("salesBundleOrdQty7", reportEntity.salesBundleQty7))
        item add (createLabel("salesBundleOrdQty8", reportEntity.salesBundleQty8))
        item add (createLabel("salesBundleOrdQty9", reportEntity.salesBundleQty9))

        item add (createLabel("salesBundleOrdQty10", reportEntity.salesBundleQty10))
        item add (createLabel("salesBundleOrdQty11", reportEntity.salesBundleQty11))
        item add (createLabel("salesBundleOrdQty12", reportEntity.salesBundleQty12))
        item add (createLabel("salesBundleOrdQty13", reportEntity.salesBundleQty13))
        item add (createLabel("salesBundleOrdQty14", reportEntity.salesBundleQty14))
        item add (createLabel("salesBundleOrdQty15", reportEntity.salesBundleQty15))
        item add (createLabel("salesBundleOrdQty16", reportEntity.salesBundleQty16))
        item add (createLabel("salesBundleOrdQty17", reportEntity.salesBundleQty17))
        item add (createLabel("salesBundleOrdQty18", reportEntity.salesBundleQty18))
        item add (createLabel("salesBundleOrdQty19", reportEntity.salesBundleQty19))
        item add (createLabel("salesBundleOrdQty20", reportEntity.salesBundleQty20))
        item add (createLabel("salesBundleOrdQty21", reportEntity.salesBundleQty21))
        item add (createLabel("salesBundleOrdQty22", reportEntity.salesBundleQty22))
        item add (createLabel("salesBundleOrdQty23", reportEntity.salesBundleQty23))
        item add (createLabel("salesBundleOrdQty24", reportEntity.salesBundleQty24))
        item add (createLabel("salesBundleOrdQty25", reportEntity.salesBundleQty25))
        item add (createLabel("salesBundleOrdQty26", reportEntity.salesBundleQty26))
        item add (createLabel("salesBundleOrdQty27", reportEntity.salesBundleQty27))
        item add (createLabel("salesBundleOrdQty28", reportEntity.salesBundleQty28))
        item add (createLabel("salesBundleOrdQty29", reportEntity.salesBundleQty29))
        item add (createLabel("salesBundleOrdQty30", reportEntity.salesBundleQty30))
        item add (createLabel("salesBundleOrdQty31", reportEntity.salesBundleQty31))
        item add (createLabel("salesBundleOrdQty32", reportEntity.salesBundleQty32))
        item add (createLabel("salesBundleOrdQty33", reportEntity.salesBundleQty33))
        item add (createLabel("salesBundleOrdQty34", reportEntity.salesBundleQty34))
        item add (createLabel("salesBundleOrdQty35", reportEntity.salesBundleQty35))
        item add (createLabel("salesBundleOrdQty36", reportEntity.salesBundleQty36))
        item add (createLabel("minSalesBundle", reportEntity.minSalesBundle))
        item add (createLabel("maxSalesBundle", reportEntity.maxSalesBundle))
        
        item add (createLabel("buyingBundleOrdQty1", reportEntity.buyingBundleQty1))
        item add (createLabel("buyingBundleOrdQty2", reportEntity.buyingBundleQty2))
        item add (createLabel("buyingBundleOrdQty3", reportEntity.buyingBundleQty3))
        item add (createLabel("buyingBundleOrdQty4", reportEntity.buyingBundleQty4))

        item add (createLabel("buyingBundleOrdQty5", reportEntity.buyingBundleQty5))
        item add (createLabel("buyingBundleOrdQty6", reportEntity.buyingBundleQty6))
        item add (createLabel("buyingBundleOrdQty7", reportEntity.buyingBundleQty7))
        item add (createLabel("buyingBundleOrdQty8", reportEntity.buyingBundleQty8))
        item add (createLabel("buyingBundleOrdQty9", reportEntity.buyingBundleQty9))

        item add (createLabel("buyingBundleOrdQty10", reportEntity.buyingBundleQty10))
        item add (createLabel("buyingBundleOrdQty11", reportEntity.buyingBundleQty11))
        item add (createLabel("buyingBundleOrdQty12", reportEntity.buyingBundleQty12))
        item add (createLabel("buyingBundleOrdQty13", reportEntity.buyingBundleQty13))
        item add (createLabel("buyingBundleOrdQty14", reportEntity.buyingBundleQty14))
        item add (createLabel("buyingBundleOrdQty15", reportEntity.buyingBundleQty15))
        item add (createLabel("buyingBundleOrdQty16", reportEntity.buyingBundleQty16))
        item add (createLabel("buyingBundleOrdQty17", reportEntity.buyingBundleQty17))
        item add (createLabel("buyingBundleOrdQty18", reportEntity.buyingBundleQty18))
        item add (createLabel("buyingBundleOrdQty19", reportEntity.buyingBundleQty19))
        item add (createLabel("buyingBundleOrdQty20", reportEntity.buyingBundleQty20))
        item add (createLabel("buyingBundleOrdQty21", reportEntity.buyingBundleQty21))
        item add (createLabel("buyingBundleOrdQty22", reportEntity.buyingBundleQty22))
        item add (createLabel("buyingBundleOrdQty23", reportEntity.buyingBundleQty23))
        item add (createLabel("buyingBundleOrdQty24", reportEntity.buyingBundleQty24))
        item add (createLabel("buyingBundleOrdQty25", reportEntity.buyingBundleQty25))
        item add (createLabel("buyingBundleOrdQty26", reportEntity.buyingBundleQty26))
        item add (createLabel("buyingBundleOrdQty27", reportEntity.buyingBundleQty27))
        item add (createLabel("buyingBundleOrdQty28", reportEntity.buyingBundleQty28))
        item add (createLabel("buyingBundleOrdQty29", reportEntity.buyingBundleQty29))
        item add (createLabel("buyingBundleOrdQty30", reportEntity.buyingBundleQty30))
        item add (createLabel("buyingBundleOrdQty31", reportEntity.buyingBundleQty31))
        item add (createLabel("buyingBundleOrdQty32", reportEntity.buyingBundleQty32))
        item add (createLabel("buyingBundleOrdQty33", reportEntity.buyingBundleQty33))
        item add (createLabel("buyingBundleOrdQty34", reportEntity.buyingBundleQty34))
        item add (createLabel("buyingBundleOrdQty35", reportEntity.buyingBundleQty35))
        item add (createLabel("buyingBundleOrdQty36", reportEntity.buyingBundleQty36))
        item add (createLabel("minBuyingBundle", reportEntity.minBuyingBundle))
        item add (createLabel("maxBuyingBundle", reportEntity.maxBuyingBundle))
        
      } //end of populateItem
      
      def createLabel(id: String, getter: => Float): Label = {
          if(getter != 0f) {
            new MSFloatLabel(id, VarModel(getter), 2)
          } else {
            new MSLabel(id, VarModel(""))
          }
        }
      
    } //end of DataView

    storeReportDataView
  } //end of creating a DataView. 
  mainwmc add (addReport)
}