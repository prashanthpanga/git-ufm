package net.metrosystems.ufm.orderimport.comp

import java.io.{ BufferedOutputStream, FileOutputStream, IOException, ObjectOutput, ObjectOutputStream, OutputStream }
import java.lang.Override
import java.util.Date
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
import net.metrosystems.base.web.component.label.{ MSCurrencyLabel, MSLabel }
import net.metrosystems.base.web.component.link.MSIndicatingAjaxSortLink
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.stockorder.entity.StkOrdReportDisplayEntity
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.link.Link
import net.metrosystems.ufm.orderimport.entity.OIEntity
import net.metrosystems.ufm.orderimport.entity.OIEntity
import net.metrosystems.base.util.reporting.XMLReport
import net.metrosystems.ufm.orderschema.entity.OSGroupEntity
import net.metrosystems.base.util.reporting.Row
import net.metrosystems.base.util.reporting.Cell
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink


class OIReportPanel(val reportPageParam: PageParameters = new PageParameters()) extends RootWebpage(reportPageParam) {

  /* Page Caption and Title Set */
  def pageCaption: String = getKeyVal("OIReportCaption")
  override def title = getKeyVal("OIReportCaption")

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

  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat

  /**
   * method to write to a file. not used currently
   */
  def writeArticleInfoToFile(): Unit = {
    try {
      val file: OutputStream = new FileOutputStream("C:\\APPS\\oracle\\www\\security\\StoreOrder.csv") //C:\APPS\oracle\www\security
      val buffer: OutputStream = new BufferedOutputStream(file)
      val output: ObjectOutput = new ObjectOutputStream(buffer)

      val data1 = oiReport.toList

      try {
        output.writeObject()
      } finally {
        output.close()
      }
    } catch {
      case io: IOException => log.error("Cannot perform wirte operation." , io)
      case _: Throwable => log.debug("Cannot perform wirte operation.")
    }

  } //end of writeArticleInfoToFile

  /**
   * Export link , which onclick , exports the report to a csv file
   */

  var exportCSV = new Link("ExportCSV") {

    override def onClick() {

      var s = ""

      /* Fetches the current list to display */
      val data1 = oiReport.toList
      /*
	   * See the package base.util.reporting for the classes used for xml reporting
	   */
      // generating the base header
      val report = new XMLReport
      // Init OS Text
      //generating a Row
      val puarRow = new Row
      // Example of cells, containg values and getting applied a style id.
      puarRow.addCell(new Cell(getI18n("puar"), styleID = Some("s23")))
      puarRow.addCell(new Cell(data1.head.puar.toString(), styleID = Some("s23")))
      puarRow.addCell(new Cell(getI18n("oiOrderDay"), styleID = Some("s23")))
      puarRow.addCell(new Cell(RootApp.dateFormat.format(data1.head.loadedDate).toString(), styleID = Some("s23")))
      puarRow.addCell(new Cell("", styleID = Some("m155534224")))
      report.addRows(puarRow)

      val execIdRow = new Row
      execIdRow.addCell(new Cell(getI18n("execLnk"), styleID = Some("s21")))
      execIdRow.addCell(new Cell(data1.head.execId.toString(), styleID = Some("s21")))
      execIdRow.addCell(new Cell(getI18n("fileNameLnk"), styleID = Some("s21")))
      execIdRow.addCell(new Cell(data1.head.fileName.toString(), mergeAcross = Some(1), styleID = Some("m155534204")))
      report.addRows(execIdRow)
      report.addRows(new Row)

      // os Definitions
      val tempList = new ListBuffer[Row]
      // since the report takes both a single row or a list of rows you can also first create some rows and than 
      // add them to the report.
      // There is no need to directly add a new row
      val tableHead = new Row
      tableHead.addCell(new Cell(getI18n("lStOIReportProcessType"), styleID = Some("s49")))
      tableHead.addCell(new Cell(getI18n("lStOIReportArtNr"), styleID = Some("s49")))
      tableHead.addCell(new Cell(getI18n("lStOIReportVarNr"), styleID = Some("s49")))
      tableHead.addCell(new Cell(getI18n("lStOIReportGebiNr"), styleID = Some("s49")))
      tableHead.addCell(new Cell(getI18n("lStOIReportArtDesc"), styleID = Some("s49")))
      tableHead.addCell(new Cell(getI18n("lStOIReportStore"), styleID = Some("s49")))
      tableHead.addCell(new Cell(getI18n("lStOIReportDelDay"), styleID = Some("s49")))
      tableHead.addCell(new Cell(getI18n("lStOIReportSuplrNr"), styleID = Some("s49")))
      tableHead.addCell(new Cell(getI18n("lStOIReportDCNr"), styleID = Some("s49")))
      tableHead.addCell(new Cell(getI18n("lStOIReportErrorCode"), styleID = Some("s49")))
      tableHead.addCell(new Cell(getI18n("lStOIReportErrorDesc"), styleID = Some("s49")))
      tableHead.addCell(new Cell("", styleID = Some("s38")))
      report.addRows(tableHead)

      data1.foreach(ele => {
        var t = ""
        // an example of how to create a table with the different cell types and styles 
        // it's a use of match case to determine which cells should be generated
        def getCell(deliver: Boolean, exception: Option[String], sndRow: Boolean): Cell = {
          if (deliver) {
            exception match {
              case Some(x) =>
                (sndRow) match {
                  case (true) => new Cell(x, styleID = Some("s53"))
                  case (false) => new Cell(x, styleID = Some("s54"))
                }
              case None =>
                (sndRow) match {
                  case (true) => new Cell("x", styleID = Some("s62"))
                  case (false) => new Cell("x", styleID = Some("s55"))
                }
            }
          } else {
            (sndRow) match {
              case (true) => new Cell("", styleID = Some("s59"))
              case (false) => new Cell("", styleID = Some("s56"))
            }
          }
        }

        var rowcounter = 0
        val suppNo= (ele.suppNo != None && ele.suppNo.get !=0) match {
              case (true) => ele.suppNo.get.toString()
              case (false) => ""
            }

         val dcNo= (ele.dcNr > 0 ) match {
              case (true) => ele.dcNr.toString()
              case (false) => ""
            }

        ele.liErrorCode.foreach(error => {
          val store1 = new Row()
          val store2 = new Row()
          var errorCode = "" 
          errorCode += error
          if (rowcounter==0) {
            store1.addCell(getCell(true, Option(getProcessTypeAsString(ele.processType)), false))
            store1.addCell(getCell(true, Option(ele.art.toString), false))
            store1.addCell(getCell(true, Option(ele.variant.toString), false))
            store1.addCell(getCell(true, Option(ele.gebi.toString), false))
            store1.addCell(getCell(true, Option(ele.artDesc.toString), false))
            store1.addCell(getCell(true, Option(ele.sid.toString), false))
            store1.addCell(getCell(true, Option(RootApp.dateFormat.format(ele.delDay).toString), false))
            store1.addCell(getCell(true, Option(suppNo), false))
            store1.addCell(getCell(true, Option(dcNo), false))
            store1.addCell(getCell(true, Option(errorCode), false))
            store1.addCell(getCell(true, Option(getI18n((ele.errorDescMap.get(errorCode)).get)), false))
            store1.addCell(new Cell("", styleID = Some("s38"))) 
            tempList.append(store1)
          } else if (ele.liErrorCode.length > 1 && rowcounter > 0) { 
            store2.addCell(getCell(true, Option(getProcessTypeAsString(ele.processType)), false))
            store2.addCell(getCell(true, Option(ele.art.toString), false))
            store2.addCell(getCell(true, Option(ele.variant.toString), false))
            store2.addCell(getCell(true, Option(ele.gebi.toString), false))
            store2.addCell(getCell(true, Option(ele.artDesc.toString), false))
            store2.addCell(getCell(true, Option(ele.sid.toString), false))
            store2.addCell(getCell(true, Option(RootApp.dateFormat.format(ele.delDay).toString), false))
            store2.addCell(getCell(true, Option(suppNo), false))
            store2.addCell(getCell(true, Option(dcNo), false))
            store2.addCell(getCell(true, Option(errorCode.trim()), false))
            store2.addCell(getCell(true, Option(getI18n((ele.errorDescMap.get(errorCode)).get)), false))
            store2.addCell(new Cell("", styleID = Some("s38"))) 
            tempList.append(store2)
            //if (ele.liErrorCode.length > 1) tempList.append(store2)
          }
          
          rowcounter = rowcounter + 1
        })
      })

      report.addRows(tempList.toList)
      tempList.clear()
      val placeholder = new Row
      for (i <- 1 to 11) {
        placeholder.addCell(new Cell("", styleID = Some("s33")))
      }
      report.addRows(placeholder)
      report.addRows(new Row)

      // the output of the xml file is similar to a .csv report
      // Only difference: No Byte order mark need to be put in front since xml itself contains the UTF-8 Info.
      getRequestCycle().scheduleRequestHandlerAfterCurrent(new IRequestHandler() {

        override def detach(requestCycle: IRequestCycle) {}

        override def respond(requestCycle: IRequestCycle) {
          try {
            val httpResponse = requestCycle.getResponse().getContainerResponse().asInstanceOf[HttpServletResponse]
            httpResponse.setContentType("text/csv")
            val filename = "PUAR_" + data1.head.puar.toString() + "_StoreOrderHistory" + ".xml"
            httpResponse.setHeader("Content-disposition", "attachment; filename=" + filename)
            val res = httpResponse.getOutputStream()
            res.write(report.xml.getBytes("UTF-8"))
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

  mainwmc add (new MSLabel("lblsysdate", VarModel(dateFormat.format(returnDate(0)))))
  
  
  
  
  
   /* Create table header List */
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
 
  mainwmc add (createIndicatingAjaxLink("ProcessTypeLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("ArtNrLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("VarNrLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("GebiNrLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("ArtDescLink", linkMap, classOf[String]))
  mainwmc add (createIndicatingAjaxLink("StrLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("DelDayLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("SuplrNrLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("DCNrLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("ErrorCodeLink", linkMap, classOf[Int]))
  mainwmc add (createIndicatingAjaxLink("ErrorDescLink", linkMap, classOf[String]))
  
  
  /* To handle ajax links click operation*/
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        
        /* Clear and append the existing parent list to temp list*/
        tempParentLiBuf.clear(); tempParentLiBuf.appendAll(tmpOILst)
        tmpOILst.clear
        
        var sortingAlg = this.getId() match {
          case ("ProcessTypeLink") if ascendingSort => (a1: OIEntity, a2: OIEntity) => if (a1.processType < a2.processType) true else false
          case ("ProcessTypeLink") => (a1: OIEntity, a2: OIEntity) => if (a1.processType > a2.processType) true else false
          
          case ("ArtNrLink") if ascendingSort => (a1: OIEntity, a2: OIEntity) => if (a1.art < a2.art) true else false
          case ("ArtNrLink") => (a1: OIEntity, a2: OIEntity) => if (a1.art > a2.art) true else false
          
          case ("VarNrLink") if ascendingSort => (a1: OIEntity, a2: OIEntity) => if (a1.variant < a2.variant) true else false
          case ("VarNrLink") => (a1: OIEntity, a2: OIEntity) => if (a1.variant > a2.variant) true else false
          
          case ("GebiNrLink") if ascendingSort => (a1: OIEntity, a2: OIEntity) => if (a1.gebi < a2.gebi) true else false
          case ("GebiNrLink") => (a1: OIEntity, a2: OIEntity) => if (a1.gebi > a2.gebi) true else false
          
          case ("ArtDescLink") if ascendingSort => (a1: OIEntity, a2: OIEntity) => if (a1.artDesc < a2.artDesc) true else false
          case ("ArtDescLink") => (a1: OIEntity, a2: OIEntity) => if (a1.artDesc > a2.artDesc) true else false
          
          case ("StrLink") if ascendingSort => (a1: OIEntity, a2: OIEntity) => if (a1.sid < a2.sid) true else false
          case ("StrLink") => (a1: OIEntity, a2: OIEntity) => if (a1.sid > a2.sid) true else false 
          
          case ("DelDayLink") if ascendingSort => (a1: OIEntity, a2: OIEntity) => a1.delDay.after(a2.delDay)
          case ("DelDayLink") => (a1: OIEntity, a2: OIEntity) => a2.delDay.after(a1.delDay)
          
          case ("SuplrNrLink") if ascendingSort => (a1: OIEntity, a2: OIEntity) => if (a1.suppNo.get < a2.suppNo.get) true else false
          case ("SuplrNrLink") => (a1: OIEntity, a2: OIEntity) => if (a1.suppNo.get > a2.suppNo.get) true else false
          
          case ("DCNrLink") if ascendingSort => (a1: OIEntity, a2: OIEntity) => if (a1.dcNr < a2.dcNr) true else false
          case ("DCNrLink") => (a1: OIEntity, a2: OIEntity) => if (a1.dcNr > a2.dcNr) true else false
          
          case ("ErrorCodeLink") if ascendingSort => (a1: OIEntity, a2: OIEntity) => if (a1.uniqueErrCode < a2.uniqueErrCode) true else false
          case ("ErrorCodeLink") => (a1: OIEntity, a2: OIEntity) => if (a1.uniqueErrCode > a2.uniqueErrCode) true else false
          
          case ("ErrorDescLink") if ascendingSort => (a1: OIEntity, a2: OIEntity) => if (a1.uniqueErrorDesc < a2.uniqueErrorDesc) true else false
          case ("ErrorDescLink") => (a1: OIEntity, a2: OIEntity) => if (a1.uniqueErrorDesc > a2.uniqueErrorDesc) true else false
          
          case _ => (a1: OIEntity, a2: OIEntity) => true
        } //end of match

        ascendingSort = !ascendingSort
        tmpOILst.appendAll(tempParentLiBuf.sortWith(sortingAlg))
        target.add(mainwmc)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /* Get the result data to be displayed from the Session set in the StockOrderScreen.scala */
  val oiReport = this.getSession().getAttribute("oiReport").asInstanceOf[ListBuffer[OIEntity]]

  /* Model list of parent table (parent) */
  var parentList: ListBuffer[OIEntity] = new ListBuffer()
  var tempParentLiBuf = new ListBuffer[OIEntity]

  parentList.clear()
  parentList.appendAll(oiReport)

  /**
   * Repeater to represent the data records
   */
  val tmpOILst = ListBuffer[OIEntity]()
  parentList.foreach(oiEnty => {
    oiEnty.liErrorCode.foreach(errCode => {
      val tmpOIEnty = OIEntity(oiEnty.puar, oiEnty.fileName, oiEnty.loadedDate, oiEnty.art, oiEnty.variant, oiEnty.gebi, oiEnty.sid,
        oiEnty.ordQty, oiEnty.suppNo, oiEnty.delDay,oiEnty.remarks, oiEnty.status, oiEnty.execId, oiEnty.createdBy, oiEnty.hier_lfd, oiEnty.liErrorCode)
       tmpOIEnty.artDesc_=(oiEnty.artDesc)
       tmpOIEnty.processType_=(oiEnty.processType)
       tmpOIEnty.dcNr_=(oiEnty.dcNr)
      tmpOIEnty.uniqueErrCode_=(errCode)
      tmpOIEnty.uniqueErrorDesc_=(oiEnty.errorDescMap.get(errCode).get)
      tmpOILst.+=(tmpOIEnty)
    })
  })
  
  

  var stldv = new ListDataProvider[OIEntity](tmpOILst)
  var addReport = createDataView(stldv)

  def createDataView(ldv: ListDataProvider[OIEntity]): DataView[OIEntity] = {
    var storeReportDataView = new DataView[OIEntity]("reportRV", stldv) {
      val serialVersionUID = 1L
 
      @Override
      def populateItem(item: Item[OIEntity]) {

        val reportEntity = item.getModelObject()
        /* Wicket binding and column binding value object */
        val suppNo= (reportEntity.suppNo != None && reportEntity.suppNo.get !=0) match {
              case (true) => reportEntity.suppNo.get
              case (false) => ""
            }
        val dcNo= (reportEntity.dcNr > 0) match {
              case (true) => reportEntity.dcNr
              case (false) => ""
            }

        item add (new MSLabel("processType", VarModel(getProcessTypeAsString(reportEntity.processType))))
        item add (new MSLabel("artNr", VarModel(reportEntity.art.toString())))
        item add (new MSLabel("varNr", VarModel(reportEntity.variant.toString())))
        item add (new MSLabel("gebiNr", VarModel(reportEntity.gebi.toString())))
        item add (new MSLabel("artDesc", VarModel(reportEntity.artDesc)))
        item add (new MSLabel("strHierLfd", VarModel(reportEntity.sid.toString())))
        item add (new MSLabel("delDay", VarModel(RootApp.dateFormat.format(reportEntity.delDay).toString())))
        item add (new MSLabel("suplrNr", VarModel(suppNo)))
        item add (new MSLabel("dcNr", VarModel(dcNo)))
        item add (new MSLabel("errorCode", VarModel(reportEntity.uniqueErrCode)))
        item add (new MSLabel("errorDesc", VarModel(getI18n(reportEntity.uniqueErrorDesc))))

      } //end of populateItem
    } //end of DataView

    storeReportDataView
  } //end of creating a DataView. 
  mainwmc add (addReport)
  
  mainwmc add (new MSLabel("lblExecId", VarModel(parentList.head.execId)))

  def getProcessTypeAsString(processType: Int) = {
    processType match {
      case 0 => "Distribution"
      case 1 => "Stock"
      case 2 =>  "OMStockDistributionCurrent"
	    case 3 =>  "OMStockDistributionFuture"
      case 4=>"OMBBXD_RUSHDistribution"
      case 5=>"DSD"
      case 6 =>"Distribution with no Stock" 
      case 70 =>"StocOrder Corr"
      case 71 =>"MOQ Upload"
      case 81 =>"Stock with Remarks"
      case 90 =>"Price Upload"
      case 77 =>"Family Upload"
      case _ => "Unknown"
    }

  }
  
}