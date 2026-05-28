package net.metrosystems.ufm.common.reportbox.comp

import java.io.{File,FileInputStream,OutputStream}
import java.lang.Override
import java.net.URLEncoder
import scala.annotation.serializable
import scala.collection.JavaConversions.{ bufferAsJavaList, seqAsJavaList }
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.{AjaxEventBehavior,AjaxRequestTarget}
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import org.apache.wicket.request.{ IRequestCycle, IRequestHandler }
import javax.servlet.http.HttpServletResponse
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.reports.entity.ReportDescription
import org.apache.wicket.markup.html.link.Link
import net.metrosystems.base.web.component.util.{MSCompSettings,MSCompVisibility}
import net.metrosystems.base.web.component.link.{MSLink,MSAjaxLink}
import net.metrosystems.base.web.component.wmc.ReportWMC
import net.metrosystems.ufm.common.reportbox.ReportBoxScreen
import net.metrosystems.ufm.common.reports.entity.ReportDescription

class ReportBoxPanel(id: String, var rds: List[ReportDescription], parent: ReportBoxScreen) extends Panel(id) { //, var ms:ReportBoxScreen

  var selectedRow: ReportDescription = null
  /**main list*/
  var masterList = ListBuffer[ReportDescription]()

  /**Prepare the report data from report list*/
  def prepareReportData() = {
    masterList.clear
    if (!rds.isEmpty) masterList.++=(rds)
  }

  /**
   * Create Form component and all other components
   * to the form
   */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)

  /**WebContainer to hold the form Componets of ReportBoxPanel*/
  val mainWmc = new WebMarkupContainer("repBoxWmc")
  mainWmc.setOutputMarkupId(true)
  mainWmc.setOutputMarkupPlaceholderTag(true)
  form.add(mainWmc)

  /**Initialize the report data*/
  prepareReportData()

  /**Initialize the data*/
  doInitialize

  var ldv = new ListDataProvider[ReportDescription](masterList)

  var rptStatusListDV = new DataView[ReportDescription]("rptStatusList", ldv) {
    val serialVersionUID = 1L

    @Override
    def populateItem(item: Item[ReportDescription]) {
       /**
       * This WebMarkupContainer will hold a master record and all of the detail records
       * this is necessary if one needs to do something which shall effect a master record
       * and all its detail records e.g. even/odd colorscheme
       */
      
      val wmc = new ReportWMC("wmc", item)
      wmc.setOutputMarkupId(true)
      item add wmc

      val repEnty = item.getModelObject()

      /**
       * Creating columns for the master record in the article table.
       * dummy columns are necessary, as some columns will have no values in the master record,
       * but it is needed to be able to hide and show the columns.
       */
      
       var repLnk = new Link("repLinkName") {
        override def onClick() {
           selectedRow = item.getModelObject()
          doDownRptFunc
        }
        override def onConfigure() {
          super.onConfigure()
          this.setVisible(repEnty.isLnk)
        }
      }
      repLnk.add(MSLabel("repName", VarModel(repEnty.reportName)))
      repLnk.add(new AjaxEventBehavior("onmouseout") {
        def onEvent(target: AjaxRequestTarget) {
          parent.doRefreshFunc(target)
        }
      })
      repLnk.setOutputMarkupId(true)
      repLnk.setOutputMarkupPlaceholderTag(true)
      wmc.add(repLnk)

      wmc.add(MSLabel("repName", VarModel(repEnty.reportName))(MSCompSettings(() => !repEnty.isLnk, () => !repEnty.isLnk)))
      wmc.add(MSLabel("status", VarModel(repEnty.status)))
      wmc.add(MSLabel("format", VarModel(repEnty.mimeType)))
      wmc.add(MSLabel("execTime", VarModel(repEnty.getExecutionTimeSec)))

      item add wmc
    } //end of populateItem
  } //end of art list DataView object
  rptStatusListDV
  mainWmc.add(rptStatusListDV)
 
  /**Download the selected report */
  def doDownRptFunc = {
    log.debug("Generate Report triggered")
    if (selectedRow.isGenerated()) doDownloadReport(selectedRow)
  }

  /**  Downloads The Report in to Documents*/
  def doDownloadReport(rd: ReportDescription): Unit = {
    getRequestCycle().scheduleRequestHandlerAfterCurrent(new IRequestHandler() {
      override def detach(requestCycle: IRequestCycle) {}
      var res: OutputStream = null
      var fis: FileInputStream = null
      var f: File = null
      override def respond(requestCycle: IRequestCycle) {
        try {
          val httpResponse = requestCycle.getResponse().getContainerResponse().asInstanceOf[HttpServletResponse]
          httpResponse.setContentType(findMimeType(rd.mimeType))
          httpResponse.setCharacterEncoding("UTF-8")
          val fn = rd.downloadName.replaceAll("\\s+", "_")
          log.info("Report Name with filename :" + fn)
          httpResponse.setHeader("Content-disposition", "attachment; filename*='UTF-8'" + URLEncoder.encode(fn, "UTF-8"))
          res = httpResponse.getOutputStream()
          fis = new FileInputStream(rd.fileName)
          val bytes: Array[Byte] = new Array[Byte](fis.available())
          fis.read(bytes)
          res.write(bytes)
          res.flush()
          rd.status_=(RootAppConstants.STATUS_DOWNLOADED)
          f = new File(rd.fileName)
          f.delete()
        } catch {
          case e: IllegalStateException => log.error("Error in Report" ,e)
          case ex: Exception => log.error("Error in Report" , ex)
          case _: Throwable => log.error("")
        } finally {
          res.close()
          fis.close()
          f.exists()
        }
      }
    })
  }

  /**  It is mime type checks  and returns file(Excel/Pdf)*/
 
  def findMimeType(mimeType: String): String = {
    val mimeTypeString = mimeType.equals("EXCEL") match {
      case true => "application/vnd.ms-excel"
      case false => "application/pdf"
    }
    mimeTypeString
  }

  /**Initialize the selected record*/
  def doInitialize = {
    (masterList.size > 0) match {
      case true => selectedRow = rds.head
      case _ => /* Nothing to do */
    }
  } //end of doInitialize
}