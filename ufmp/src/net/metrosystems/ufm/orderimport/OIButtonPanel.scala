package net.metrosystems.ufm.orderimport

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.panel.MSButtonPanel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.Component
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.dsd.entity.DSDOrdOperations
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel
import org.apache.wicket.request.IRequestHandler
import org.apache.wicket.markup.html.link.Link
import org.apache.wicket.request.IRequestCycle
import javax.servlet.http.HttpServletResponse
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.util.DateUtil
import java.util.Date
import net.metrosystems.base.web.RootApp
import java.text.DecimalFormat
import java.text.DecimalFormatSymbols
import net.metrosystems.base.web.RootAppConstants

class OIButtonPanel(id: String, ms: OIScreen) extends MSButtonPanel(id) {

  /** Button form */
  val btnPanelForm = new Form("OIButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  /** Container to hold the button components of OI Import */ 
  val wmc = new WebMarkupContainer("btnwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isBtnPanelVisiable)
    }
  } //end of btnwmc  
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)

  var enableSelectFile: Boolean = (ms.selFLEnty == null || !ms.selFLEnty.isHistoryDate)
  var isRefreshEnable: Boolean = true
  var enableImportTemplate: Boolean = (ms.selFLEnty == null || !ms.selFLEnty.isHistoryDate)
  var operation = new OIOperations(ms)
  var isBtnPanelVisiable = true
  
  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat
  val decimalFormat = new DecimalFormat("##,###.##",new DecimalFormatSymbols(RootApp.getDBLocale4Number)) 

  val lblOITemplate = ms.getKeyVal("OITemplateHeader")
  //val lblOITemplateDummySuplrRecord = ms.getKeyVal("OITemplateDummySuplrRecord")
  //val lblOITemplateDummyRecord = ms.getKeyVal("OITemplateDummyRecord")
  //val lblOITemplateDummyOrdQtyRecord = ms.getKeyVal("OITemplateDummyOrdQtyRecord")
  

  /** to set button panel according to order status*/
  // setButtonStatus(operation.getCurrentStatus)

  val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("OI Import refresh triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} OI Import refresh process started")
    operation.doRefresh(target)
    log.info(s"${RootAppConstants.TRANS_END} OI Import refresh process ended")
  }

  val doSelectFileFunc = (target: AjaxRequestTarget) => {
    log.debug("OI Import doSelectFileFunc triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} OI Import doSelectFileFunc process started")
    operation.doFileUpload(target)
    log.info(s"${RootAppConstants.TRANS_END} OI Import doSelectFileFunc process ended")
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  var refresh = MSAjaxLink("refresh", doRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => isRefreshEnable, () => isRefreshEnable))
  var selectFile = MSAjaxLink("selectfile", doSelectFileFunc, doErrorFunc, wmc, toolTip = "File Upload")(MSCompSettings(() => enableSelectFile, () => enableSelectFile))
  var selectFileDisable = MSAjaxLink("selectfileDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "File Upload")(MSCompSettings(() => !enableSelectFile, () => enableSelectFile))

  var importTemplateDisable = MSAjaxLink("importTemplateDisable", doDisableFunc, doErrorFunc, wmc, toolTip ="Import Template")(MSCompSettings(() => !enableImportTemplate, () => enableImportTemplate))
  
  var importTemplate = new Link("importTemplate") { 
    override def onClick() {
      log.info(s"${RootAppConstants.TRANS_BEGIN} OI Import Template process started")
      getRequestCycle().scheduleRequestHandlerAfterCurrent(new IRequestHandler() {

        override def detach(requestCycle: IRequestCycle) {}

        override def respond(requestCycle: IRequestCycle) {
          try {
            val httpResponse = requestCycle.getResponse().getContainerResponse().asInstanceOf[HttpServletResponse]
            httpResponse.setContentType("text/csv; charset=UTF-8")
            httpResponse.setCharacterEncoding("UTF-8")
            httpResponse.setHeader("Content-disposition", "attachment; filename=" + "TemplateFile.csv")
            val res = httpResponse.getOutputStream()
            //To make Excel recognize the CSV file is encoded in UTF-8 
            //BOM is added at the start of the file   
            val bom = Array(239.toByte, 187.toByte, 191.toByte)
            res.write(bom)
            res.write(createTemplate.toString().getBytes("UTF-8"))
          } catch {
            case e: IllegalStateException => log.error("") 
            case _: Throwable => log.error("")
          }
        }
      });
      log.info(s"${RootAppConstants.TRANS_END} OI Import Template process ended")
    } // End of onClick method	
    
  } // End of ExportCSV

  /**
   * Prepares the data for exporting the report to csv file
   */
  def createTemplate(): StringBuffer = {
    /* Prepares the Empty File Template to Upload */
    var sb = new StringBuffer()
    
 sb.append("Description of fields: a)processType  0 -> distribution; 1-> stock process; 2->OMStockDistribution Current; 3->OMStockDistribution Future;4->OM_BBXD_RUSH Distribution,5->DSD,6->w/o stock check,90->Price Upload,70->StockOrder Corr,71->MOQ Upload, 81->stock process with Remarks, 77->Family Upload.")
    sb.append("\n")
     sb.append("b)art->Article Number c)var->varient d)gebi->bundle e)sid -> Store number( mandatory in case of distribution ,OM-Distribution ,OM-BBXD_RUSH and DSD records and for stock type record it will be ignored even if mentioned).")
    sb.append("\n")
     sb.append("f)qty -> quantity to be ordered g)deliveryDayStore-> delivery date of the transaction.")
    sb.append("\n")
     sb.append("h)supplier-> mandatory for dsd,OM_BBXD_Rush Distribution and optional for both BBXD distribution, and stock process records and not required for stock assignment articles. i)dc-> warehouse number mandatory to be filled for stock orders else it is ignored.")
    sb.append("\n")
     sb.append("j)price-> will be considered only in stock type,om_bbxd_RUSH,DSD process and it is a optional field (if not mentioned MMS BUBP value is considered).")
    sb.append("\n")
    sb.append(lblOITemplate)
    /*sb.append("\n")
    sb.append(lblOITemplateDummyRecord);
    sb.append(decimalFormat.format(new java.lang.Float(lblOITemplateDummyOrdQtyRecord.toFloat)));sb.append(";")
    sb.append(RootApp.dateFormat.format(DateUtil.getNextDayDate(new Date())));sb.append(";")
    sb.append(lblOITemplateDummySuplrRecord)*/
    sb
  } // End of createExportData

  /** Set markup ids to the components */

  importTemplate.setOutputMarkupId(true)
  wmc add (importTemplate)
  importTemplate.setVisible(enableImportTemplate)

  refresh.setOutputMarkupId(true)
  selectFile.setOutputMarkupId(true)
  selectFileDisable.setOutputMarkupId(true)
  //importTemplate.setOutputMarkupId(true)

  this.setOutputMarkupId(true)
}//end of class.