package net.metrosystems.ufm.reportsUI
import net.metrosystems.ufm.common.reports.entity.{ReportsEntity,ReportDescription}
import java.util.{Calendar,TimeZone}
import net.metrosystems.ufm.common.reports.{Reports,ReportProxy}
import net.metrosystems.base.web.{RootAppConstants,RootApp}
import net.metrosystems.ufm.reportsUI.comp.ReportsPanel
import net.metrosystems.base.web.RootWebpage
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.EmptyPanel
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.session.RootSession

/**
 * Combined report generation screen for all the three report types
 */

class ReportsScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
 // def pageCaption(): String = { "Generate Report" }
  
    def pageCaption(): String = {getKeyVal("menu_report_generate")}
  def content(): String = { "Generate Report" }

  //for reports validations 
  val validate = new ReportsValidation(this)
  // for dc numbers
  var dcDBList = RootApp.proxyMD.getDCInfoMap().keys.toList.map(s => s.toString())
  
  /** Yellow Panel --Button Panel and Empty image */
  
  var yelPanel: EmptyPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): EmptyPanel = {
    if (yelPanel == null) { yelPanel = new EmptyPanel("yellowPanel") }
    yelPanel
  } //end getYellowpanel

  var btnPanel: ReportsButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: ReportsButtonPanel = {
    if (btnPanel == null) { btnPanel = new ReportsButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel

  val reportsWmc = new WebMarkupContainer("reportsWmc") {
    override protected def onConfigure() = {
      //always shows the WMC
      setVisibilityAllowed(true)
    }
  } //end of DSDartBlock wmc def   
  reportsWmc.setOutputMarkupId(true)
  reportsWmc.setOutputMarkupPlaceholderTag(true)

  var rptPanel: ReportsPanel = getReportsPanel
  def getReportsPanel: ReportsPanel = {
    rptPanel = new ReportsPanel("reportsPanel", this)
    reportsWmc add rptPanel
    rptPanel
  } //end of getDSDOrdPanel
  rptPanel.setOutputMarkupId(true)

  /**
   * The actual method that prepares all the 3 types of reports (Excel file button implementation)
   */
  
  def prepareReport(target: AjaxRequestTarget, fileExtension: String): Unit = {
    log.debug("Generate Report method start")
    val repSelEnty = rptPanel.rptsEnty
    rootSession.capture.put(rootSession.sel_puar, repSelEnty.puar)
    val (errMsg, comp) = validate.validateCriteria(repSelEnty)
    if (errMsg == null && comp == null) {
      var rptEnty: ReportsEntity = null
      val rptTyp = repSelEnty.rptTypVal.trim() match {
        case RootAppConstants.DEVIATION_LIST => RootAppConstants.REPORT_TYPE_DEVLIST
        case RootAppConstants.PAXD_ORDER => RootAppConstants.REPORT_TYPE_PAXD
        case RootAppConstants.SOQ => RootAppConstants.REPORT_TYPE_SOQ
        case _ => log.info("No matching condition"); RootAppConstants.REPORT_TYPE_NONE
      }

      if (rptTyp != RootAppConstants.REPORT_TYPE_NONE) {
        val rd = ReportDescription(rootSession.userId)
        val dcNo = if (repSelEnty.dcNo == null || repSelEnty.dcNo.equals("")) 0 else repSelEnty.dcNo.toInt

        rd.onInitialize("r", fileExtension, rptTyp, dcNo)
        rd.mimeType_=(RootAppConstants.REPORT_EXCEL_MIMETYPE)

        rptEnty = ReportsEntity(repSelEnty.rptTypVal,
          repSelEnty.puar,
          repSelEnty.sl,
          repSelEnty.ordDayFrm,
          repSelEnty.ordDayTill,
          repSelEnty.delDayFrm,
          repSelEnty.delDayTill,
          repSelEnty.assrt,
          repSelEnty.suplrNos,
          repSelEnty.artNos,
          repSelEnty.stores,
          repSelEnty.prices,
          repSelEnty.subSysArt,
          repSelEnty.ean,
          repSelEnty.rFormat,
          dcNo,
          rptTyp)

        rd.addProp("ReportEntity", rptEnty)
        //rd.addProp("RootSession", rootSession)
        log.info("Generate Rereport is Requested by Parameters " + rptEnty)
        if (repSelEnty.prices) rd.addProp("showPrices", true) else rd.addProp("showPrices", false)
        if (repSelEnty.subSysArt) rd.addProp("showSubSysArt", true) else rd.addProp("showSubSysArt", false)
        if (repSelEnty.ean) rd.addProp("showEan", true) else rd.addProp("showEan", false)
        rd.mainScreen_=(Some(this))
        rd.parentView_=(RootAppConstants.REPORT_SCREEN_VIEW)
        val success = rootSession.reportProxy.addReportDescription(rd)
        if (success != null) {
          showInfoMsg(success, target)
        }
      }
    } else {
      target.focusComponent(comp)
      showErrorMsg(errMsg.toString(), target)
    }
    log.debug("Generate Report method end")
  }

  /**
   * Refresh functionality implementation
   */
  
  def refresh(target: AjaxRequestTarget): Unit = {
    rptPanel.rptsEnty.rType=(rptPanel.rptTypLst.head)
    rptPanel.rptsEnty.rptTypVal_=(RootAppConstants.DEVIATION_LIST)
    rptPanel.rptsEnty.puar_=(rptPanel.puarList.head)
    rptPanel.rptsEnty.sl=(rptPanel.slList.head)
    rptPanel.makeReqChanges(target)
  }

  /**
   * To do the initial operations of a page
   */
  
  override def onInitialize() {
    log.info("entering onInitialize()")
    super.onInitialize()
    this add reportsWmc
    log.info("leaving onInitialize()")
  } //end of onInitialize

}