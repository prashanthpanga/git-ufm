package net.metrosystems.ufm.reportsUI

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.base.web.component.util.MSCompSettings

/**
 * Reports UI screen button panel container
 */

class ReportsButtonPanel(id: String, ms: ReportsScreen) extends MSButtonPanel(id) {

  var enableGenRptStatus: Boolean = true
  
  /** Button form */
  
  val btnPanelForm = new Form("reportsButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  var isBtnPanelVisiable = true
  
  /** Container to hold the button components of Reports UI screen */
  
  val wmc = new WebMarkupContainer("btnwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isBtnPanelVisiable)
    }
  } //end of btnwmc  
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)

  /**
   * Button panel functions
   */
  
  val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Refresh triggered")
    ms.refresh(target)
  }

  val doGenRptFunc = (target: AjaxRequestTarget) => {
    log.debug("Generate Report triggered")
    ms.prepareReport(target,RootAppConstants.REPORT_EXCEL)
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

 
  val generateReportDisable = MSAjaxLink("generateReportDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Excel Report")(MSCompSettings(() => !enableGenRptStatus, () => false))
  val generateReport = MSAjaxLink("generateReport", doGenRptFunc, doErrorFunc, wmc, toolTip = "Excel Report")(MSCompSettings(() => enableGenRptStatus, () => enableGenRptStatus))
  val refresh = MSAjaxLink("refresh", doRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))
  
}