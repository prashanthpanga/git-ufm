package net.metrosystems.ufm.orderinfo

import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.link.MSAjaxLink

/**
 * Class to maintain the button panel actions related to price maintenance
 */
class OrderInfoButtonPanel(id: String, ms: OrderInfoScreen) extends MSButtonPanel(id) {

  /** Button form */
  val btnPanelForm = new Form("OIButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  /** Container to hold the button components for PM */
  val wmc = new WebMarkupContainer("btnwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isBtnPanelVisiable)
    }
  } //end of btnwmc  
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)

  var isAAVisibile:Boolean = _
  var isBtnPanelVisiable = false
 

  val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("PM  refresh button triggered")
    ms.removeMsg(target)
    ms.doRefresh(target)
  }

  val doBackToAAFunc = (target: AjaxRequestTarget) => {
    log.debug("PM backToAA button triggered")
    ms.removeMsg(target)
    ms.callOrderInfoParameters()
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }
  /** Adding buttons to the button Panel */
  var refresh = MSAjaxLink("refresh", doRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))
 
  /** Set markup ids to the components */
  refresh.setOutputMarkupId(true)
 
}//end of class.