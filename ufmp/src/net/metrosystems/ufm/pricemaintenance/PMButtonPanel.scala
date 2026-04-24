package net.metrosystems.ufm.pricemaintenance

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.panel.MSButtonPanel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.Component
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.util.MSCompSettings

/**
 * Class to maintain the button panel actions related to price maintenance
 */
class PMButtonPanel(id: String, ms: PMScreen) extends MSButtonPanel(id) {

  /** Button form */
  val btnPanelForm = new Form("pmButtonForm")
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
    ms.callAssortmentArticle()
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  var refresh = MSAjaxLink("refresh", doRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))
  var backToAA = MSAjaxLink("backToAA", doBackToAAFunc, doErrorFunc, wmc, toolTip = "Back to Assortment Article")(MSCompSettings(() => isAAVisibile, () => isAAVisibile, () => isAAVisibile))

  /** Set markup ids to the components */
  refresh.setOutputMarkupId(true)
  backToAA.setOutputMarkupId(true)
  
}//end of class.