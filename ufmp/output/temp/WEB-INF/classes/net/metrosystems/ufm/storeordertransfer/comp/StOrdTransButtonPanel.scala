package net.metrosystems.ufm.storeordertransfer.comp

import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.ufm.storeordertransfer.StOrdTransferScreen
import net.metrosystems.base.web.component.panel.MSButtonPanel
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.util.MSCompSettings

class StOrdTransButtonPanel(id: String, ms: StOrdTransferScreen) extends MSButtonPanel(id)  {
  

  /** Button form */
  val btnPanelForm = new Form("stOrdButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

 var isDataExists = (ms.lbSOTList != null && ms.lbSOTList.size > 0)
  
   /** Container to hold the button components for StOrdTransfer */
  val wmc = new WebMarkupContainer("btnwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDataExists)
    }
  } //end of btnwmc  
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)
 

  val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Store Order Transfer refresh button triggered")
    ms.removeMsg(target)
    ms.doRefresh(target)
  }


  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  var refresh = MSAjaxLink("refresh", doRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))

  /** Set markup ids to the components */
  refresh.setOutputMarkupId(true)
  


}