package net.metrosystems.ufm.multisupplierassign
import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.Component
import net.metrosystems.base.web.behavior.F10Behavior
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel
import net.metrosystems.base.web.component.util.MSCompSettings

class MultiSupplierAssignButtonPanel(id: String, mainPage: MultiSupplierAssignScreen) extends MSSaveCancelButtonPanel(id) {
  /** Button form */
  var btnPanelForm = new Form("MultiSupplierAssignButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  var isSaveEnabled = false
  var isBtnPanelVisiable = false

  var wmc = new WebMarkupContainer("buttonwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isBtnPanelVisiable)
    }
  } //end of btnwmc  
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)

  var doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("MultiSupplierAssignment  refresh button triggered")
    isSaveEnabled = false
    target add wmc
    mainPage.removeMsg(target)
    mainPage.doRefresh(target)
  }

  var doSaveFunc = (target: AjaxRequestTarget) => {
    log.debug("MultiSupplierAssignment save button triggered")
    mainPage.removeMsg(target)
   mainPage.doSync(target)
    isSaveEnabled = false;
    target add wmc
  }
  
  
   /* To enable/disable the save button */
   def setSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {
    this.isSaveEnabled = isSaveReq
    target.add(wmc)
  } //end of setSaveEnabled 

  
 
  
  var doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  var doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  var buttonSaveDisabled = MSAjaxLink("okbtnDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Save")(MSCompSettings(() => !isSaveEnabled, () => !isSaveEnabled))
  var buttonSave = MSAjaxLink("okbtn", doSaveFunc, doErrorFunc, wmc, toolTip = "Save")(MSCompSettings(() => isSaveEnabled, () => isSaveEnabled, () => isSaveEnabled))
  var buttonRefresh = MSAjaxLink("cancelbtn", doRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))
  /** Set markup ids to the components */
  buttonRefresh.setOutputMarkupId(true)
  buttonSave.setOutputMarkupId(true)
  buttonSaveDisabled.setOutputMarkupId(true)

}