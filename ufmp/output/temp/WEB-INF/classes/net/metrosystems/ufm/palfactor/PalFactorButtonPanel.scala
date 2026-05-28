package net.metrosystems.ufm.palfactor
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

class PalFactorButtonPanel(id: String, mainPage: PalFactorScreen) extends MSSaveCancelButtonPanel(id) {
  /** Button form */
  var btnPanelForm = new Form("PalFactorButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  var isSaveEnabled = false
  var isDeleteEnabled = false
  var isEditEnabled = false

  var wmc = new WebMarkupContainer("buttonwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(true)
    }
  } //end of btnwmc  
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)

  var doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("PM  refresh button triggered")
    isSaveEnabled = false
    target add wmc
    mainPage.removeMsg(target)
    mainPage.doRefresh(target)
  }

  var doSaveFunc = (target: AjaxRequestTarget) => {
    log.debug("PM backToAA button triggered")
    mainPage.removeMsg(target)
    mainPage.doSync(target)
    isSaveEnabled = false;
    target add wmc
  }
  
  var doDeleteFunc = (target: AjaxRequestTarget) => {
    mainPage.pfPanel.selectedRow.palFactor_=("0")
    isSaveEnabled = true
    target add wmc
    target add mainPage.pfPanel.mainwmc
  }
  
  var doEditFunc = (target: AjaxRequestTarget) => {
    mainPage.pfPanel.onEdit(target)
  }
  
  var doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  var doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  var buttonSaveDisabled = MSAjaxLink("okbtnDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Save")(MSCompSettings(() => !isSaveEnabled, () => !isSaveEnabled))
  var buttonSave = MSAjaxLink("okbtn", doSaveFunc, doErrorFunc, wmc, toolTip = "Save")(MSCompSettings(() => isSaveEnabled, () => isSaveEnabled, () => isSaveEnabled))
  var buttonDelete = MSAjaxLink("deletebtn", doDeleteFunc, doErrorFunc, wmc, mainPage.getKeyVal("deleteConfirmation"), toolTip = "Delete")(MSCompSettings(() => isDeleteEnabled, () => isDeleteEnabled, () => isDeleteEnabled))
  var buttonDeleteDisabled = MSAjaxLink("deletebtnDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Delete")(MSCompSettings(() => !isDeleteEnabled, () => !isDeleteEnabled))
  var buttonEdit = MSAjaxLink("editbtn", doEditFunc, doErrorFunc, wmc, toolTip = "Edit")(MSCompSettings(() => isEditEnabled, () => isEditEnabled, () => isEditEnabled))
  var buttonEditDisabled = MSAjaxLink("editbtnDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Edit")(MSCompSettings(() => !isEditEnabled, () => !isEditEnabled))
  var buttonRefresh = MSAjaxLink("cancelbtn", doRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))
  /** Set markup ids to the components */
  buttonRefresh.setOutputMarkupId(true)
  buttonSave.setOutputMarkupId(true)
  buttonSaveDisabled.setOutputMarkupId(true)

}