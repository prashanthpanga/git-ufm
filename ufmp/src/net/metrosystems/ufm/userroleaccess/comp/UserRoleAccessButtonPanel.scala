package net.metrosystems.ufm.userroleaccess.comp

import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel
import net.metrosystems.ufm.userroleaccess.UserRoleAccessScreen
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.util.MSAjaxSettings.convert

class UserRoleAccessButtonPanel(id: String, mainPage: UserRoleAccessScreen) extends MSSaveCancelButtonPanel(id) {
  val btnPanelForm = new Form("GenParamButtonForm")

  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)
  var enableStatus = false
  var enableOnlyCancel = false
  val wmc = new WebMarkupContainer("buttonwmc")
  wmc.setOutputMarkupId(true)
  btnPanelForm.add(wmc)

  /*ok button disable*/
  val okBtnDisableSetting = MSCompSettings(() => { !enableStatus }, () => { false })
  val btnSaveDisable = MSAjaxLink("okbtnDisable",
    (target: AjaxRequestTarget) => {},
    (target: AjaxRequestTarget) => { log.debug("save error") },
    wmc,toolTip="Save")(okBtnDisableSetting)
  btnSaveDisable.setOutputMarkupId(true)

  /*save button setting*/
  val saveBtnSetting = MSCompSettings(() => { enableStatus }, () => { enableStatus })

  /*save button*/
  val btnSave = MSAjaxLink("okbtn",
    (target: AjaxRequestTarget) => { mainPage.onSaveClick(target) },
    (target: AjaxRequestTarget) => { log.debug("save error") },
    wmc,toolTip="Save")(saveBtnSetting)
  btnSave.setOutputMarkupId(true)
  val buttonSave = btnSave
/*refresh button*/
  val btnCancelMSCS = MSCompSettings(() => true, () => true)
  val btnCancel = MSAjaxLink("cancelbtn",
    (target: AjaxRequestTarget) => {
      log.debug("This is button panel cancel click ")
      mainPage.onCancelClick(target)
    }, (target: AjaxRequestTarget) => { log.debug("cancel error") },
    wmc,toolTip="Refresh")(btnCancelMSCS)
/*To enable save button*/
  def setBtnEnabled(isEnabled: Boolean, target: AjaxRequestTarget) = {
    this.enableStatus = isEnabled
    target.add(wmc)
  } //end of setSaveEnabled

  def setBtnCancelEnabledExclusive(isEnabled: Boolean) = {
    this.enableOnlyCancel = isEnabled
  }

  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  AjaxFormValidatingBehavior.addToAllFormComponents(btnPanelForm, "onblur");
}