package net.metrosystems.ufm.StoreExclusion

import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.link.MSLink
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.panel.MSButtonPanel
import org.apache.wicket.markup.html.form.Form

class StoreExclusionButtonPanel(id: String, mainPage: StoreExclusionScreen) extends MSButtonPanel(id) {

  var enableStatus = false
  val btnPanelForm = new Form("StBtnForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  val wmc = new WebMarkupContainer("btnwmc")
  wmc.setOutputMarkupId(true)

  btnPanelForm.add(wmc)

  /** Adding save button to the button Panel */
  val btnSaveDisableOnClick = (target: AjaxRequestTarget) => {}
  val btnSaveDisable = MSAjaxLink("saveDisable", btnSaveDisableOnClick,(target: AjaxRequestTarget) => {} ,wmc,toolTip = "Save")(MSCompSettings(() => !enableStatus, () => false))
  btnSaveDisable.setOutputMarkupId(true)

  /** Adding save button to the button Panel */
  val btnSaveOnClick = (target: AjaxRequestTarget) => {
    mainPage.onSaveClick(target)
  }
  val btnSave = MSAjaxLink("save", btnSaveOnClick,(target: AjaxRequestTarget) => {} ,wmc,toolTip = "Save")(MSCompSettings(() => enableStatus, () => enableStatus ))
  btnSave.setOutputMarkupId(true)
  wmc.add(btnSave)

  val btnDoRefresh = (target: AjaxRequestTarget) => {
    mainPage.onRefreshClick(target)
  }

  /** Adding cancel button to the button Panel */
  val btnRefresh = MSAjaxLink("refresh", btnDoRefresh,(target: AjaxRequestTarget) => {} ,wmc,toolTip = "Refresh")(MSCompSettings(() => true, () => true))
  btnRefresh.setOutputMarkupId(true)
  wmc.add(btnRefresh)

  /* To enable/disable the save button */
  def setBtnEnabled(isEnabled: Boolean, target: AjaxRequestTarget) = {
    this.enableStatus = isEnabled
    target.add(wmc)
  } //end of setSaveEnabled

  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/

}