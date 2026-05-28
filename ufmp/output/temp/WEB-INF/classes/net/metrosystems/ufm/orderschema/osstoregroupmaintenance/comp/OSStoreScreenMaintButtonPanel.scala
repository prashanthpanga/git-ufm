package net.metrosystems.ufm.orderschema.osstoregroupmaintenance.comp

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.ufm.orderschema.osstoregroupmaintenance.OSStoreScreenMaintenance
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.util.MSCompVisibility
import net.metrosystems.base.web.component.link.MSLink
import net.metrosystems.ufm.orderschema.comp.OStoCSVHelper
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel

class OSStoreScreenMaintButtonPanel(id: String, mainPage: OSStoreScreenMaintenance) extends MSSaveCancelButtonPanel(id) {
  val btnPanelForm = new Form("GenParamButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)
  var enableStatus = false
  val wmc = new WebMarkupContainer("buttonwmc")
  wmc.setOutputMarkupId(true)
  btnPanelForm.add(wmc)

  /** Adding save button to the button Panel */
  	val btnSaveDisableOnClick = (target: AjaxRequestTarget) => {}
  	val btnSaveDisable = MSAjaxLink("okbtnDisable", btnSaveDisableOnClick,(target: AjaxRequestTarget) => {} ,wmc,toolTip = "Save")(MSCompSettings(() => !enableStatus, () => false))
  btnSaveDisable.setOutputMarkupId(true)

  /** Adding save button to the button Panel */
	val btnSaveOnClick = (target: AjaxRequestTarget) => {
      log.debug("This is button panel ok click ")
      mainPage.onSaveClick(target)
    }
	val btnSave = MSAjaxLink("okbtn", btnSaveOnClick,(target: AjaxRequestTarget) => {} ,wmc,toolTip = "Save")(MSCompSettings(() => enableStatus, () => enableStatus && (mainPage.isAdminUser || mainPage.isCmUser)))
  btnSave.setOutputMarkupId(true)
  //F10 behvior
  val buttonSave = btnSave
  wmc.add(btnSave)

  /** Adding cancel button to the button Panel */
 val btnCancelDisable = MSAjaxLink("cancelbtnDisable", (target: AjaxRequestTarget) => {}, (target: AjaxRequestTarget) => {},wmc,toolTip = "Refresh")(MSCompSettings(() => !enableStatus, () => false)) 	
  btnCancelDisable.setOutputMarkupId(true)
  wmc.add(btnCancelDisable)

  /** Adding cancel button to the button Panel */
 val btnCancelOnClick = (target: AjaxRequestTarget) => {
      log.debug("This is button panel cancel click ")
      mainPage.onCancelClick(target)
    }
 val btnCancel = MSAjaxLink("cancelbtn", btnCancelOnClick,(target: AjaxRequestTarget) => {} ,wmc,toolTip = "Refresh")(MSCompSettings(() => enableStatus, () => enableStatus && (mainPage.isAdminUser|| mainPage.isCmUser)))
  btnCancel.setOutputMarkupId(true)

  
  /* Adding buttons to the button Panel */
  val backToOrderSchemaOnClick = (target: AjaxRequestTarget) => {
      log.debug("Go back to order schecma")
      setResponsePage(classOf[OSDetailsScreen])
    }
  val backToOrderSchema = MSAjaxLink("BackToOrderSchema", backToOrderSchemaOnClick,(target: AjaxRequestTarget) => {},wmc,toolTip = "Back To Order Schema")

  /* CSV Export*/
  val osToCsvMCS = MSCompSettings(() => true)
  var osToCsv = new MSLink("downloadOStoCSV", () =>
    (OStoCSVHelper.sgToCsv(mainPage.osMainGroupList.getObject, mainPage.osMainGroupStoreList.toList, mainPage)), "OStoCSV") with MSCompVisibility {
    var msSettings = osToCsvMCS
  }
  osToCsv.setOutputMarkupId(true)
  wmc.add(osToCsv)

  /* To enable/disable the save button */
  def setBtnEnabled(isEnabled: Boolean, target: AjaxRequestTarget) = {
    this.enableStatus = isEnabled
    target.add(wmc)
  } //end of setSaveEnabled

  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  AjaxFormValidatingBehavior.addToAllFormComponents(btnPanelForm, "onblur");
}//end of GenParamButtonPanel