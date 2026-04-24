package net.metrosystems.ufm.StoreExclusion

import net.metrosystems.base.web.RootWebpage
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.EmptyPanel
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.ufm.StoreExclusion.comp.StoreSelectionPanel
import net.metrosystems.ufm.StoreExclusion.entity.StoreExclusionGlue
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form

class StoreExclusionScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  def pageCaption(): String = { "Store Maintenance" }
  def content(): String = { "Store Screen" }
  var btnPanel: StoreExclusionButtonPanel = null

  def buttonPanel = getButtonPanel
  def yellowPanel() = { new EmptyPanel("yellowPanel") }

  def getButtonPanel(): StoreExclusionButtonPanel = {
    if (btnPanel == null) { btnPanel = new StoreExclusionButtonPanel("buttonPanel", this) }
    btnPanel
  }

  val formStMaintGroup = new Form("formStMaintGroup")
  this add (formStMaintGroup)
  formStMaintGroup.setOutputMarkupId(true)

  val showDataWmc = new WebMarkupContainer("showDataWmc") {

  }
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)

  val storeGlue = new StoreExclusionGlue(getLoggedInUserID())
  var osMainGroupListEnt = storeGlue.loadAllStores()

  var storeSelectionPanel = new StoreSelectionPanel("StoreListPanel", osMainGroupListEnt.toList, this)
  showDataWmc.add(storeSelectionPanel)

  formStMaintGroup add showDataWmc

  def onSaveClick(target: AjaxRequestTarget) {
    storeSelectionPanel.onSaveClick(target)
  } //end of save click 

  def onRefreshClick(target: AjaxRequestTarget) {
    storeSelectionPanel.onRefreshClick(target)

  }

   def showMsg(msg: String, msgType: String): Unit = {
    msgType match {
      case "info" => info(msg)
      case "error" => error(msg)
      case _ => "Not supported type"
    } //end of match
    add(feedbackPanel)
  } //end of showMsg  
   
   
}