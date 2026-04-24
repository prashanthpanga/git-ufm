package net.metrosystems.ufm.orderschema.osstoregroupmaintenance

import scala.annotation.serializable
import scala.collection.JavaConversions.mutableMapAsJavaMap
import scala.collection.mutable.{HashMap, ListBuffer}
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.model.Model
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.orderschema.entity.OSStoreEntity
import net.metrosystems.ufm.orderschema.osstoregroupmaintenance.comp.{OSMaintStoreGroupPanel, OSMaintStoreGroupSelectionPanel, OSStoreScreenMaintButtonPanel}
import net.metrosystems.ufm.orderschema.osstoregroupmaintenance.entity.OSMaintenanceGroupGlue
import net.metrosystems.base.web.model.VarModel

class OSStoreScreenMaintenance(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  log.debug("====== Creating Order Schema Maintenance Group ========")

  def pageCaption: String = { getKeyVal("store_screen_maintenance") }
  def yellowPanel() = { new EmptyPanel("yellowPanel") }
  //  def yellowPanel()         = new OSYelloPanel("yellowPanel")   
  def content(): String = { "OSStoreScreen" }
  //  def buttonPanel 			= new EmptyPanel("buttonPanel")
  def buttonPanel = getButtonPanel
  var btnPanel: OSStoreScreenMaintButtonPanel = null

  val rtSession = getSession().asInstanceOf[RootSession]
  val isAdminUser = rtSession.isAdminUser
  val isCmUser = rtSession.isCmUser
  /* To make the button panel call singleton */

  
  
  /*
   * Configuration of Store Items in a StoreColumn
   */
  val groupStoresforColumn = 30
  buttonPanel.backToOrderSchema.setVisible(false)
  
  /**
   * Get Information from Database
   * 1. instantiate the Glue
   * 2. get first Data
   * 3. For Master and Detail
   */

  val osMainGroupGlue = new OSMaintenanceGroupGlue(getLoggedInUserID())
  var osMainGroupListEnt = osMainGroupGlue.loadAllOSMGroups()
  val osMainGroupList = VarModel(osMainGroupListEnt, osMainGroupListEnt_=)

  //  var osMainGroupStoreList: ListBuffer[OSMaintenanceGroupStoreEntity] = new ListBuffer()
  var osMainGroupStoreList: ListBuffer[OSStoreEntity] = if (osMainGroupList.getObject.size > 0)
    osMainGroupList.getObject.head.grpStores
  else{
    new ListBuffer()
  }

  /**
   * Create Form "osMaintGroupForm"
   * 	Following Panels will be attached:
   * 		1. Master - OSMaintStoreGroupPanel
   * 		2. Detail - OSMaintStoreGroupSelectionPanel
   */

  val formOSMaintGroup = new Form("formOSMaintGroup")
  this add (formOSMaintGroup)
  formOSMaintGroup.setOutputMarkupId(true)


  /**
   * Creating and add Detail Panel
   */

  var osMaintStoreGroupSelectionPanel = new OSMaintStoreGroupSelectionPanel("OSStoreGroupSel", osMainGroupStoreList.toList.reverse, this)
  osMaintStoreGroupSelectionPanel.setOutputMarkupId(true)
  formOSMaintGroup add osMaintStoreGroupSelectionPanel
  
  /**
   * Creating and add Master Panel
   */

  var osMaintStoreGroupPanel = new OSMaintStoreGroupPanel("OSStoreGroup", osMainGroupList, true, this)
  formOSMaintGroup add osMaintStoreGroupPanel
 

  /**
   * To respond on button panel save button
   */
  def onSaveClick(target: AjaxRequestTarget) {
    osMaintStoreGroupPanel.onSaveClick(target)
  } //end of save click 

  /**
   * To respond on button panel cancel button
   */
  def onCancelClick(target: AjaxRequestTarget) {
    osMaintStoreGroupPanel.onCancelClick(target)

//    osMaintStoreGroupSelectionPanel.onCancelClick(target)
  } //end of cancel click.  

  def onUpdateClick(target: AjaxRequestTarget) {
   // println(" on Update Event SELDEFINITION")
  } //end of cancel click.  

  //	def getButtonPanel(): GenParamButtonPanel = {
  def getButtonPanel(): OSStoreScreenMaintButtonPanel = {
    if (btnPanel == null) { btnPanel = new OSStoreScreenMaintButtonPanel("buttonPanel", this) }
    btnPanel
  }
}

