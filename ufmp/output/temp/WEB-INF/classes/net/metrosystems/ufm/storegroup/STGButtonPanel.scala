package net.metrosystems.ufm.storegroup

import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.storegroup.entity.STGOperations
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings

class STGButtonPanel(id: String, ms: STGScreen) extends MSSaveCancelButtonPanel(id) {

  var enableSaveStatus: Boolean = _
  var enableAddArtStatus: Boolean = true
  var enableVKPMScreenReq = false
  var enableDelButton = false

  var operation = new STGOperations(ms)
  def buttonSave = { if (enableSaveStatus) save else saveDisable }

  /** Button form */
  val btnPanelForm = new Form("ButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  var isDataExists = (ms.mdArtLb != null && ms.mdArtLb.size > 0)
  var isArtBlockVisible = true

  /** Container to hold the button components of SA */
  val artWmc = new WebMarkupContainer("artwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(ms.isArtBlockVisible)
    }
  } //end of btnwmc  
  artWmc.setOutputMarkupId(true)
  artWmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(artWmc)

  /** to set button panel according to order status*/
  val doSaveFunc = (target: AjaxRequestTarget) => {
    log.debug("save triggered")
    operation.doSave(target)
  }

  val doNewFunc = (target: AjaxRequestTarget) => {
    log.debug("New storegroup triggered")
    operation.doAddNewStoreGroup(target)
  }

  val doRefresh = (target: AjaxRequestTarget) => {  
    log.debug("Refresh triggered")
    operation.doRefresh(target)
  }

  val doDelete = (target: AjaxRequestTarget) => {operation.doDeleteSTG(target)}

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  var newStoreGroupDisable = MSAjaxLink("newProjDisable", doDisableFunc, doErrorFunc, artWmc, toolTip = "New StoreGroup")(MSCompSettings(() => !enableAddArtStatus, () => false))
  var newStoreGroup = MSAjaxLink("newProj", doNewFunc, doErrorFunc, artWmc, toolTip = "Add StoreGroup")(MSCompSettings(() => enableAddArtStatus, () => enableAddArtStatus))

  /** Adding buttons to the button Panel */
  val saveDisable = MSAjaxLink("ArtSaveDisable", doDisableFunc, doErrorFunc, artWmc, toolTip = "Save")(MSCompSettings(() => !enableSaveStatus, () => false))
  val save = MSAjaxLink("ArtSave", doSaveFunc, doErrorFunc, artWmc, toolTip = "Save")(MSCompSettings(() => enableSaveStatus, () => enableSaveStatus))

  /** Adding buttons to the button Panel */
  val refresh = MSAjaxLink("refresh", doRefresh, doErrorFunc, artWmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))

  /** Adding buttons to the button Panel */
  val delete = MSAjaxLink("delete", doDelete, doErrorFunc, artWmc, toolTip = "Delete")(MSCompSettings(() => enableDelButton, () => enableDelButton))
  
  val deleteDisable = MSAjaxLink("deleteDisable", doDisableFunc, doErrorFunc, artWmc, toolTip = "Delete")(MSCompSettings(() => !enableDelButton, () => false))

 /* artWmc.add( MSAjaxLink("VKPMScreenDisable",
    (target: AjaxRequestTarget) => {
      log.debug("Show VKPMScreen Screen disable")
     },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },artWmc,toolTip=ms.getKeyVal("backToVKScreen"))(MSCompSettings(() => false, () => false)))
*/
  
  artWmc.add( MSAjaxLink("VKPMScreen",
    (target: AjaxRequestTarget) => {
      log.debug("Show VKPMScreen Screen")
      operation.showVKPMScreen(target)
    },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },artWmc,toolTip=ms.getKeyVal("backToVKScreen"))(MSCompSettings(() => enableVKPMScreenReq, () => enableVKPMScreenReq)))

  /** Set markup ids to the components */
  newStoreGroupDisable.setOutputMarkupId(true)
  newStoreGroup.setOutputMarkupId(true)
  saveDisable.setOutputMarkupId(true)
  save.setOutputMarkupId(true)
  refresh.setOutputMarkupId(true)
  delete.setOutputMarkupId(true)
  deleteDisable.setOutputMarkupId(true)


  def setSaveButtonStatus(status:Boolean,target:AjaxRequestTarget): Unit = {
    enableSaveStatus= status
    target add artWmc
  }
  
  def setDelButtonStatus(status:Boolean,target:AjaxRequestTarget): Unit = {
    enableDelButton= status
    target add artWmc
  }


}