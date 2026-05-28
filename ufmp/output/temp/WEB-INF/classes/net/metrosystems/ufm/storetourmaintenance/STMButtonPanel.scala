package net.metrosystems.ufm.storetourmaintenance

import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.storetourmaintenance.entity.STMPanelEntity
import net.metrosystems.base.web.RootAppConstants

class STMButtonPanel(id: String, mainScreen: STMScreen) extends MSSaveCancelButtonPanel(id) {
   
  var enableSaveStatus: Boolean = _

  def buttonSave = { if (enableSaveStatus) save else saveDisable }

  var isStoreListVisible = true

  /** Button form */
  val btnPanelForm = new Form("ButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  /** Container to hold the button components of SA */
  val artWmc = new WebMarkupContainer("artwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(mainScreen.isStoreListVisible)
    }
  } //end of btnwmc  
  artWmc.setOutputMarkupId(true)
  artWmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(artWmc)
  
  /** to set button panel according to order status*/
  val doSaveFunc = (target: AjaxRequestTarget) => {
    log.debug("save triggered")
    mainScreen.operation.onSaveClick(target)
  }


  val doRefresh = (target: AjaxRequestTarget) => {
    log.debug("Refresh triggered")
    mainScreen.operation.onRefreshClick(target)
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  val saveDisable = MSAjaxLink("ArtSaveDisable", doDisableFunc, doErrorFunc, artWmc, toolTip = "Save")(MSCompSettings(() => !enableSaveStatus, () => false))
  val save = MSAjaxLink("ArtSave", doSaveFunc, doErrorFunc, artWmc, toolTip = "Save")(MSCompSettings(() => enableSaveStatus, () => enableSaveStatus))

  /** Adding buttons to the button Panel */
  val refresh = MSAjaxLink("refresh", doRefresh, doErrorFunc, artWmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))

  /** Set markup ids to the components */
  saveDisable.setOutputMarkupId(true)
  save.setOutputMarkupId(true)
  refresh.setOutputMarkupId(true)
  
  def setSaveButtonStatus(status: Boolean, target: AjaxRequestTarget): Unit = {
    enableSaveStatus = status
    target add artWmc
  }
  

}