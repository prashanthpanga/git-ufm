package net.metrosystems.ufm.preorderstore.comp

import net.metrosystems.ufm.preorderstore.PreOrderStoreScreen
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.markup.html.basic.Label
import net.metrosystems.ufm.preorderstore.entity.PreOrderStoreOperations
import net.metrosystems.base.web.RootAppConstants

class PreOrderStoreButtonPanel(id: String, mianScreen: PreOrderStoreScreen) extends MSSaveCancelButtonPanel(id) {

  private var enableStoreSaveStatus: Boolean = _

  def buttonSave = if (enableStoreSaveStatus) artSave else artSaveDisable

  val preOrdStOperations = new PreOrderStoreOperations(mianScreen)

  def isArtModified = artSave.isVisible()
  def getArtSaveMarkupId = artSave.getMarkupId

  /** Button form */
  val btnPanelForm = new Form("ButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  /** Container to hold the button components of SA */
  val mainWmc = new WebMarkupContainer("mainwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(mianScreen.isDefBlockVisible)
    }
  } //end of btnwmc  
  mainWmc.setOutputMarkupId(true)
  mainWmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(mainWmc)

  val doRefresh = (target: AjaxRequestTarget) => {
    log.debug("Refresh triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} PreOrderStore refresh process started")
    preOrdStOperations.doDefRefresh(target)
    log.info(s"${RootAppConstants.TRANS_END} PreOrderStore refresh process ended")
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  val refresh = MSAjaxLink("refresh", doRefresh, doErrorFunc, mainWmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))

  refresh.setOutputMarkupId(true)

  /** Function to set enable/disable status for a button depending on the order status */
  def setSaveButtonStatus(status: Boolean, target: AjaxRequestTarget): Unit = {
    enableStoreSaveStatus = status
    target add mainWmc
  }

  val artWmc = new WebMarkupContainer("artwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(mianScreen.isArtBlcokVisible)
    }
  } //end of btnwmc  
  artWmc.setOutputMarkupId(true)
  artWmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(artWmc)

  /** to set button panel according to order status*/
  val doArtSaveFunc = (target: AjaxRequestTarget) => {
    log.debug("artSave triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} PreOrderStore artSave process started")
    preOrdStOperations.doArtSave(target)
    log.info(s"${RootAppConstants.TRANS_END} PreOrderStore artSavesave process ended")
  }

  val doArtRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("artRefresh triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} PreOrderStore artRefresh process started")
    preOrdStOperations.doArtRefresh(target)
    log.info(s"${RootAppConstants.TRANS_END} PreOrderStore artRefresh process ended")
  }

  val backToDef = (target: AjaxRequestTarget) => {
    preOrdStOperations.doBackToDefScreen(target)
  }

  /** Adding buttons to the button Panel */
  val artSaveDisable = MSAjaxLink("saveartdisbable", doDisableFunc, doErrorFunc, artWmc, toolTip = "Save")(MSCompSettings(() => !enableStoreSaveStatus, () => false))
  val artSave = MSAjaxLink("ArtSave", doArtSaveFunc, doErrorFunc, artWmc, toolTip = "Save")(MSCompSettings(() => enableStoreSaveStatus, () => enableStoreSaveStatus))

  /** Adding buttons to the button Panel */
  val artRefresh = MSAjaxLink("refreshart", doArtRefreshFunc, doErrorFunc, artWmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))

  val storeBackToArt = MSAjaxLink("artBackToDef", backToDef, doErrorFunc, artWmc, mianScreen.getKeyVal("doYouWantToSaveAndLeaveThePage"), getArtSaveMarkupId, toolTip = "Back to Definition")(MSCompSettings(() => true, () => true))
  artSaveDisable.setOutputMarkupId(true)
  artSave.setOutputMarkupId(true)
  artRefresh.setOutputMarkupId(true)
  storeBackToArt.setOutputMarkupId(true)

}