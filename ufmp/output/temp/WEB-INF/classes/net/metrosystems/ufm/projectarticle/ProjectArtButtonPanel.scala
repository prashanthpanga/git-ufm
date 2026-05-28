package net.metrosystems.ufm.projectarticle

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.panel.MSButtonPanel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.Component
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.util.DateUtil
import java.util.Date
import net.metrosystems.ufm.projectarticle.entity.ProjectArtOperations
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel

/**
 * Class to maintain the button panel actions related to Project Article
 */
class ProjectArtButtonPanel(id: String, ms: ProjectArtScreen) extends MSSaveCancelButtonPanel(id) {

  /** Button form */
  val btnPanelForm = new Form("ProjectBtnForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)


  /** Container to hold the button components of Project Article */
  val wmc = new WebMarkupContainer("btnwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(ms.btnPanelShown)
    }
  } //end of btnwmc  
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)

  var operation = new ProjectArtOperations(ms)
  var enableProjOverviewScreenReq = true
  var enableSaveStatus: Boolean = _
  var enableEditProjStatus: Boolean = _
  var enableselectAllStatus: Boolean = _
  var enableExpProjStatus: Boolean = _
  var enableDelProjStatus: Boolean = _
  var enableCallPMStatus: Boolean = _
  var enableAddArtStatus: Boolean = _
  var enableArticleMoveStatus: Boolean = _

  /** To set button panel according to status*/
  setButtonStatus()

  val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("refresh button  triggered")
    ms.removeMsg(target)
    operation.doRefresh(target)
  }

  //  val doSelectAllProArtFunc = (target: AjaxRequestTarget) => {
  //    log.debug("Select All button triggered")
  //    operation.doSelectAllArts(target)
  //  }

  val doExpProjFunc = (target: AjaxRequestTarget) => {
    log.debug("BC Update button triggered")
    operation.doExportProject(target)
  }

  val doCallPMFunc = (target: AjaxRequestTarget) => {
    log.debug("doCallPM button triggered")
    operation.doNewPriceMaintenance(target)
  }

  val doDelProjFunc = (target: AjaxRequestTarget) => {
    log.debug("Delete Project Article triggered")
    operation.doDeleteProArt(target)
  }

  val doAddProjArtFunc = (target: AjaxRequestTarget) => {
    log.debug("Add Project Article triggered")
    operation.doAddProArt(target)
  }

  val doSaveFunc = (target: AjaxRequestTarget) => {
    log.debug("Project Article save triggered")
    operation.doSaveProArt(target)
  }

  val doArtExFunc = (target: AjaxRequestTarget) => {
    log.debug("Article exchange button triggered")
    operation.doArticleMove(target)
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  val saveDisable = MSAjaxLink("saveDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Save")(MSCompSettings(() => !enableSaveStatus, () => false))
  val save = MSAjaxLink("save", doSaveFunc, doErrorFunc, wmc, toolTip = "Save")(MSCompSettings(() => enableSaveStatus, () => enableSaveStatus))

  val refresh = MSAjaxLink("refresh", doRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))

  //  val selectAllDisable = MSAjaxLink("selectAllDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "selectAll")(MSCompSettings(() => !enableselectAllStatus, () => false))
  //  val selectAll = MSAjaxLink("selectAll", doSelectAllProArtFunc, doErrorFunc, wmc, toolTip = "selectAll")(MSCompSettings(() => enableselectAllStatus, () => enableselectAllStatus))

  val expProjDisable = MSAjaxLink("expProjDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "BC Update")(MSCompSettings(() => !enableExpProjStatus, () => false))
  val expProj = MSAjaxLink("expProj", doExpProjFunc, doErrorFunc, wmc, toolTip = "BC Update")(MSCompSettings(() => enableExpProjStatus, () => enableExpProjStatus))

  val callPMDisable = MSAjaxLink("callPMDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Goto Price Maintenance")(MSCompSettings(() => !enableCallPMStatus, () => false))
  val callPM = MSAjaxLink("callPM", doCallPMFunc, doErrorFunc, wmc, toolTip = "Goto Price Maintenance")(MSCompSettings(() => enableCallPMStatus, () => enableCallPMStatus))

  val deleteProjDisable = MSAjaxLink("deleteProjDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Delete")(MSCompSettings(() => !enableDelProjStatus, () => false))
//  val deleteProj = MSAjaxLink("deleteProj", doDelProjFunc, doErrorFunc, wmc, msg = "Attention!  Any un exported stock orders with this article will be deleted from stock order. Do you really want to delete?", 
//     toolTip = "Delete")(MSCompSettings(() => enableDelProjStatus, () => enableDelProjStatus))
//  val deleteProj = MSAjaxLink("deleteProj", doDelProjFunc, doErrorFunc, wmc, "deleteProjArtConfirmation", ms, "Delete")(MSCompSettings(() => enableDelProjStatus, () => enableDelProjStatus))
  val deleteProjASettings = MSAjaxSettings(ConfirmationListener(ms, "deleteProjArtConfirmation"), MSCompSettings(() => enableDelProjStatus, () => enableDelProjStatus))
  val deleteProj = MSAjaxLink("deleteProj", doDelProjFunc, doErrorFunc, wmc,"Delete")(deleteProjASettings)


  val addArtDisable = MSAjaxLink("addArtDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Add Article")(MSCompSettings(() => !enableAddArtStatus, () => false))
  val addArt = MSAjaxLink("addArt", doAddProjArtFunc, doErrorFunc, wmc, toolTip = "Add Article")(MSCompSettings(() => enableAddArtStatus, () => enableAddArtStatus))

  val articleMoveDisable = MSAjaxLink("artMoveDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Article Move")(MSCompSettings(() => !enableArticleMoveStatus, () => false))
  val articleMove = MSAjaxLink("artMove", doArtExFunc, doErrorFunc, wmc, toolTip = "Article Move")(MSCompSettings(() => enableArticleMoveStatus, () => enableArticleMoveStatus))
  
/*UFM-66 Defect : return button in assortment article screen*/
  wmc.add( MSAjaxLink("ProjOverScreen",
    (target: AjaxRequestTarget) => {
      log.debug("Show ProjOverview Screen")
      operation.showAssortOverviewScreen(target)
    },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },wmc,toolTip=ms.getKeyVal("backToAOScreen"))(MSCompSettings(() => enableProjOverviewScreenReq, () => enableProjOverviewScreenReq)))
    
  /** Set markup ids to the components */

  callPM.setOutputMarkupId(true)
  callPMDisable.setOutputMarkupId(true)
  expProjDisable.setOutputMarkupId(true)
  expProj.setOutputMarkupId(true)
  deleteProjDisable.setOutputMarkupId(true)
  deleteProj.setOutputMarkupId(true)
  refresh.setOutputMarkupId(true)
  addArtDisable.setOutputMarkupId(true)
  addArt.setOutputMarkupId(true)
  articleMove.setOutputMarkupId(true)
  articleMoveDisable.setOutputMarkupId(true)

  /** Function to set enable/disable status for a buttons depending on status */
  def setButtonStatus(mode: String = "NONE"): Unit = {
    log.debug("Project Article setButtonStatus called ...")
    mode match {
      case "SAVE" => {
        enableSaveStatus = true; enableEditProjStatus = false; enableselectAllStatus = false
        enableExpProjStatus = false; enableDelProjStatus = false; enableCallPMStatus = false; enableAddArtStatus = false; enableArticleMoveStatus= false
      }

      case "SELECTED" => {
        enableSaveStatus = false; enableselectAllStatus = true
        enableDelProjStatus = true; enableCallPMStatus = true; enableArticleMoveStatus= true
        enableAddArtStatus = if (ms.selProjectEnty != null && (DateUtil.isFutureDate(ms.selProjectEnty.validUntil))) true else false
      }
      case "NONE" => {
        enableSaveStatus = false; enableselectAllStatus = false; enableExpProjStatus = false
        enableDelProjStatus = false; enableCallPMStatus = false; enableArticleMoveStatus= false        
        enableAddArtStatus = if (ms.selProjectEnty != null && (DateUtil.isFutureDate(ms.selProjectEnty.validUntil))) true else false }

      case "INWORK" => {
        enableSaveStatus = false; enableEditProjStatus = true; enableselectAllStatus = true
        enableDelProjStatus = false; enableCallPMStatus = false; enableArticleMoveStatus= false
        enableAddArtStatus = if (ms.selProjectEnty != null && (DateUtil.isFutureDate(ms.selProjectEnty.validUntil))) true else false
        enableExpProjStatus = if (RootApp.isCBExportAllow.equalsIgnoreCase("J")) true else false
      }
      case _ => { log.debug("button status mode is not matched") }
    }

    if (!ms.isFullAccess || (ms.proArtGlue != null && ms.proArtGlue.proEnty.status == RootAppConstants.CLOSED)) {
      enableSaveStatus = false; enableEditProjStatus = false; enableselectAllStatus = false
      enableExpProjStatus = false; enableDelProjStatus = false; enableCallPMStatus = false; enableAddArtStatus = false; enableArticleMoveStatus= false
    }

  } //end of setButtonStatus

  def buttonSave = {
    if (enableSaveStatus) save else saveDisable
  }

}//end of class