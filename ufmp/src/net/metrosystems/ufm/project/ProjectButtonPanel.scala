package net.metrosystems.ufm.project

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.panel.MSButtonPanel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.Component
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.project.entity.ProjectOperations
import net.metrosystems.ufm.project.entity.ProjectEntity
import net.metrosystems.base.util.DateUtil
import java.util.Date
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener


/**
 * Class to maintain the button panel actions related to Assortment
 */
class ProjectButtonPanel(id: String, ms: ProjectScreen) extends MSButtonPanel(id) {

  /** Button form */
  val btnPanelForm = new Form("ProjectBtnForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  /** Container to hold the button components of DSD */
  val wmc = new WebMarkupContainer("btnwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(ms.btnPanelShown)
    }
  } //end of btnwmc  
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(wmc)

  var enableSaveStatus: Boolean = _
  var enableEditProjStatus: Boolean = _
 // var enableChngProjPeriodStatus: Boolean = _
  var enableCopyProjStatus: Boolean = _
  var enableDelProjStatus: Boolean = _
  var enableProjArtStatus: Boolean = true
  var isRefreshEnable:Boolean=true

  val getCurrentStatus = ms.operation.getCurrentStatus

  /** To set button panel according to order status*/
  setButtonStatus(getCurrentStatus._1,getCurrentStatus._2)

  val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Project refresh triggered")
    ms.removeMsg(target)
    ms.operation.doRefresh(target,true)
  }

  val doNewFunc = (target: AjaxRequestTarget) => {
    log.debug("Project New triggered")
    ms.operation.doAddNewProject(target)
  }

  val doEditProjFunc = (target: AjaxRequestTarget) => {
    log.debug("Project Edit triggered")
    ms.operation.doEditProject(target)
  }

 /* val doChngProjPeridFunc = (target: AjaxRequestTarget) => {
    log.debug("Project Change Period triggered")
    operation.doChangePeriod(target)
  }*/

  val doCopyProjFunc = (target: AjaxRequestTarget) => {
    log.debug("Project Copy triggered")
     ms.operation.doCopyProject(target)
  }

  val doDelProjFunc = (target: AjaxRequestTarget) => {
    log.debug("Project Delete triggered")
     ms.operation.doDeleteProject(target)
  }
  val doProjArtFunc = (target: AjaxRequestTarget) => {
    log.debug("Project Article screen navigation triggered")
     ms.operation.goToProjectArt(target)
  }
  /*
  val doselectPro = (target: AjaxRequestTarget) => {
    log.debug(" back to Report screen button triggered")
    ms.removeMsg(target)
    operation.callReportScreen()
  }*/

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  var newProjDisable = MSAjaxLink("newProjDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "New Assortment")(MSCompSettings(() => !enableSaveStatus, () => false))
  var newProj = MSAjaxLink("newProj", doNewFunc, doErrorFunc, wmc, toolTip = "New Assortment")(MSCompSettings(() => enableSaveStatus, () => enableSaveStatus))

  var editProjDisable = MSAjaxLink("editProjDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Edit")(MSCompSettings(() => !enableEditProjStatus, () => false))
  var editProj = MSAjaxLink("editProj", doEditProjFunc, doErrorFunc, wmc, toolTip = "Edit")(MSCompSettings(() => enableEditProjStatus, () => enableEditProjStatus))

//  var chngProjPeriodDisable = MSAjaxLink("chngProjPeriodDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Change Period")(MSCompSettings(() => !enableChngProjPeriodStatus, () => false))
//  var chngProjPeriod = MSAjaxLink("chngProjPeriod", doChngProjPeridFunc, doErrorFunc, wmc, toolTip = "Change Period")(MSCompSettings(() => enableChngProjPeriodStatus, () => enableChngProjPeriodStatus))

  var copyProjDisable = MSAjaxLink("copyProjDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Copy")(MSCompSettings(() => !enableCopyProjStatus, () => false))
  var copyProj = MSAjaxLink("copyProj", doCopyProjFunc, doErrorFunc, wmc, toolTip = "Copy")(MSCompSettings(() => enableCopyProjStatus, () => enableCopyProjStatus))

  var deleteProjDisable = MSAjaxLink("deleteProjDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Delete")(MSCompSettings(() => !enableDelProjStatus, () => false))
  val deleteProjASettings = MSAjaxSettings(ConfirmationListener(ms, "deleteConfirmation"), MSCompSettings(() => enableDelProjStatus, () => enableDelProjStatus))
  val deleteProj = MSAjaxLink("deleteProj", doDelProjFunc, doErrorFunc, wmc,"Delete")(deleteProjASettings)
//  var deleteProj = MSAjaxLink("deleteProj", doDelProjFunc, doErrorFunc, wmc, msg = "Do you really want to delete the Assortment?", toolTip = "Delete")(MSCompSettings(() => enableDelProjStatus, () => enableDelProjStatus))
  
  var projArt = MSAjaxLink("projArt", doProjArtFunc, doErrorFunc, wmc, toolTip = "Assortment Article")(MSCompSettings(() => enableProjArtStatus, () => enableProjArtStatus))

  var refresh = MSAjaxLink("refresh", doRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => isRefreshEnable, () => isRefreshEnable))
  var refreshDisable = MSAjaxLink("refreshDisable", doRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => !isRefreshEnable, () => false))
  
 // var backToAA = MSAjaxLink("ok", doselectPro, doErrorFunc, wmc, toolTip = "Back to Reports")(MSCompSettings(() => isSelProVisibile, () => isSelProVisibile, () => isSelProVisibile))
 
  /** Set markup ids to the components */
  newProjDisable.setOutputMarkupId(true)
  newProj.setOutputMarkupId(true)
  editProjDisable.setOutputMarkupId(true)
  editProj.setOutputMarkupId(true)
 // chngProjPeriodDisable.setOutputMarkupId(true)
 // chngProjPeriod.setOutputMarkupId(true)
  copyProjDisable.setOutputMarkupId(true)
  copyProj.setOutputMarkupId(true)
  deleteProjDisable.setOutputMarkupId(true)
  deleteProj.setOutputMarkupId(true)
  projArt.setOutputMarkupId(true)
  refresh.setOutputMarkupId(true)
  
 /* *//** to Enable or Disable backToAA button *//*
  def setSelProVisible(isSelProVisibile: Boolean) = {
    this.isSelProVisibile = isSelProVisibile
  } //end of setAAVisible
*/
  /** Function to set enable/disable status for a button depending on the order status */
  def setButtonStatus(status:String,validUntil:Date= new Date): Unit = {
    log.debug("Project setButtonStatus called ...")
    status match {

      case NEW => {
        enableSaveStatus = false
        enableEditProjStatus = true;  enableCopyProjStatus = false; enableDelProjStatus = false
      }
      case OPEN => {
        enableSaveStatus = false;  enableEditProjStatus = true
       enableCopyProjStatus = false; enableDelProjStatus = false 
        
      }

      case INWORK => {
        enableSaveStatus = true;enableEditProjStatus = true; 
         enableCopyProjStatus = true; enableDelProjStatus = false
      }
      case CLOSED => {
        enableSaveStatus = true; enableEditProjStatus = false
        enableCopyProjStatus = true; enableDelProjStatus = false
      }
      case IN_PREPARATION => {
        enableSaveStatus = true; enableEditProjStatus = true
        enableCopyProjStatus = true; enableDelProjStatus = true
      }
      case NONE => {
        enableSaveStatus = true; enableEditProjStatus = false
        enableCopyProjStatus = false; enableDelProjStatus = false
        enableProjArtStatus = false
      }
      
      case _ => {
        enableSaveStatus = false; enableEditProjStatus = false
        enableCopyProjStatus = false; enableDelProjStatus = false
        enableProjArtStatus = false
      }
    } //end of match
    if (validUntil != null && validUntil.compareTo(DateUtil.infiniteUtilDate) >= 0) enableCopyProjStatus = false
    if(ms.isFrmReportScreen()){
       enableSaveStatus = false
        enableEditProjStatus = false; enableProjArtStatus=false
        enableCopyProjStatus = false; enableDelProjStatus = false;isRefreshEnable = false
    }
    /* user roles implementation*/
    if (!ms.isFullAccess) {
      enableSaveStatus = false;enableEditProjStatus = false
      enableCopyProjStatus = false; enableDelProjStatus = false
    }
  } //end of setButtonStatus 

}//end of class.