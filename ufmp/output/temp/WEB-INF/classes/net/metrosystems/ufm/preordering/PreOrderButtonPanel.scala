package net.metrosystems.ufm.preordering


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
class PreOrderButtonPanel(id: String, ms: PreOrderingScreen) extends MSButtonPanel(id) {

  /** Button form */
  val btnPanelForm = new Form("ProjectBtnForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)
  def toolTip=if(ms.showArtView) ms.getKeyVal("newArticle") else  ms.getKeyVal("newPreOrder")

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
  var enableCopyProjStatus: Boolean = _
  var enableDelProjStatus: Boolean = _
  var enableProjArtStatus: Boolean = true
  var isRefreshEnable:Boolean=true
  var isPublishEnable:Boolean= _
  var enableAddProjStatus:Boolean= _
  var enableExportStatus: Boolean = true



  /** To set button panel according to order status*/
 

  val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Project refresh triggered")
     if(ms.showArtView){
        ms.removeMsg(target)
         ms.doArtRefresh(target)
      }else{
   ms.removeMsg(target)
    ms.doRefresh(target)
      }
  }

  val doNewFunc = (target: AjaxRequestTarget) => {
    log.debug("Project New triggered")
    if(ms.showArtView)
      ms.callModalPanel(target)
    else
   ms.operation.doAddNewProject(target)
  }

  val doSaveProjFunc = (target: AjaxRequestTarget) => {
    log.debug("doSaveProjFunc triggered")
      if(ms.showArtView){
        ms.operation.doAddNewArticles(target)
         ms.doArtRefresh(target)//operation.doRefreshProject(target)
      }else{
    ms.operation.doSaveProject(target)
     ms.doRefresh(target)//operation.doRefreshProject(target)
      }
  }


  val dopublishProjFunc = (target: AjaxRequestTarget) => {
    log.debug("doPublishProOrderss triggered")
      if(ms.showArtView){
         ms.operation.doAddNewArticles(target)
          ms.operation.doPublishProOrderss(target)
         ms.doArtRefresh(target)//operation.doRefreshProject(target)
        
      }else{
    ms.operation.doSaveProject(target)
    ms.operation.doPublishProOrderss(target)
    doRefreshFunc(target)
      }
    
  }

  val doDelProjFunc = (target: AjaxRequestTarget) => {
    log.debug("doDelProj Edit triggered")
      if(ms.showArtView){
        ms.operation.doDeleteArticles(target)
         ms.doArtRefresh(target)
      }else{
    log.debug("Project Delete triggered")
   ms.operation.doDeleteProject(target)
    ms.doRefresh(target)
      }
   
  }
  val doProjArtFunc = (target: AjaxRequestTarget) => {
    log.debug("Project Article screen navigation triggered")
  }
  
  val doselectPro = (target: AjaxRequestTarget) => {
    log.debug(" back to PreOrder  screen button triggered")
     ms.showArtView=false
        ms.showData=true
        ms.doRefresh(target)
        ms.img.setVisible(false)
      target.add(ms.showDataWmc)
      target.add(ms.stWmc)
      target.add(this)
    ms.removeMsg(target)
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  var newProjDisable = MSAjaxLink("newProjDisable", doDisableFunc, doErrorFunc, wmc, toolTip = toolTip)(MSCompSettings(() => (!enableAddProjStatus && !ms.showArtView), () => false))
  var newProj = MSAjaxLink("newProj", doNewFunc, doErrorFunc, wmc, toolTip = toolTip)(MSCompSettings(() => (enableAddProjStatus && !ms.showArtView), () => true))

  var saveProjDisable = MSAjaxLink("editProjDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Save")(MSCompSettings(() => !enableEditProjStatus, () => false))
  var saveProj = MSAjaxLink("editProj", doSaveProjFunc, doErrorFunc, wmc, toolTip = "Save")(MSCompSettings(() => enableEditProjStatus, () => enableEditProjStatus))

  var publishProjDisable = MSAjaxLink("publish_disabled", doDisableFunc, doErrorFunc, wmc, toolTip = "Publish")(MSCompSettings(() => !(isPublishEnable), () => false))
   val publishProjASettings = MSAjaxSettings(ConfirmationListener(ms, "publishConfirmation"), MSCompSettings(() => isPublishEnable, () => isPublishEnable))
  var publishProj = MSAjaxLink("publish", dopublishProjFunc, doErrorFunc, wmc, toolTip = "Publish")(publishProjASettings)

  var deleteProjDisable = MSAjaxLink("deleteProjDisable", doDisableFunc, doErrorFunc, wmc, toolTip = "Delete")(MSCompSettings(() => !enableDelProjStatus, () => false))
  val deleteProjASettings = MSAjaxSettings(ConfirmationListener(ms, "deleteConfirmation"), MSCompSettings(() => enableDelProjStatus, () => enableDelProjStatus))
  val deleteProj = MSAjaxLink("deleteProj", doDelProjFunc, doErrorFunc, wmc,"Delete")(deleteProjASettings)

  var refresh = MSAjaxLink("refresh", doRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => isRefreshEnable, () => isRefreshEnable))
  var refreshDisable = MSAjaxLink("refreshDisable", doRefreshFunc, doErrorFunc, wmc, toolTip = "Refresh")(MSCompSettings(() => !isRefreshEnable, () => false))
  
  var backToAA = MSAjaxLink("ok", doselectPro, doErrorFunc, wmc, toolTip = "Back to PreOrders")(MSCompSettings(() => ms.showArtView, () => ms.showArtView, () => ms.showArtView))
    
  var newArtDisable = MSAjaxLink("newArtDisable", doDisableFunc, doErrorFunc, wmc, toolTip = ms.getKeyVal("newArticle"))(MSCompSettings(() =>  ms.showArtView && !enableAddProjStatus, () => false))
  var newArtProj = MSAjaxLink("newArt", doNewFunc, doErrorFunc, wmc, toolTip = ms.getKeyVal("newArticle"))(MSCompSettings(() => (enableAddProjStatus && ms.showArtView), () => true))
  
  
  /** Set markup ids to the components */
  newProjDisable.setOutputMarkupId(true)
  newProj.setOutputMarkupId(true)
  saveProjDisable.setOutputMarkupId(true)
  saveProj.setOutputMarkupId(true)
  publishProjDisable.setOutputMarkupId(true)
  publishProj.setOutputMarkupId(true)
  deleteProjDisable.setOutputMarkupId(true)
  deleteProj.setOutputMarkupId(true)
  refresh.setOutputMarkupId(true)
  newArtDisable.setOutputMarkupId(true)
 newArtProj.setOutputMarkupId(true)
 
  /** Function to set enable/disable status for a button depending on the order status */
  def setButtonStatus(status: String): Unit = {
    log.debug("PreOrder Ord setButtonStatus called ...")
    status match {

      case PUBLISH => {
        enableSaveStatus = false
        isRefreshEnable = false; 
        isPublishEnable = false;
        enableExportStatus = false
        enableEditProjStatus=false
        enableAddProjStatus =false
        enableDelProjStatus=false
      }
      case PREPARE => {
        enableSaveStatus = false;
        isRefreshEnable = true; 
        isPublishEnable = false;
        enableExportStatus = true
        enableEditProjStatus=false
        enableAddProjStatus =true
        enableDelProjStatus=false
      }
      
      case SELECT => {
        enableSaveStatus = false
        isRefreshEnable = true; 
        isPublishEnable = true;
        enableExportStatus = false
        enableEditProjStatus=false
        enableAddProjStatus =true
        enableDelProjStatus=true
      }
      case ARTSELECT =>{
        enableSaveStatus = false
        isRefreshEnable = true; 
        isPublishEnable = false;
        enableExportStatus = false
        enableEditProjStatus=false
        enableAddProjStatus =true
        enableDelProjStatus=false
        
      }
      
      case EXPIRECAP => {
        enableSaveStatus = false
        isRefreshEnable = true; 
        isPublishEnable = false;
        enableExportStatus = false
        enableEditProjStatus=false
        enableAddProjStatus =true
        enableDelProjStatus=true
      }
      
      case _ => {
         enableSaveStatus = false
        isRefreshEnable = false; 
        isPublishEnable = false;
        enableExportStatus = false
        enableAddProjStatus =false
        enableDelProjStatus=false
      }
    } //end of match

    /* user roles implementation*/
    if (!ms.isFullAccess) {
      enableSaveStatus = false
        isRefreshEnable = false; 
        isPublishEnable = false;
        enableExportStatus = false
        enableAddProjStatus =false
        enableDelProjStatus=false
    }
  } //end of setButtonStatus

}//end of class.