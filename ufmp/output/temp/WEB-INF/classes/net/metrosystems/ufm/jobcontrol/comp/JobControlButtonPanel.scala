package net.metrosystems.ufm.jobcontrol.comp


import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.ufm.jobcontrol.JobControlScreen
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.AttributeModifier
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel

class JobControlButtonPanel(id: String, mainPage: JobControlScreen) extends MSSaveCancelButtonPanel(id) {
  val btnPanelForm = new Form("JobControlButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)
  var enableStatus = false
  val wmc = new WebMarkupContainer("buttonwmc")
  wmc.setOutputMarkupId(true)
  btnPanelForm.add(wmc)

  //***************************************
  // Adding buttons to the button Panel
  //***************************************

  // adding switch to job config disabled button
  //  	val configurebtnDisableSet = MSCompSettings(()=>{!mainPage.getShowJobConfigView}) 
  //    var configurebtnDisable = MSAjaxLink("configurebtnDisable",
  //        (target: AjaxRequestTarget)=>{},
  //        (target: AjaxRequestTarget)=>{log.error("configurebtnDisable: error")}) (configurebtnDisableSet)
  //	configurebtnDisable.setOutputMarkupId(true)
  //	wmc.add(configurebtnDisable)

  // adding switch to job config enabled button
  val configurebtnSet = if (mainPage.jobControlScreenUserRole == UserRole.FULLACCESS) {
    MSCompSettings(() => { !mainPage.getShowJobConfigView })
  } else {
    MSCompSettings(() => { false })
  }

  var configurebtn = MSAjaxLink("configurebtn",
    (target: AjaxRequestTarget) => { 
    	mainPage.setShowJobConfigView(!mainPage.getShowJobConfigView); 
    	mainPage.setShowJobStatusView(!mainPage.getShowJobStatusView); 
    	target.add(mainPage.jobBlock); 
    	target.add(wmc); 
    	target.add(mainPage.feedbackPanel) 
	},
    (target: AjaxRequestTarget) => { log.error("configurebtn: error") })(configurebtnSet)
  configurebtn.setOutputMarkupId(true)
  configurebtn.add(new AttributeModifier("title", mainPage.getKeyVal("JobControlScreenButtonPanel_switchToControlViewButton")))
  wmc.add(configurebtn)

  // adding switch to job status disabledbutton
  // 	val jobstatusbtnDisableSet = MSCompSettings(()=>{!mainPage.getShowJobStatusView}) 
  //    var jobstatusbtnDisable = MSAjaxLink("jobstatusbtnDisable",
  //        (target: AjaxRequestTarget)=>{},
  //        (target: AjaxRequestTarget)=>{log.error("jobstatusbtnDisable: error")}) (jobstatusbtnDisableSet)
  //	jobstatusbtnDisable.setOutputMarkupId(true)
  //	wmc.add(jobstatusbtnDisable)

  // adding switch to job status enabled button
  val jobstatusbtnSet = MSCompSettings(() => { !mainPage.getShowJobStatusView })
  var jobstatusbtn = MSAjaxLink("jobstatusbtn",
    (target: AjaxRequestTarget) => { 
    	mainPage.setShowJobStatusView(!mainPage.getShowJobStatusView); 
    	mainPage.setShowJobConfigView(!mainPage.getShowJobConfigView);
    	// 	QC 26180
    	mainPage.refreshJobStatusPanel()
    	target.add(mainPage.jobBlock); 
    	target.add(wmc); 
    	target.add(mainPage.feedbackPanel) 
	},
    (target: AjaxRequestTarget) => { log.error("jobstatusbtn: error") })(jobstatusbtnSet)
  jobstatusbtn.setOutputMarkupId(true)
  jobstatusbtn.add(new AttributeModifier("title", mainPage.getKeyVal("JobControlScreenButtonPanel_switchToStatusViewButton")))
  wmc.add(jobstatusbtn)

  /** Adding save button to the button Panel */
	
	val btnSaveDisableOnClick = (target: AjaxRequestTarget) => {}
	var btnSaveDisable = MSAjaxLink("okbtnDisable", btnSaveDisableOnClick, wmc)(MSCompSettings(() => !enableStatus, () => false))
  btnSaveDisable.setOutputMarkupId(true)

  
  /** Adding save button to the button Panel */
	val btnSaveOnClick = (target: AjaxRequestTarget) => {
      log.debug("This is button panel ok click ")
      mainPage.onSaveClick(target)
    }
  	val btnSave = MSAjaxLink("okbtn", btnSaveOnClick, wmc)(MSCompSettings(() => enableStatus, () => enableStatus && mainPage.isAdminUser)) 
  btnSave.setOutputMarkupId(true)
  btnSave.add(new AttributeModifier("title", mainPage.getKeyVal("JobControlScreenButtonPanel_saveButton")))
override  def buttonSave = {
    if (btnSave.isEnabled()) btnSave else  btnSaveDisable
  }

	
  

  // adding handling of disabled refresh button
  val refreshbtnDisableSet = MSCompSettings(() => { !mainPage.isRefreshVisible })
  var refreshbtnDisable = MSAjaxLink("refreshbtnDisable",
    (target: AjaxRequestTarget) => {},
    (target: AjaxRequestTarget) => { log.error("refreshbtnDisable: error") })(refreshbtnDisableSet)
  refreshbtnDisable.setOutputMarkupId(true)
  wmc.add(refreshbtnDisable)

  
  // adding handling of enabled refresh button
  val refreshbtnSet = MSCompSettings(() => { mainPage.isRefreshVisible }) // if Job Status Screen is shown always have the refresh button enabled.
  var refreshbtn = MSAjaxLink("refreshbtn",
    (target: AjaxRequestTarget) => {
      target.add(mainPage.feedbackPanel)
      mainPage.onRefreshClick(target)
    },
    (target: AjaxRequestTarget) => {
      target.add(mainPage.feedbackPanel)
      log.error("refreshbtn: data refresh error")
    })(refreshbtnSet)
  refreshbtn.setOutputMarkupId(true)
  refreshbtn.add(new AttributeModifier("title", mainPage.getKeyVal("JobControlScreenButtonPanel_refreshButton")))
  wmc.add(refreshbtn)

  
  /* To enable/disable the save button */
  def setBtnEnabled(isEnabled: Boolean, target: AjaxRequestTarget) = {
    this.enableStatus = isEnabled
    target.add(wmc)
  } //end of setSaveEnabled

  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  AjaxFormValidatingBehavior.addToAllFormComponents(btnPanelForm, "onblur");
}//end of JobControlButtonPanel


