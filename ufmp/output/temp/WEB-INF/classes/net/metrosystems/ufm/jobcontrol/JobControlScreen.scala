package net.metrosystems.ufm.jobcontrol


import scala.annotation.serializable
import scala.collection.JavaConversions.mutableMapAsJavaMap
import scala.collection.mutable.{HashMap, ListBuffer}
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.markup.html.tabs.{AbstractTab, ITab}
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.Model
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.{EmptyPanel, MSAjaxTabbedPanel}
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.jobcontrol.comp.{JobControlButtonPanel}
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.jobcontrol.comp.JobStatusPanel
import net.metrosystems.ufm.jobcontrol.entity.JobStatusEntity
import java.text.SimpleDateFormat
import java.util.Date
import net.metrosystems.ufm.jobcontrol.comp.JobConfigPanel
import net.metrosystems.ufm.jobcontrol.comp.JobParamPanel
import net.metrosystems.ufm.jobcontrol.entity.JobStatusGlue
import net.metrosystems.ufm.jobcontrol.entity.JobConfigEntity
import net.metrosystems.ufm.jobcontrol.entity.JobConfigGlue
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.jobcontrol.entity.JobParamEntity
import net.metrosystems.ufm.jobcontrol.entity.JobDefinitionGlue
import net.metrosystems.ufm.common.user.UserRole

@serializable
class JobControlScreen extends RootWebpage {
  
	log.debug("====== Creating JobControl ========")
	setOutputMarkupId(true)
  
	def yellowPanel = new EmptyPanel("yellowPanel")
	//def pageCaption: String = { "Job Control" };
	def pageCaption: String = getKeyVal("menu_job_control")
	def content(): String = {"Job Control" };
	def buttonPanel = getButtonPanel
	val rtSession = getSession().asInstanceOf[RootSession]
	var selectedPanel:Panel = null
	var btnPanel:JobControlButtonPanel = null
	
	
	// visibility(enabled) status of refresh button
	var isRefreshVisible = true // initially Job Status View is shown and there refresh shall always be visible(enabled) 
	
	// status attributes which view shall be shown. 
	var showJobConfigView = false	
	var showJobStatusView = true // when calling the screen for the first time the job status view shall be visible

	val jobControlScreenUserRole = getJobControlScreenUserRole()
	
   /**
   * To know whether the logged in user capable of read and write operations or only read or no access
   * In no access case we should not give the menu item itself.
   */
 def getJobControlScreenUserRole() = {
    var lbUsrRoles: ListBuffer[Int] = new ListBuffer()
    var usrRole = UserRole.READ
    try {
      val optUsrEnty = getSession().asInstanceOf[RootSession].userRoles
      optUsrEnty.foreach(ue => lbUsrRoles.append(ue.funcID))
      if (lbUsrRoles.contains(UserRole.ADMIN) || lbUsrRoles.contains(UserRole.SC) || lbUsrRoles.contains(UserRole.CM)) {
        usrRole = UserRole.FULLACCESS
      } else if (lbUsrRoles.contains(UserRole.READ)) {
        usrRole = UserRole.READ
      } else if (lbUsrRoles.contains(UserRole.STORE) || lbUsrRoles.contains(UserRole.STORE2)) {
        usrRole = UserRole.NOACCESS
      }
    } catch {
      case e: Throwable => log.error("getJobControlScreenUserRole operation is failed:" ,e)
    } finally { log.info("getJobControlScreenUserRole status:" + usrRole) }

    usrRole
  } //end of getJobControlScreenUserRole

	
	
	def getShowJobConfigView(): Boolean = {showJobConfigView}
	def setShowJobConfigView(_showJobConfigView: Boolean) = {showJobConfigView = _showJobConfigView}
	def getShowJobStatusView(): Boolean = {showJobStatusView}
	def setShowJobStatusView(_showJobStatusView: Boolean) = {showJobStatusView = _showJobStatusView}
	
	// disabling the save button
	def disableSaveButton (target: AjaxRequestTarget) = {
		buttonPanel.setBtnEnabled(false,target)
		target add buttonPanel
	}
 

	
	// To know whether the logged in user is admin user or not.
	val isAdminUser = rtSession.isAdminUser

	// Variables which will be used in onConfigure 
	var isJobBlockVisible = true
	
	val jobControlForm = new Form("jobControlForm")
	this add (jobControlForm)
	jobControlForm.setOutputMarkupId(true)

	
    // creating the DIV Blocks
	val jobBlock = new WebMarkupContainer("jobBlock") {
		override protected def onConfigure() = {
			setVisibilityAllowed(isJobBlockVisible)
		}
	} //end of jobStatusBlock wmc def   
	jobBlock.setOutputMarkupId(true)
	jobBlock.setOutputMarkupPlaceholderTag(true)
	jobControlForm add jobBlock

	// TESTDATA!!! TESTDATA!!! TESTDATA!!! TESTDATA!!! TESTDATA!!!
//	var lbResultMaster = new ListBuffer[JobStatusEntity]()
//	val dateFormat = new SimpleDateFormat("dd.MM.yyyy");
//	val date = dateFormat.parse("01.01.2001");
//	lbResultMaster.append(new JobStatusEntity(1,1,1,"Test","09:00", true, true, true, true, true, true, true, date, date, 0, null))
//	lbResultMaster.append(new JobStatusEntity(1,1,1,"Just a Test","10:00", true, true, true, true, true, true, true, date, date, 0, null))
//	var masterJobStatusList = lbResultMaster.toList
	
	
//	var lbResultMaster = new ListBuffer[JobConfigEntity]()
//	val dateFormat = new SimpleDateFormat("dd.MM.yyyy");
//	val date = dateFormat.parse("01.01.2001");
//	lbResultMaster.append(new JobConfigEntity(1,1,"Test","09:00", true, true, true, true, true, true, true, "", "", true, ""))
//	lbResultMaster.append(new JobConfigEntity(1,1,"Test","10:00", true, true, true, true, true, true, true, "", "", true, ""))
//	var masterJobConfigList = lbResultMaster.toList

	
//	var lbResultMaster = new ListBuffer[JobParamEntity]()
//	val dateFormat = new SimpleDateFormat("dd.MM.yyyy");
//	val date = dateFormat.parse("01.01.2001");
//	lbResultMaster.append(new JobParamEntity(1,1,"NumberName","N", 10,null,null,""))
//	lbResultMaster.append(new JobParamEntity(1,1,"CharName","C", 0,"CHARVALUE",null,""))
//	lbResultMaster.append(new JobParamEntity(1,1,"DateName","D", 0,null,date,""))
//	
//	var masterJobParamList = lbResultMaster.toList

	
	// TESTDATA!!! END

	// get access to the glue for the Job Status View
	val jobStatusGlue = new JobStatusGlue() 

	// loading data for Job Status View
	def loadJobStatusViewData() : List[JobStatusEntity] = {
		jobStatusGlue.loadAll
	}

	// get access to the glue for the Job Config View
	val jobConfigGlue = new JobConfigGlue() 

	// loading data for Job Config View
	def loadJobConfigViewData() : List[JobConfigEntity] = {
		jobConfigGlue.loadAll
	}

	val jobDefinitionGlue = new JobDefinitionGlue()
	
	
	/* Job Status table */
	val jobStatusPanel = new JobStatusPanel("jobStatusPanel", loadJobStatusViewData, this)
	jobBlock add jobStatusPanel

	/* Job Config table */
	val jobConfigPanel = new JobConfigPanel("jobConfigPanel", loadJobConfigViewData, this)
	jobBlock add jobConfigPanel

	/* Job Parameter table */
	val jobParamPanel = new JobParamPanel("jobParamPanel", if ((loadJobConfigViewData != null) && !(loadJobConfigViewData.isEmpty)) {loadJobConfigViewData.head.paramList} else null, this)
	jobBlock add jobParamPanel

	/**
	 *  To make the button panel call singleton 
	 */
	def getButtonPanel(): JobControlButtonPanel = {
		if(btnPanel == null) { btnPanel = new JobControlButtonPanel("buttonPanel", this) } 
		btnPanel
	}

	/**
	 * To get the JobControl page object.
	 */
	def getJobControl = this
	
	/**
	 * To respond on button panel save button
	 */
	def onSaveClick(target: AjaxRequestTarget) {	
	  if (showJobConfigView) {
	    jobConfigGlue.save(jobConfigPanel.getAllChangedEntities())
	    showInfoMsg(getKeyVal("masterData.jobControl.buttonPanel.save.success") , target)
	    
	  }
	  disableSaveButton(target)
	  }//end of save click
  
	/**
	 * To respond on button panel refresh button
	 */
	def onRefreshClick(target: AjaxRequestTarget) {	
      jobStatusPanel.refreshStatusView(loadJobStatusViewData())
      jobConfigPanel.refreshConfigView(loadJobConfigViewData())
      target.add(jobControlForm)
  	  // set the save button back to disabled
  	  disableSaveButton(target)  	  
	}//end of refresh click.

	//	QC 26180
	def refreshJobStatusPanel() {	
      jobStatusPanel.refreshStatusView(loadJobStatusViewData())
	}
	
	/**
	 * To do the initial operations of a page
	 */
	override def onInitialize() {
	    log.trace("entering onInitialize()")
	    super.onInitialize()
	    this add jobControlForm
	    log.trace("leaving onInitialize()")    
	} //end of onInitialize

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    this.isJobBlockVisible = true
  } //end of setVisibilityStatus 	

	
	
}//end of JobControl

