package net.metrosystems.ufm.project.entity

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.project.ProjectScreen
import scala.collection.mutable.HashMap
import java.util.Date
import net.metrosystems.ufm.projectarticle.ProjectArtScreen
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.DateUtil.{getLogTime, getLogDuration}

@serializable
class ProjectOperations(ms: ProjectScreen) {

  /**
   * updates project panel
   * called when save button is clicked on button panel
   */

  def doRefresh(target: AjaxRequestTarget, isRefresh: Boolean = false, isEdit: Boolean = false) = {
    log.debug("Project doRefresh() called......")
       log.info("Start: Project doRefresh clicked"); val startTime = getLogTime
    val lstBfrClear = ms.lbProjectList.size
    ms.lbProjectList.clear()
    //update with database data.
    ms.lbProjectList.++=(ms.getprojectGlue.getprojectEntities())
    val lstAftrClear = ms.lbProjectList.size
    target.add(ms.buttonPanel.wmc)
    if (!ms.lbProjectList.isEmpty && ms.ordPanel != null) {
      log.debug("proName : " + ms.selFLEnty.proName)
      ms.ordPanel.proList = Nil
      ms.ordPanel.proList.++=(ms.lbProjectList)
      /** Update the Project panel before that apply sorting*/
      ms.ordPanel.sortingEntities
      if (isRefresh) ms.ordPanel.callAfterRefresh
      if (isEdit) ms.ordPanel.doInitialize
      target.add(ms.ordPanel.mainwmc)
      ms.ordPanel.proListPager.getPageable().setCurrentPage(ms.ordPanel.setProjectPage())
      ms.buttonPanel.setButtonStatus(ms.ordPanel.selectedRow.status, ms.ordPanel.selectedRow.validUntil)
      target.add(ms.btnPanel.wmc)
      
	  log.info("End: Project doRefresh clicked" + getLogDuration(startTime)) 
    }
       
    else if(lstBfrClear != lstAftrClear){
      log.info("submitparameter In Assortment Overview Refresh functionality " +  ms.pageParameters)
      ms.setResponsePage(classOf[ProjectScreen], ms.pageParameters)
    }
  } //end of doRefresh

  /** Responds to the button panel NEW button action */
  def doAddNewProject(target: AjaxRequestTarget): Unit = {
    log.debug("doAddNewProject() called......")
    log.info("Start: Project Add New Project  clicked"); val startTime = getLogTime
    ms.removeMsg(target)
    try {
      val result = ms.callSelProject(target, ms.MODE_NEW)
      log.info("End: Project Add New Project clicked" + getLogDuration(startTime))
    }
      
    catch {
      case e: Exception => {
        log.error(" doAddNewProject()  failed " ,e)
        ms.showErrorMsg("Add NewProject Operation Aborted ", target)
      }
    }
  } //end of doAddNewProject

  /** Responds to the button panel EDIT button action */
  def doEditProject(target: AjaxRequestTarget): Unit = {
    log.debug("doEditProject() called......")
    ms.removeMsg(target)
    if (ms.ordPanel.selectedRow != null) {
      try {
        log.debug("doEditProject() called for " + ms.ordPanel.selectedRow.proName + " assortment")
            log.info("Start: Project Edit Project  clicked"); val startTime = getLogTime
        val result = ms.callSelProject(target, ms.MODE_EDIT)
          log.info("End: Project Edit Add  Project clicked" + getLogDuration(startTime))
      } catch {
        case e: Exception => {
          log.error(" doEditProject() failed " ,e)
          ms.showErrorMsg("EditProject Operation Aborted " + e, target)
        }
      }
    } else ms.showInfoMsg(ms.getKeyVal("ProjectSelMandtory"), target)
  } //end of doEditProject

  /* */
  /** Responds to the button panel ChangePeriod button action */ /*
  def doChangePeriod(target: AjaxRequestTarget): Unit = {
    log.info("doChangePeriod() called......")
    ms.removeMsg(target)
    if (ms.ordPanel.selectedRow != null) {
      try {
        log.debug("doChangePeriod() called for " + ms.ordPanel.selectedRow.proName + " assortment")
        val result = ms.ordPanel.callSelProject(target, ms.MODE_CHNG_PER)
      } catch {
        case e: Exception => {
          log.debug(" doChangePeriod() failed " ,e)
          ms.showErrorMsg("ChangePeriod Operation Aborted " + e, target)
        }
      }
    } else ms.showInfoMsg(ms.getKeyVal("ProjectSelMandtory"), target)
  } //end of doChangePeriod
*/
  /** Responds to the button panel Copy button action */
  def doCopyProject(target: AjaxRequestTarget): Unit = {
    log.debug("doCopyProject() called ... ")
     log.info("Start: Project Copy Project  clicked"); val startTime = getLogTime
    ms.removeMsg(target)
    if (ms.ordPanel.selectedRow != null) {
      try {
        log.debug("doCopyProject() called for " + ms.ordPanel.selectedRow.proName + " assortment")
        val result = ms.callSelProject(target, ms.MODE_COPY)
          log.info("End: Project Copy Project clicked" + getLogDuration(startTime))
      } catch {
        case e: Exception => {
          log.error(" doCopyProject() failed " ,e)
          ms.showErrorMsg("Copy project Operation Aborted " + e, target)
        }
      }
    } else ms.showInfoMsg(ms.getKeyVal("ProjectSelMandtory"), target)
  } //end of doCopyProject

  /** Responds to the button panel Delete button action */
  def doDeleteProject(target: AjaxRequestTarget): Unit = {
    log.debug("doDeleteProject() called ... ")
     log.info("Start: Project Delete Project  clicked"); val startTime = getLogTime

    ms.removeMsg(target)
    val entity = ms.ordPanel.selectedRow
    var res = 0
    if (entity != null) {
      try {
        log.debug("doDeleteProject() called for " + entity.proName + " assortment")
        var infoMsg = new StringBuffer()
        res = ms.getprojectGlue.deleteProject(entity.proId)
        res match {
          case 1 => {
            ms.session.capture.put(ms.session.sel_assortment, "")
            val param = HashMap("proName" -> entity.proName)
            infoMsg.append(ms.getKeyValue("proDel", param))
            ms.showInfoMsg(infoMsg.toString(), target) 
            doRefresh(target, true)
          } //success
          case 0 => { ms.showInfoMsg("Selected Project is not deleted", target) } //info for no delete
          case -1 => { ms.showErrorMsg("Delete Project Operation Failed ", target) } // not delete
          case _ => { log.error("No Matching condition returns " + res) }
        }
            log.info("End: Project Delete Project clicked" + getLogDuration(startTime))
      } catch {
        case e: Exception => {
          log.error(" doDeleteProject() export failed " ,e)
          ms.showErrorMsg("Delete Project Operation Aborted ", target)
        }
      }
    } else ms.showInfoMsg(ms.getKeyVal("ProjectSelMandtory"), target)
  } //end of doDeleteProject

  /** Responds to the button panel AA button action */
  def goToProjectArt(target: AjaxRequestTarget): Unit = {
    log.debug("goToProjectArt() called... ")
    log.info("Start: Project Response to the Panel Article"); val startTime = getLogTime
    ms.removeMsg(target)
    val entity = ms.ordPanel.selectedRow
    if (entity != null) {
      log.debug("goToProjectArt() called for " + entity.proName + " assortment")
      var submitParameters: PageParameters = new PageParameters
      submitParameters.set("paramPuar", entity.puar)
      submitParameters.set("paramProName", entity.proName)
      submitParameters.set("paramProId", entity.proId)
      submitParameters.set("isFromPoject", "true")
      //To differentiate whether it is from main screen or from filter 
      log.info("submitparameter for Project article: " + submitParameters)
      ms.setResponsePage(classOf[ProjectArtScreen],  ms.pageParameters.mergeWith(submitParameters))
      log.info("End: Project Response to the Panel Article" + getLogDuration(startTime))
    } else ms.showInfoMsg(ms.getKeyVal("ProjectSelMandtory"), target)
  } //end of doNewProjArt

  /** Responds to the button panel Back to Reports button action */
  def callReportScreen() = {
    log.debug("callReportScreen() called ... ")
    log.info("Start: Project Report Screen"); val startTime = getLogTime
    if (ms.ordPanel.selectedRow != null) {
      val appUrl = ms.session.appURL
      val legacyUrl = appUrl.substring(0, appUrl.indexOf("/new"))
      val menu = "call_report_creation"
      val url = legacyUrl + "/new.do?menu=" + menu + "&locale=" + ms.session.getLocale().toString()
      log.debug("calling Suppl Communication with following URL: " + url)
      ms.getRequestCycle().scheduleRequestHandlerAfterCurrent(new RedirectRequestHandler(url))
    log.info("End: Project Report Scree" + getLogDuration(startTime))
    } else ms.showMsg(ms.getKeyVal("ProjectSelMandtory"), "info")
  }

   /** Responds to the button panel Export button action */
  def doExportProject(target: AjaxRequestTarget): Unit = {
    log.debug("doExportProject() called ... ")
     log.info("Start: Export Project clicked"); val startTime = getLogTime
    ms.removeMsg(target)
    val entity = ms.ordPanel.selectedRow
    var res = 0
    if (entity != null) {
      try {
        log.debug("doExportProject() called for " + entity.proName + " assortment")
        res = ms.getprojectGlue.exportProject(entity.proId)
        res match {
          case 1 => {
            ms.showInfoMsg(ms.getKeyVal("project_export_done"), target); doRefresh(target, false, true)
          } //success
          case 0 => { ms.showInfoMsg("Selected Project is not Exported", target) } //info for no delete
          case -1 => { ms.showErrorMsg("Export Project Operation Failed ", target) } // not delete
          case _ => { log.error("No Matching condition returns " + res) }
        }
            log.info("End: Export Project clicked" + getLogDuration(startTime))
      } catch {
        case e: Exception => {
          log.error(" doExportProject() export failed " ,e)
          ms.showErrorMsg("Export Project Operation Aborted ", target)
        }
      }
    } else ms.showInfoMsg(ms.getKeyVal("ProjectSelMandtory"), target)
  } //end of doExportProject

  /**check the project status*/
  def getCurrentStatus: (String, Date) = ms.validate.getCurrentStatus(ms.lbProjectList)

}//end class