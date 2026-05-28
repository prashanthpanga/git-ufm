package net.metrosystems.ufm.projectarticle.entity

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.project.ProjectScreen
import scala.collection.mutable.HashMap
import java.util.Date
import net.metrosystems.ufm.projectarticle.ProjectArtScreen
import net.metrosystems.base.util.StateChangeType
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.pricemaintenance.PMScreen
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.projectarticle.ProjectArtValidation
import net.metrosystems.base.util.DateUtil.{getLogTime, getLogDuration}
import scala.concurrent._
import ExecutionContext.Implicits.global
import scala.util.Success
import scala.util.Failure
@serializable
class ProjectArtOperations(ms: ProjectArtScreen) {

  /** Responds to the button panel Export button action */
  def doExportProject(target: AjaxRequestTarget): Unit = {
    log.debug("doExportProject() called......")
    ms.removeMsg(target)
    try {
         log.info("Start: ProjectArticle Export Project clicked"); val startTime = getLogTime
      val result = ms.getProjectArtGlue.exportToCB(ms.selFLEnty.proId, false)
      if (result._1.isEmpty) ms.showInfoMsg("Export to CB successfully processed.", target)
      else ms.validate.generateMsg(result._1, result._2, target)
       doRefresh(target)
      log.info("End:  ProjectArticle Export Project clicked" + getLogDuration(startTime)) 
    } catch {
      case e: Exception => {
        log.error(" doExportProject() failed " ,e)
        ms.showErrorMsg("Export project Operation Aborted ", target)
      }
    }
  } //end of doExportProject

  /** Responds to the button panel Refresh button action */
  def doRefresh(target: AjaxRequestTarget) = {
    log.debug("Project Article doRefresh() called......")
     log.info("Start: ProjectArticle Refresh clicked"); val startTime = getLogTime
   // val lstBe4Clear = ms.artPanel.masterList.size
    ms.lbProjectArtList.clear()
    //update with database data.
    ms.lbProjectArtList.++=(ms.getProjectArtGlue.getprojectArtEntities())
    val lstAftrClear = ms.lbProjectArtList.size
    if (!ms.lbProjectArtList.isEmpty) {
      ms.artPanel.masterList.clear()
      ms.artPanel.masterList.++=(ms.lbProjectArtList)
     val checkList =ms.artPanel.masterList.filter(_.isClosed == true )
     if(checkList.size == ms.artPanel.masterList.size) ms.artPanel.isHeadchecksel =true else ms.artPanel.isHeadchecksel =false
      ms.artPanel.masterList.foreach(_.isWriteMode_=(false))
      ms.artPanel.isAllSelected = false
      ms.artPanel.isEditable()
      target.add(ms.artPanel.mainwmc)
      ms.btnPanel.setButtonStatus("INWORK")
      target.add(ms.btnPanel.wmc)
    } else if(ms.artPanel != null && ms.artPanel.masterList.size > 0 && lstAftrClear == 0 ) {
      var submitParameters: PageParameters = new PageParameters
      submitParameters.set("paramPuar", ms.selFLEnty.puar)
      submitParameters.set("paramProName", ms.selFLEnty.proName)
      submitParameters.set("paramProId", ms.selFLEnty.proId)
      submitParameters.set("paramIbc", ms.selFLEnty.intradayType)
      submitParameters.set("isFromPoject", "true")
      //To differentiate whether it is from main screen or from filter 
      log.info("submitparameter In project article Refresh functionality if no article are availavle in Project " + submitParameters)
      ms.setResponsePage(classOf[ProjectArtScreen], submitParameters)
       log.info("End:  ProjectArticle Refresh clicked" + getLogDuration(startTime))
    }
  } //end of doRefresh

  /** Responds to the button panel Add Article button action */
  def doAddProArt(target: AjaxRequestTarget) = {
    log.debug("Project Article doAddProArt() called......")
    ms.removeMsg(target)
    try {
       log.info("Start: Add ProjectArticle then response to button action"); val startTime = getLogTime
      val result = ms.callModalPanel(target)
       log.info("End:  Add ProjectArticle then response to button action" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error("doAddProArt() operation failed...." ,e)
        ms.showErrorMsg("Add project Article Operation Aborted ", target)
      }
    }
  } //end of doAddProArt

  /** Responds to the button panel call PM button action */
  def doNewPriceMaintenance(target: AjaxRequestTarget): Unit = {
    log.debug("Project Article doNewPriceMaintenance() called......")
     log.info("Start: Add ProjectArticle New Price Maintaince"); val startTime = getLogTime
    ms.removeMsg(target)
    //val rtSession = ms.getSession().asInstanceOf[RootSession]
    val list = ms.artPanel.artList.filter(_.selected)
    val artnrs = new StringBuffer
    list.foreach(ele => {
      artnrs.append(ele.artNo + ",")
    })

    if (artnrs != null && artnrs.length > 0) {
      if (artnrs.length() > 1) artnrs.deleteCharAt(artnrs.length() - 1)
      var submitParameters: PageParameters = new PageParameters
      ms.session.capture.put(ms.session.pm_artNrs, artnrs)
      submitParameters.set("isAA", "true")
      submitParameters.set("eksg", ms.selFLEnty.puar)
      submitParameters.set("paramPuar", ms.selFLEnty.puar)
      submitParameters.set("paramProName", ms.selFLEnty.proName)
      submitParameters.set("paramProId", ms.selFLEnty.proId)
      submitParameters.set("paramIbc", ms.selFLEnty.intradayType)
      submitParameters.set("paramSgNr", ms.selFLEnty.sgNr)
      submitParameters.set("paramAaArtNos", ms.selFLEnty.artNos)
      submitParameters.set("paramAaArtDesc", ms.selFLEnty.artDesc)
      submitParameters.set("artnr", ms.artPanel.selectedRow.artNo)
      submitParameters.set("varnr", ms.artPanel.selectedRow.varNo)
      submitParameters.set("gebinr", ms.artPanel.selectedRow.gebiNo)
      submitParameters.set("isFromPoject", ms.isFromPoject)  

      //To differentiate whether it is from main screen or from filter 
      log.info("submitparameter for when navigates to Price maintenance: " + submitParameters)
      ms.setResponsePage(classOf[PMScreen], submitParameters)
       log.info("End:  Add ProjectArticle New Price Maintaince" + getLogDuration(startTime))
    }
  } //end of doNewPriceMaintenance

  /** Responds to the button panel reassign button action */
  def doReassignProArt(target: AjaxRequestTarget): Unit = {
    log.debug("Project Article doReassignProArt() called......")
    ms.removeMsg(target)
    try {
       log.info("Start:Reassigning Project Article"); val startTime = getLogTime
      val ressaignresult = ms.getProjectArtGlue.doReassign(ms.artPanel.selectedRow)
       log.info("End:  Reassigning Project Article" + getLogDuration(startTime))
      if (!ressaignresult._1.isEmpty) ms.validate.generateMsg(ressaignresult._1, ressaignresult._2, target)
      else doRefresh(target)
    } catch {
      case e: Exception => {
        log.error(" doReassignProArt() failed " ,e)
        ms.showErrorMsg("Reassign project Article  Operation Aborted ", target)
      }
    }
  } //end of doReassignProject

  /** Responds to the button panel Save button action */
  def doSaveProArt(target: AjaxRequestTarget): Unit = {
    log.debug("doSaveProArt() called......")
    ms.removeMsg(target)
    var artListToSave = ListBuffer[ProjectArtEntity]()
    try {
       log.info("Start:Save Project Article"); val startTime = getLogTime
      //artListToSave.++(ms.artPanel.masterList.filter(ele => (ele.getChangeType.equals(StateChangeType.ADD) | ele.getChangeType.equals(StateChangeType.UPDATE))))
      ms.artPanel.masterList.foreach(ele => {
        if ((ele.getChangeType.equals(StateChangeType.ADD) && ele.proArtId == 0) || ele.getChangeType.equals(StateChangeType.UPDATE))
          artListToSave.+=(ele)
      })

      val sbRes = ms.validate.isValidSave(artListToSave)
      if (sbRes == null) {
        val res = ms.getProjectArtGlue.saveProArtList(artListToSave)
        res._1 match {
          case 0 => ms.validate.generateMsg(res._2, res._3, target)
          case 1 => { ms.validate.generateMsg(res._2, res._3, target); doRefresh(target); ms.showInfoMsg("Successfully Saved/updated Project Artitlces.", target) }
          case -1 => { ms.showErrorMsg("Save  Project Operation Failed ", target) }
          case _ => { log.error("No Matching condition returns " + res) }
        }
      } else ms.showErrorMsg(sbRes.toString(), target)
      
           log.info("End:  Save Project Article" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error(" doSaveProArt() failed " ,e)
        ms.showErrorMsg("Save Project Artitlce Operation Aborted ", target)
      }
    }
  } //end of doSaveProArt

//  /** Responds to the button panel Select All button action */
//  def doSelectAllArts(target: AjaxRequestTarget): Unit = {
//    log.info("doSelectAllArts() called......")
//    ms.removeMsg(target)
//    try {
//      ms.artPanel.selectAllArts(target)
//      //need to handle the status
//    } catch {
//      case e: Exception => {
//        log.error(" doSelectAllArts() failed " ,e)
//        ms.showErrorMsg("Select all Article Operation Aborted ", target)
//      }
//    }
//  } //end of doSelectAllArts

  /** Responds to the button panel Delete button action */
  def doDeleteProArt(target: AjaxRequestTarget): Unit = {
    log.debug("doDeleteProject() called......")
     log.info("Start:Delete Project Article"); val startTime = getLogTime
    ms.removeMsg(target)
    var artListToDel = ListBuffer[ProjectArtEntity]()
    try {

      artListToDel = ms.artPanel.masterList.filter(_.selected)
      var res = ms.getProjectArtGlue.deleteProArticleList(artListToDel)
      res._1 match {
        case 1 => {
          if(RootApp.isCBExportAllow.equalsIgnoreCase("J")) doCallBCUpdate()
          ms.validate.generateMsg(res._2, res._3, target)
          doRefresh(target)
        } //success
        case 0 => { if(RootApp.isCBExportAllow.equalsIgnoreCase("J")) doCallBCUpdate(); ms.validate.generateMsg(res._2, res._3, target); doRefresh(target) } //info for no delete
        case -1 => { ms.showErrorMsg("Delete Project Operation Failed ", target) } // not delete
        case _ => { log.error("No Matching condition returns " + res) }
      }
      log.info("End:  Delete Project Article" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error(" doDeleteProject() export failed " ,e)
        ms.showErrorMsg("Delete Project Operation Aborted ", target)
      }
    }
  } //end of doDeleteProject

  /** Responds to the button panel Article Exchange button action */
  def doArticleMove(target: AjaxRequestTarget) = {
    log.debug("Project Article doArtEx() called......")
    ms.removeMsg(target)
    try {
       log.info("Start: Article Move to New Project then response to button action"); val startTime = getLogTime
      val result = ms.openArticleMoveModal(target)
       log.info("End:  Article Move to New Project then response to button action" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error("doArtEx() operation failed...." ,e)
        ms.showErrorMsg("Project Article Exchange Operation Aborted ", target)
      }
    }
  } //end of doArtEx
  
   /*
   * IM21475352 - This method is used to call the BC Update process after deletion of the article
   */
  def doCallBCUpdate() {
   callBCUpdateAsync().onComplete {
      case Success(temp) => log.info("BC Update done successfully after deletion of the article(s) from the project")
      case Failure(list) => log.error("BC Update failed after deletion of the article(s) from the project")
    }
  }

  def callBCUpdateAsync()=future{
    log.debug(" start of callBCUpdate method ")
    ms.getProjectArtGlue.exportToCB(ms.selFLEnty.proId, false)
    log.debug(" BC Update process complted. ")
  }
  
  
 def showAssortOverviewScreen(target: AjaxRequestTarget) = {
     log.debug("Project Overview......")
     ms.removeMsg(target)
     var submitParameters: PageParameters = new PageParameters
     submitParameters.set("paramPuar", ms.selFLEnty.puar)
      submitParameters.set("paramProName", ms.selFLEnty.proName)
      submitParameters.set("paramProId", ms.selFLEnty.proId)
      submitParameters.set("isFromFilter", "false")
      submitParameters.set("isProjArt", "true")
      ms.setResponsePage(classOf[ProjectScreen], ms.pageParameters.mergeWith(submitParameters))
  }
  

}//end class