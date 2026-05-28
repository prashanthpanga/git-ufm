package net.metrosystems.ufm.storegroup.entity

import net.metrosystems.ufm.storegroup.STGScreen
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.DateUtil.{ getLogTime, getLogDuration }
import net.metrosystems.ufm.storegroup.comp.STGPanel
import net.metrosystems.base.util.StateChangeType
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.vkpricemaintenance.VKPMScreen

@serializable
class STGOperations(ms: STGScreen) {

  /** Responds to the button panel Save button action */
  def doSave(target: AjaxRequestTarget): Unit = {
    log.info("VK Price doSave() called......")
    ms.removeMsg(target)
    try {
      val listToSave = ms.storePanel.masterList.filter(ele=> (ele.changeType==StateChangeType.UPDATE && ele.selectedSGId!=ele.prevSelectedSGId))
     ms.getSTGGlue().saveGroupEntites(listToSave) match{
        case 1 => ms.showInfoMsg("StoreGroup information changed successfully",target);doRefresh(target)
        case _ => ms.showErrorMsg("StoreGroup information change failed",target)
      }
      
    } catch {
      case e: Exception => {
        log.error(" doSave() save failed , reason:", e)
        ms.showErrorMsg("Save Operation Aborted " + e, target)
      }
    }

  }
  
  /** Responds to the button panel Save button action */
  def doDeleteSTG(target: AjaxRequestTarget): Unit = {
    log.info("VK Price doSave() called......")
    ms.removeMsg(target)
    try {
      val listToSave = ms.storePanel.masterList.filter(ele=> (ele.changeType==StateChangeType.UPDATE && ele.selectedSGId!=ele.prevSelectedSGId))
     ms.getSTGGlue().deleteStoreGroupEntites(ms.storePanel.headEntity.filter(_.isChecked)) match{
        case 1 => ms.showInfoMsg("StoreGroup information deleted successfully",target);doRefresh(target)
        case _ => ms.showErrorMsg("StoreGroup information delete failed",target)
      }
      
    } catch {
      case e: Exception => {
        log.error(" doDeleteSTG() save failed , reason:", e)
        ms.showErrorMsg("delete Operation Aborted " + e, target)
      }
    }

  }
  
  /** Responds to the button panel Refresh button action */
  def doRefresh(target: AjaxRequestTarget): Unit = {
    log.debug("Start art refresh")
    ms.removeMsg(target)
    try {
      ms.mdArtLb.clear()
      ms.getArtData()
      val storePanel = ms.showDataWmc.get("storePanel").asInstanceOf[STGPanel]
      storePanel.masterList.clear()
      storePanel.masterList ++= ms.getSTGGlue().prepareStoreEntites()
      storePanel.setHeadEntity(ms.storePanel.masterList)
      target.add(storePanel.wmc)
      ms.buttonPanel.setSaveButtonStatus(false,target)
      ms.buttonPanel.setDelButtonStatus(false,target)
    } catch {
      case e: Exception => {
        log.error("doArtRefresh() Refresh failed , reason:", e)
        ms.showErrorMsg("Refresh Operation Aborted " + e, target)
      }
    }
  }

  /** Responds to the button panel NEW button action */
  def doAddNewStoreGroup(target: AjaxRequestTarget): Unit = {
    log.debug("doAddNewStoreGroup() called......")
    ms.removeMsg(target)
    try {
      log.info("Start:  Add New Store Group  clicked"); val startTime = getLogTime
      val result = ms.callModalPanel(target)
      log.info("End:  Add New Store Group clicked" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error(" doAddNewProject()  failed ", e)
        ms.showErrorMsg("Add Store Group Operation Aborted ", target)
      }
    }
  } //end of doAddNewStoreGroup
  
  def showVKPMScreen(target: AjaxRequestTarget) = {
    log.debug("VKPMScreen from STGScreen")
    var submitPageParams = new PageParameters()
    submitPageParams.set("isSTGFilter", true)
    submitPageParams.set("isFromFilter", false)
    submitPageParams.set("paramPUAR", ms.selFLEnty.puar)
    submitPageParams.set("paramProName", ms.selFLEnty.proName)
    submitPageParams.set("pid", ms.selFLEnty.projektID)
    /* Open the VKPMScreen screen */
    ms.setResponsePage(classOf[VKPMScreen], ms.pageParameters.mergeWith(submitPageParams))

  }

}