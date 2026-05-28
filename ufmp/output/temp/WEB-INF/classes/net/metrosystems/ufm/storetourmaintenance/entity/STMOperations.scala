package net.metrosystems.ufm.storetourmaintenance.entity

import net.metrosystems.ufm.storetourmaintenance.STMScreen
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.ListBuffer

@serializable
class STMOperations(mainScreen: STMScreen) {

  def onRefreshClick(target: AjaxRequestTarget) {
    log.debug("Refresh Button  is  triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Refresh   process started")
    mainScreen.removeMsg(target)
    resetGroup(target)
    log.info(s"${RootAppConstants.TRANS_END} Refresh process ended")
  } //end of cancel click.

  def onSaveClick(target: AjaxRequestTarget) {
    log.debug("save Button click is triggered in STD Button Panel class")
    log.info(s"${RootAppConstants.TRANS_BEGIN} saving Store ids  process started")
    var stListToSave = ListBuffer[STMPanelEntity]()
    try {
     // val unCheckCount = mainScreen.storePanel.masterList.filter { (ele  => ele.storeTour1 ==false && ele.storeTour2 ==false && ele.storeTour3 ==false && ele.storeTour4 ==false)}
      val unCheckCount = mainScreen.storePanel.masterList.filter(ele  => ele.storeTour1 ==false && ele.storeTour2 ==false && ele.storeTour3 ==false && ele.storeTour4 ==false)
      if(unCheckCount.size == 0){
      var result = mainScreen.storeGlue.insertOrUpdateStoreList(mainScreen.selFLEnty, mainScreen.storePanel.masterList)
      resetGroup(target)
      if (result == 1)
        mainScreen.showInfoMsg("Save/Update store info is Successful", target)
        }else mainScreen.showErrorMsg("Atleast one Tour should be enable for each Store",target)

    } catch {
      case e: Exception => {
        log.error("Save/Update store info is failed, reason:", e)
        mainScreen.showErrorMsg("Save/Update store info is failed", target)
      }
    }
    log.info(s"${RootAppConstants.TRANS_END} saving Store ids process ended")
  } //end of save click  

  def resetGroup(target: AjaxRequestTarget): Unit = {
    try {
      /* Reload the values from the data base, and refresh the target
     * by giving the main container */
      mainScreen.storePanel.masterList.clear()
      mainScreen.storePanel.masterList.++=(mainScreen.getStoreList().sortBy(_.storeid))

      if (mainScreen.storePanel.masterList.size > 0) {
        mainScreen.storePanel.doInitialize
        mainScreen.buttonPanel.setSaveButtonStatus(false, target)
        target.add(mainScreen.storePanel.mainwmc)
        target.add(mainScreen.buttonPanel.artWmc)
      }
    } catch {
      case e: Exception => {
        log.error("Reload stores failed, reason:", e)
        mainScreen.showErrorMsg("reloadStores Failed" + ":" + e.getMessage(), target)
      }
    } //end of catch
  } //end of reset

}