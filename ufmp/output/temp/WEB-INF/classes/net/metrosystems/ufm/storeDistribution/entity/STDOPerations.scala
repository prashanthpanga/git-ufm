package net.metrosystems.ufm.storeDistribution.entity

import net.metrosystems.ufm.storeDistribution.STDScreen
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.RootAppConstants

@serializable
class STDOPerations(mainScreen: STDScreen) {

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
    var stListToSave = ListBuffer[STDPanelEntityP]()
    try {

      var result = mainScreen.storeGlue.insertOrUpdateStoreList(mainScreen.storePanel.masterList)
      resetGroup(target)
      if (result == 1)
        mainScreen.showInfoMsg("Save/Update store info is Successful", target)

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
      val (stLst, flag) = mainScreen.storeGlue.getStoreRecords(mainScreen.getSelFilterEntity.puar)
      val AllStoreList = mainScreen.allStores
      if (!stLst.isEmpty && stLst != null) {
        stLst.foreach(lst => {
          AllStoreList.foreach(stid =>
            if (stid.StoreInfoEntity.hier_lfd == lst.StoreInfoEntity.hier_lfd){
              lst.StoreInfoEntity.storeid = stid.StoreInfoEntity.storeid
              lst.StoreInfoEntity.store_desc = stid.StoreInfoEntity.store_desc
            } )
        })
      }
      val perValue = stLst.filter(_.StoreInfoEntity.share > 0).foldLeft(0f)(_ + _.StoreInfoEntity.share)
      stLst.filter(_.StoreInfoEntity.share >0).foreach { ele =>
        ele.StoreInfoEntity.percentage = UFMUtils.RoundFloat(((ele.StoreInfoEntity.share / perValue) * 100), 2)
      }
      
    /** Rounding up percentage value to one hundread percentage **/  
      if(!stLst.isEmpty){
      val percentageCount = stLst.filter(_.StoreInfoEntity.percentage > 0).foldLeft(0f)(_ + _.StoreInfoEntity.percentage)
      val oneHundread: Float = 100
      val highestValue = stLst.map(ele => ele.StoreInfoEntity.percentage).max
      val ShareValue = stLst.map(ele => ele.StoreInfoEntity.share).max
    if( ShareValue > 1.00){
      if (percentageCount < 100.00) {
        val negativeCount = oneHundread - percentageCount
        stLst.foreach { ele =>
          if (ele.StoreInfoEntity.percentage == highestValue)
            ele.StoreInfoEntity.percentage = ele.StoreInfoEntity.percentage + negativeCount
        }
      } else {
        val extraValue = percentageCount - oneHundread
        stLst.foreach { ele =>
          if (ele.StoreInfoEntity.percentage == highestValue)
            ele.StoreInfoEntity.percentage = ele.StoreInfoEntity.percentage - extraValue
        }
      }
      }
      }

      mainScreen.storePanel.masterList.clear()
      mainScreen.storePanel.masterList.++=(stLst.sortBy(_.StoreInfoEntity.storeid))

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
    } //end of try
  } //end

}