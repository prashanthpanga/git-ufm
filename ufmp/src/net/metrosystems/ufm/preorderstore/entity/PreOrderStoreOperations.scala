package net.metrosystems.ufm.preorderstore.entity

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.preorderstore.PreOrderStoreScreen
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.HashMap

@serializable
class PreOrderStoreOperations(mainScreen: PreOrderStoreScreen) {

  def doArtSave(target: AjaxRequestTarget): Unit = {
    mainScreen.removeMsg(target)
    try {
      mainScreen.setStatusAndEligibility(mainScreen.isSelectedDef)
      if (mainScreen.isSelectedDef.getDefArticlesOrerable) {
       var maxQuantityCheck = false
        var Target = 0f
        var max= 0
        var sum = 0f
        val Pid = mainScreen.Pid
       // var remLimit = 0f
        var saveList = mainScreen.isSelectedDef.artList.flatMap(_.delDaysList).filter(_.changeType == StateChangeType.UPDATE)
        val list = saveList.groupBy(_.avg)
         val InfoEntityMap = HashMap[(Int,Int,Int,java.util.Date), Float]()
        list.foreach{ele=>
          //val deldayele = ele._2.groupBy(_.delDay)
          ele._2.foreach{
            var usedQty = 0f
            elem => {
          val TargetQtyMaxCheck = mainScreen.getPreOrderStoreGlue().getTargetQtyMaxCheck(mainScreen.selFLEnty.puar,elem.avg.artNo,elem.avg.varNo,elem.avg.gebNo,Pid,elem.delDay)
          if(!TargetQtyMaxCheck.isEmpty){
            TargetQtyMaxCheck.foreach(ele=>{
              Target = ele._1
              max = ele._2
            })
          }
          
          if(Target!=0f && max!=0){ 
          val storeQty = mainScreen.getPreOrderStoreGlue().getQuantitiesPreOrd(mainScreen.selFLEnty.puar,elem.avg.artNo,elem.avg.varNo,elem.avg.gebNo,Pid,elem.delDay)
          val storeQtyDelday = mainScreen.getPreOrderStoreGlue().getQuantitiesPreOrdDelday(mainScreen.selFLEnty.puar,elem.avg.artNo,elem.avg.varNo,elem.avg.gebNo,Pid,elem.delDay)
          val storeQtyDeldayStore = mainScreen.getPreOrderStoreGlue().getQuantitiesPreOrdDeldayStore(mainScreen.selFLEnty.puar,elem.avg.artNo,elem.avg.varNo,elem.avg.gebNo,Pid,elem.delDay)
          var remLimit = 0f
         /*if(storeQty==0f) remLimit = Target
         if(storeQty > 0f && storeQtyDelday!=0) remLimit = (Target - storeQty) + storeQtyDelday
         if(storeQty >0f && storeQtyDelday == 0) remLimit = Target - storeQty*/
          if(storeQty>0f && usedQty == 0f) usedQty = usedQty + storeQty
          if(storeQty == 0) remLimit = (Target - storeQty) - usedQty
          if(storeQty == Target) remLimit = 0f
          if(storeQty == Target && elem.getQty>0f)  remLimit = storeQtyDelday
          if(storeQty < Target) remLimit = (Target - usedQty) 
          if(storeQty < Target && storeQtyDelday>0f) remLimit = (Target - usedQty) + storeQtyDelday
           if(storeQty < Target && storeQtyDelday>0f && storeQtyDelday!=storeQtyDeldayStore) remLimit = (Target - usedQty) + storeQtyDeldayStore
              sum = sum + elem.getQty 
             // if(remLimit!=0 ){
              if(elem.getQty > remLimit){ 
                elem.setQty_=(remLimit)
                elem.storeList.foreach { element => element.setStoreQty_=(remLimit)}
                InfoEntityMap.+= ((elem.avg.artNo,elem.avg.varNo,elem.avg.gebNo,elem.delDay) -> (remLimit))
                usedQty = usedQty + remLimit
                remLimit = 0f 
              }
              else if(elem.getQty < remLimit){
                elem.setQty_=(elem.getQty)
                elem.storeList.foreach { element => element.setStoreQty_=(elem.getQty)}
                usedQty = usedQty + elem.getQty
                remLimit = remLimit - elem.getQty
              }
              else if(elem.getQty == remLimit){
                elem.setQty_=(elem.getQty)
                 elem.storeList.foreach { element => element.setStoreQty_=(elem.getQty)}
                usedQty = usedQty +elem.getQty
                remLimit = 0f
              }
              }
              //} 
          }
         
          }
          
        }
        if(Target!=0f && max!=0){ 
        //  saveList = modifiedsaveList
        }
        
        if(!InfoEntityMap.isEmpty){
          doArtRefresh(target)
          InfoEntityMap.foreach(ele=>{
            mainScreen.showInfoMsg("Quantity adjusted for AVG :"+ele._1._1 +"|"+ele._1._2+"|"+ele._1._3+" delDay : "+ele._1._4+ " to : "+ele._2 +" as remaining availble quantity is :"+ele._2, target)
          })
        }
        
        val ErrorEntityMap = HashMap[(Int,Int,Int), Float]()
        saveList.foreach(ele=>{
          val TargetQtyMaxCheck = mainScreen.getPreOrderStoreGlue().getTargetQtyMaxCheck(mainScreen.selFLEnty.puar,ele.avg.artNo,ele.avg.varNo,ele.avg.gebNo,Pid,ele.delDay)
          if(!TargetQtyMaxCheck.isEmpty){
            TargetQtyMaxCheck.foreach(ele=>{
              Target = ele._1
              max = ele._2
            })
          }
          if(Target==0f && max!=0){
             ErrorEntityMap.+= ((ele.avg.artNo,ele.avg.varNo,ele.avg.gebNo) -> (0))
          }
          if(Target!=0f && max!=0){ 
            
          /*val storeQty = mainScreen.getPreOrderStoreGlue().getQuantitiesPreOrd(mainScreen.selFLEnty.puar,ele.avg.artNo,ele.avg.varNo,ele.avg.gebNo,Pid,ele.delDay)
          var target = 0f
          val remLimit = Target - storeQty
           if(ele.getQty > 0f && ele.getQty > (getQuantityForAVG+remLimit)){
            ele.setQty_=(getQuantityForAVG+remLimit)
             //ms.showInfoMsg("Store qty adjusted to " +delDayEnty.getQty+ " for A|V|G"+" : "+preOrderArtEntity.avg.artNo+"|"+preOrderArtEntity.avg.varNo+"|"+preOrderArtEntity.avg.gebNo+" as it is exceeded the remaining limit", target); 
          }*/
         /* val sum = mainScreen.getPreOrderStoreGlue().getQuantitiesPreOrd(mainScreen.selFLEnty.puar,ele.avg.artNo,ele.avg.varNo,ele.avg.gebNo,Pid,ele.delDay)
          val getQuantityForAVG = mainScreen.getPreOrderStoreGlue().getQuantitiesPreOrdStore(mainScreen.selFLEnty.puar,ele.avg.artNo,ele.avg.varNo,ele.avg.gebNo,Pid,ele.delDay)
          val ordFactCheck = mainScreen.isSelectedDef.artList.filter{ element => (element.artNr == ele.avg.artNo) && (element.varNr == ele.avg.varNo) && (element.gebiNr == ele.avg.gebNo) }
          var ordfact = false
          var moq = 0f
          ordFactCheck.foreach(elee=>{
             ordfact = elee.getMOQFactor
             moq = elee.getMOQ
          })
          var totalsum = 0f
          if (ele.getQty >= getQuantityForAVG){
            val sumdifference =  ele.getQty - getQuantityForAVG
            totalsum = sum + sumdifference
          }
          else if(ele.getQty < getQuantityForAVG){
            if(ele.getQty == 0f){ 
              totalsum = sum - getQuantityForAVG
            }
            else{
             val difference = getQuantityForAVG - ele.getQty
             totalsum = sum -difference
            }
          }
          
          
          if(totalsum > Target){
            maxQuantityCheck = true
            val rem = Target-sum
            ErrorEntityMap.+= ((ele.avg.artNo,ele.avg.varNo,ele.avg.gebNo) -> rem)
          }*/
          
          }
        })
        if(!ErrorEntityMap.isEmpty){
          ErrorEntityMap.foreach(ele=>{
            mainScreen.showErrorMsg("Quantity exceeded for AVG :"+ele._1._1 +"|"+ele._1._2+"|"+ele._1._3+ "remaining availble quantity is : "+ele._2, target)
          })
        }
        if(!maxQuantityCheck){
        mainScreen.getPreOrderStoreGlue().saveQtyInfo(saveList) match {
          case 1 =>
            mainScreen.showInfoMsg("Store qty details saved successfully", target); doArtRefresh(target)
          case _ =>
        }
        }
      } else {
        doArtRefresh(target)
        mainScreen.showErrorMsg("Store qty details not saved due to cot time over", target)
      }
    } catch {
      case e: Exception => {
        log.error(" doSave() save failed , reason:", e)
        mainScreen.showErrorMsg("Save Operation Aborted " + e, target)
      }
    }

  } //end of doSave

  def doDefRefresh(target: AjaxRequestTarget): Unit = {
    mainScreen.removeMsg(target)
    try {
      val defList = mainScreen.getPreOrderStoreGlue.getPreOrderArtList(mainScreen.selFLEnty)
      val sortList = mainScreen.sortingEntities(defList)
      mainScreen.storeDefPanel.masterList.clear()
      mainScreen.defLb.clear()
      mainScreen.defLb.++=(sortList)
      mainScreen.storeDefPanel.masterList.++=(sortList)
      target add mainScreen.storeDefPanel
    } catch {
      case e: Exception => {
        log.error(" doDefRefresh() refresh failed , reason:", e)
        mainScreen.showErrorMsg("DefRefresh Operation Aborted " + e, target)
      }
    }
  } // end of doRefresh

  def doArtRefresh(target: AjaxRequestTarget): Unit = {
    mainScreen.removeMsg(target)
    try {
      val defList = mainScreen.getPreOrderStoreGlue.getPreOrderArtList(mainScreen.selFLEnty, mainScreen.isSelectedDef, true)
      if (defList != null && defList.size > 0) {
        val modifiyList = mainScreen.defLb diff ListBuffer(mainScreen.isSelectedDef)
        mainScreen.storeDefPanel.masterList.clear()
        mainScreen.storeDefPanel.masterList.++=(mainScreen.sortingEntities(modifiyList ++= defList))
        val defEnty = defList.head
        mainScreen.isSelectedDef = defEnty
        mainScreen.storeArtPanel.isArtOrderable = mainScreen.isSelectedDef.getDefArticlesOrerable
        mainScreen.storeArtPanel.sortingEntites(defEnty.artList)
        mainScreen.buttonPanel.setSaveButtonStatus(false, target)
        target add mainScreen.storeArtPanel
        target.add(mainScreen.buttonPanel.artWmc)
        // target add mainScreen.storeDefPanel  
      }
    } catch {
      case e: Exception => {
        log.error(" doArtRefresh() refresh failed , reason:", e)
        mainScreen.showErrorMsg("ArtRefresh Operation Aborted " + e, target)
      }
    }
  }

  def doBackToDefScreen(target: AjaxRequestTarget): Unit = {
    mainScreen.removeMsg(target)
    try {
      if (mainScreen.buttonPanel.isArtModified
        && mainScreen.isSelectedDef != null
        && mainScreen.isSelectedDef.artList.flatMap(_.delDaysList).filter(_.changeType == StateChangeType.UPDATE).size > 0) doArtSave(target)
      mainScreen.isDefBlockVisible = true
      mainScreen.isArtBlcokVisible = false
      target.add(mainScreen.showDataWmc)
      target.add(mainScreen.artWmc)
      target.add(mainScreen.buttonPanel.mainWmc)
      target.add(mainScreen.buttonPanel.artWmc)
      target.appendJavaScript("$('#storeDef').find('.selected').removeClass('selected');$('#storeDef #" + mainScreen.selectedDefTabIndex + "').addClass('selected') ")
    } catch {
      case e: Exception => {
        log.error(" doBackToDefScreen() doBackToDefScreen failed , reason:", e)
        mainScreen.showErrorMsg("doBackToDefScreen Operation Aborted " + e, target)
      }
    }
  }

}