package net.metrosystems.ufm.supplierassignment.entity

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
import java.util.Date
import java.text.DecimalFormat
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.supplierassignment.SAScreen
import net.metrosystems.ufm.suppliercommunication.SCScreen
import scala.collection.mutable.HashMap
import scala.collection.JavaConversions.bufferAsJavaList
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDRoundParamEntity
import net.metrosystems.base.web.session.RootSession

@serializable
class SAOperations(ms: SAScreen) {

  /**
   * To respond on button panel Store view back to article button
   */
  def doBackToArt(target: AjaxRequestTarget) {
    log.debug("Store view back to article is clicked")
    if (ms.buttonPanel.isStoreCalcDone) {
      /* To save the article if it is modified, before going back to article DC view */
      if (ms.buttonPanel.isStoreModified && ms.saArtList.getCurrentIndexArticle != null &&
        ms.saArtList.getCurrentIndexArticle.getChangeType == StateChangeType.UPDATE) {
        doSave4StoreLevel(target)
      } //end of store save btn status check.
      /* Display Article DC view */
      ms.saArtList.backToArtDc_=(true)
      ms.showArtDCView(target)
      ms.removeMsg(target) //to remove the msgs in feedback panel if any
      ms.saArtList.tabIndex = ms.saArtList._masterList.size + 1
      ms.saArtList.textFieldIndex = ms.saArtList.setTextFieldIndex(ms.saArtList.artListDataView.getCurrentPage().toInt,ms.saArtList.pageSize,ms.saArtList.artListDataView.getCurrentPage().toInt * ms.saArtList.pageSize)
      val iskey =  ms.saArtList._masterList.filter { x => x.dcList.filter { x => x.quantityGap>0 }.size>0 }.size>0
        ms.buttonPanel.setArtDcKeyDist(iskey, target)
    } else {
      ms.showInfo("storesAssignQtyIsChanged", target)
    }
  }

  /**
   * To refresh/sync the data with DB, unsaved changes are lost
   */
  def doArtDCRefresh(target: AjaxRequestTarget,isFromRefreshBtn:Boolean = false) {
    log.debug("Start art dc refresh")
    try {
      ms.removeMsg(target) //to remove the msgs in feedback panel if any
      ms.mdArtDcSaLb = ms.getSAReadGlue.getArticles()
      ms.saArtList.masterList.clear
      /**Added new articles at the beginning of the article list*/
      if (ms.addedArtList.size > 0) {
        /** Filter not added articles and added to the master list */
        ms.saArtList.masterList.++=(ms.mdArtDcSaLb.filter(ele => !ms.addedArtList.contains(ele.avg)))
        ms.saArtList.sortingEntities
        /** Filter added articles and added to the master list begin */
        ms.saArtList._masterList.++=:(sortingAddedArtEntities(ms.mdArtDcSaLb.filter(ele => ms.addedArtList.contains(ele.avg))))
        ms.addedArtList.clear
      } else {
      ms.saArtList.masterList.++=(ms.mdArtDcSaLb)
      ms.saArtList.sortingEntities
      ms.saArtList.mappingPaletFactor()
      }
      (ms.saArtList._masterList.size > 0) match{
            case true => {
              (isFromRefreshBtn) match{
              	case true => {
              		ms.saArtList.artSelRow = 1
                    ms.saArtList.selectedArticle = ms.saArtList._masterList.get(ms.saArtList.artListDataView.getCurrentPage().toInt * ms.saArtList.pageSize)
              		ms.saArtList.currArtOnPaginatorIndex = ms.saArtList.artListDataView.getCurrentPage().toInt * ms.saArtList.pageSize + 1
              		ms.saArtList.currArtIndex = ms.saArtList._masterList.indexOf(ms.saArtList.selectedArticle)
              	}
              	case false => {
              		ms.saArtList.artSelRow = ms.saArtList._masterList.indexOf(ms.saArtList.selectedArticle) % ms.saArtList.pageSize + 1
              		ms.saArtList.currArtOnPaginatorIndex = ms.saArtList._masterList.indexOf(ms.saArtList.selectedArticle) % ms.saArtList.pageSize + 1
              		ms.saArtList.currArtIndex = ms.saArtList._masterList.indexOf(ms.saArtList.selectedArticle)
              	}
              }
      target.add(ms.saArtList.mainwmc)
              ms.saArtList.selectedArticle.supplierList.foreach(enty => enty.resetChangeType)
              ms.saArtList.selectedArticle.resetChangeType
      ms.saArtList.populateChildRecords(target, ms.saArtList.selectedArticle)
      		  ms.saArtList.tabIndex = ms.saArtList._masterList.size + 1
      		  ms.saArtList.textFieldIndex = ms.saArtList.setTextFieldIndex(ms.saArtList.artListDataView.getCurrentPage().toInt, ms.saArtList.pageSize)
      		     ms.saArtList.selectedArticle.dcList.foreach(dcEle => ms.saDCPanel.mappingPaletFactor())
      ms.buttonPanel.setButtonStatus()
      ms.buttonPanel.setArtDcSaveBtnStatus(false, target)
      ms.buttonPanel.setStoreSaveBtnStatus(false, target)
      target add (ms.buttonPanel.artWmc)
            }
            case false => {
              log.info("Article List size is zero")
              ms.isArtDCBlockVisible = false
              ms.setVisibilityStatus()
              ms.img.setVisibilityAllowed(true)
              target.add(ms.img)
              ms.buttonPanel.setVisibilityAllowed(false)
              target add (ms.buttonPanel)
              target.add(ms.artDcBlock)
            }
          }
    } catch {
      case e: Exception => {
        log.error("Re-sync article and dc with DB is failed, reason:" ,e)
        ms.showErrorMsg(ms.getKeyVal("refreshArtDCViewFailed") + ":" + e.getMessage(), target)
      }
    } //end of try
  } //end of doArtDCRefresh

  /**
   * Respond on button panel Store view refresh button
   * To refresh/sync the data with DB, unsaved changes are lost
   */
  def doStoreRefresh(target: AjaxRequestTarget) {
    log.debug("Store view refresh is clicked")
    ms.removeMsg(target) /* to remove the msgs in feedback panel if any */
    try {
      /* Get the current selected indexed article */
      val currIndexArticle = ms.saArtList.getCurrentIndexArticle
      /* To check whether the selected article */
      if (currIndexArticle != null) {
        log.debug(" Refreshed article no :" + currIndexArticle.avg)
        /* Get the only selected entity from DB, to refresh the store view */
        var saArtDBEnty = ms.getSAReadGlue.getArticles(currIndexArticle.proArtId)
        log.debug("saArtDBEnty" + saArtDBEnty.size + " " + saArtDBEnty(0))
        val selIndex = ms.saArtList._masterList.indexOf(currIndexArticle)
        if (selIndex != -1 && saArtDBEnty != null && saArtDBEnty.size > 0) {
          /* Update the master list entity with db entity, and then launch the store panel */
          val saArtEnty = saArtDBEnty(0)
          val sortedSupList = saArtEnty.supplierList.sortBy(_.supplierNo)
	      saArtEnty.supplierList.clear
	      sortedSupList.foreach(enty => saArtEnty.supplierList.+=(enty))
          ms.saArtList._masterList(selIndex) = saArtEnty
          saArtEnty.dcList.foreach(dcEle => ms.saDCPanel.setStockAdlValues(saArtEnty.proArtId, dcEle))
          saArtEnty.dcList.foreach(dcEle => ms.saDCPanel.mappingPaletFactor())
          ms.saArtList.launchStorePanel(target, saArtEnty)
          // Set the current article index after store refresh
          ms.saArtList.currArtIndex = selIndex
          
           /* To set the save button enable status */
          ms.buttonPanel.setSendToDSDBtnStatus(true, target)
          ms.buttonPanel.setButtonStatus()
          /* To set the save button enable status */
          ms.buttonPanel.setStoreSaveBtnStatus(false, target)
          /* To set the calculation button status */
          ms.buttonPanel.setCalcBtnStatus(false, target)

          target add (ms.buttonPanel.artWmc)
          
          ms.modal.close(target);
          ms.dsdDeliveryDay = ms.dateFormat.parse(ms.selFLEnty.deliveryDaySID) //new Date()
        }
      } //end of selected entity null check.
    } catch {
      case e: Exception => {
        log.error("Store Refresh operation failed, reason:" ,e)
      }
    } //end of try

  } //end of doStoreRefresh

  /** Responds to the button panel Add Article button action */
  def doAddArt(target: AjaxRequestTarget) = {
    log.debug("Project Article doAddArt() called......")
    ms.removeMsg(target)
    try {
      val result = ms.callModalPanel(target)
    } catch {
      case e: Exception => {
        log.error("doAddArt() operation failed...." ,e)
        ms.showErrorMsg("Add Article Operation Aborted ", target)
      }
    }
  } //end of doAddProArt

  /**
   * To respond to the button panel save button action
   */
  def doSave4ArtLevel(target: AjaxRequestTarget): Unit = {
    log.info("SA Order doSave() called......")
    ms.removeMsg(target)
    try {
      val result = ms.getSACUDGlue.doSync4ArtLevel(ms.saArtList._masterList)
      log.debug("SA Order doupdate() result:" + result)
      result match {
        case 0 => { log.debug("Orders saved/updated successfully "); doArtDCRefresh(target);ms.showInfoMsg(ms.getKeyVal("saSaveMsg"), target)}
        case -1 => ms.showErrorMsg("Save is aborted", target)
        case -2 => ms.showErrorMsg("Save/update are failed", target)
        case _ => log.error("No matching condition occuring in doSave method")
      } // end of match
    } catch {
      case e: Exception => {
        log.error(" doSave() save failed , reason:" ,e)
        ms.showErrorMsg("Save Operation Aborted " + e, target)
      }
    }
  } //end of doSave
  
  /**
   * To respond to the button panel save button action
   */
  def doSave4StoreLevel(target: AjaxRequestTarget): Unit = {
    log.info("SA Order doSave at store level called......")
    ms.removeMsg(target)
    try {
      if (ms.buttonPanel.isStoreCalcDone) {
        val result = ms.getSACUDGlue.doSync4StoreLevel(ms.saArtList.getCurrentIndexArticle())
        log.debug("SA Order doupdate() result:" + result)
        result match {
          case 0 => { log.debug("Orders saved/updated successfully "); doStoreRefresh(target);ms.showInfoMsg(ms.getKeyVal("saSaveMsg"), target) }
          case -1 => ms.showErrorMsg("Save is aborted", target)
          case -2 => ms.showErrorMsg("Save/update are failed", target)
          case _ => log.error("No matching condition occuring in doSave method")
        } // end of match
      } else {
        ms.showInfo("storesAssignQtyIsChanged", target)
      }
    } catch {
      case e: Exception => {
        log.error("doSave() save failed, reason: " ,e)
        ms.showErrorMsg("Save Operation Aborted " + e, target)
      }
    }
  } //end of doSave

  /**
   * To respond to the button panel export button action
   */
  def doExport(target: AjaxRequestTarget): Unit = {
    log.info("SA  doExport() called......")
    ms.removeMsg(target)
    try {      
      val result = ms.getSACUDGlue.doExport()
      log.debug("SA Order doExport() result:" + result)
      result._1 match {
        case 1 => {
          log.debug("Orders saved/updated successfully ")
          if(!result._2) ms.showInfoMsg(ms.getKeyVal("exportToMdlsHold"),target) else ms.showInfoMsg(ms.getKeyValue("export_done", HashMap("to" -> "MDLS/MMS DC")), target)
          ms.showInfoMsg(ms.getKeyValue("export_store_done", HashMap("to" -> "Store")), target)
          ms.doHistoryDataCheck(ms.selFLEnty.orderDay, ms.selFLEnty.cutOffTime)
          doArtDCRefresh(target)
        }
        case -0 => ms.showErrorMsg("doExport is aborted", target)
        case -1 => ms.showErrorMsg("doExport are failed", target)
        case _ => log.error("No matching condition occuring in doExport method")
      } // end of match
    } catch {
      case e: Exception => {
        log.error("doExport is failed, reason:" ,e)
      }
    } //end of try
  } //end of doExport

  /** Responds to the button panel notify button action */
  def doNotifyOrder(target: AjaxRequestTarget) {
    log.info("SA  doNotifyOrders called for  project id: " + ms.selFLEnty.projektID)
    ms.removeMsg(target)
    try {
      if (ms.saArtList._masterList.filter(ele => ele.getChangeType == StateChangeType.UPDATE || ele.getPriceChangeType == StateChangeType.UPDATE).size > 0) {
        log.info("SA Article save called before NOTIFY Call")
        ms.getSACUDGlue.doSync4ArtLevel(ms.saArtList._masterList)
      }
      callSupplierComm(RootAppConstants.NOTIFY_MODE)
    } catch {
      case e: Exception => {
        log.error("doNotifyOrder is failed, reason:" ,e)
      }
    }
  } //end of doNotifyOrders

  /** Responds to the button panel send order button action */
  def doSendOrder(target: AjaxRequestTarget) {
    log.info("SA  doSendOrder called for  project id:  " + ms.selFLEnty.projektID)
    ms.removeMsg(target)
    try {
      if (ms.saArtList._masterList.filter(ele => ele.getChangeType == StateChangeType.UPDATE || ele.getPriceChangeType == StateChangeType.UPDATE).size > 0) {
        log.info("SA Article save called before SEND ORDER Call")
        ms.getSACUDGlue.doSync4ArtLevel(ms.saArtList._masterList)
      }
      val isNewOrdersExist = ms.getSAReadGlue.getOrderStatus("'NEW', 'NOTIFIED'")
      val isNewExpPreOrdersExist = ms.getSAReadGlue.getPreOrderStatus()
      if (isNewOrdersExist) {
        log.info("Supplier Assignment doSendOrder: Supplier order's may exist, so Supplier Communication called...")
        callSupplierComm(RootAppConstants.SEND_ORDER_MODE)
      } else if (isNewExpPreOrdersExist._1 && !isNewExpPreOrdersExist._2) {
        log.info("Supplier Assignment doSendOrder: No Supplier order's exist, doExport called to export stock orders...")
        doExport(target)
      }
    } catch {
      case e: Exception => {
        log.error("doSendOrder is failed, reason:" ,e)
      }
    }
  } //end of doSendOrders

  /**
   * Send the orders to the supplier communication screen.
   * mode: Notify/Order
   */
  def callSupplierComm(mode: String) = {
    log.info("SA callSupplierComm() called......")
    /*before sending to supllier communication checking the Assortment Type */
    var BBXD_DSD:Boolean =false
    val entity = ms.getSelFilterEntity
    if (entity.assortType == RootAppConstants.BBXDDSD)  BBXD_DSD=true
    else BBXD_DSD
    //Call Supplier Communication
    var submitParameters: PageParameters = new PageParameters
    val dtFmt = RootApp.dateFormat
    submitParameters.set("isBBXD_DSD",BBXD_DSD)
    submitParameters.set("isSA", "true")
    submitParameters.set("paramProId", ms.selFLEnty.projektID)
    submitParameters.set("paramProName", ms.selFLEnty.assrtName)
    submitParameters.set("paramCutOff", ms.selFLEnty.cutOffTime)
    submitParameters.set("paramProName", ms.selFLEnty.assrtName)
    submitParameters.set("paramPuar", ms.selFLEnty.puar)
    submitParameters.set("paramSlHierNo", RootApp.vl_HierLfd)
    submitParameters.set("paramSlNo", RootApp.vl)
    submitParameters.set("paramOrdDate", dtFmt.format(ms.selFLEnty.orderDay))
    submitParameters.set("paramdelDate", dtFmt.format(DateUtil.toSqlDate(ms.selFLEnty.deliveryDaySID)))
   // submitParameters.set("paramCorrDcDelDay", dtFmt.format(DateUtil.toSqlDate(ms.selFLEnty.deliveryDayDC)))
    submitParameters.set("paramOrdType", RootAppConstants.ORDER_TYPE_BBXD_ORDER_STRING)
    submitParameters.set("paramMode", mode)
    submitParameters.set("paramView", RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW)
    submitParameters.set("articlesWithQuantitiesEnabled", ms.selFLEnty.artWithQuant)
    submitParameters.set("storesWithQuantitiesEnabled", ms.selFLEnty.storesWithQuant)
    submitParameters.set("storeGroupID", if(ms.selFLEnty.storeGroupID.isDefined) ("" + ms.selFLEnty.storeGroupID.get) else "")
    submitParameters.set("delDatesForDCs", ms.selFLEnty.dcDeldateMapToString(ms.selFLEnty.dcDeldateMap))
    ms.pageParameters.set("delDatesForDCs", ms.selFLEnty.dcDeldateMapToString(ms.selFLEnty.dcDeldateMap))
    ms.pageParameters.set("paramMode", mode)
    
        //invalidate stockAssignment back button
    val session = ms.getSession().asInstanceOf[RootSession]
    session.hasUserNavigatedToStockOrderFromStockAssignment=false
    session.hasUserSentStockOrder=false
    
    
    log.info("Submit parameters for nagavation to supplier communication screen from SA Screen" + submitParameters)
    ms.setResponsePage(classOf[SCScreen], submitParameters.mergeWith(ms.pageParameters))
  } //end of callSupplierComm

  /**
   * To respond to the button panel send to DSD button action
   */
  def doSendToDSD(target: AjaxRequestTarget): Unit = {
    log.info("SA Order doSendToDSD() called......")
    ms.removeMsg(target)
    
    val tempDeliveryDaySID = ms.selFLEnty.deliveryDaySID
    ms.selFLEnty.deliveryDaySID = ms.dateFormat.format(ms.dsdDeliveryDay)
    var tempDelDay = new Date()
    
    try {
      if (ms.buttonPanel.isStoreCalcDone) {
       val selDSDList =  ms.saArtList.getCurrentIndexArticle.dcList.flatMap(_.stores).flatMap(_.supplierList).filter(ele => (ele.isDSDSelected && (ele.orderQuantity >0f) ))
       if(selDSDList.size >0){
        /* To save the article if it is modified, before going back to article DC view */
        if (ms.buttonPanel.isStoreModified && ms.saArtList.getCurrentIndexArticle != null &&
          ms.saArtList.getCurrentIndexArticle.getChangeType == StateChangeType.UPDATE) {
          tempDelDay = ms.saArtList.getCurrentIndexArticle.delDay
          ms.saArtList.getCurrentIndexArticle.delDay = ms.dsdDeliveryDay
          ms.getSACUDGlue.doSync4StoreLevel(ms.saArtList.getCurrentIndexArticle())
        }
        val result = ms.getSACUDGlue.pushToDSD(ms.saArtList.getCurrentIndexArticle)
        log.debug("SA Order doSendToDSD() result:" + result)
        result._1.foreach(ele => { ms.showInfoMsg(ms.getKeyValue("pustToDSDMesg", ele), target) })
        result._2.foreach(ele => { ms.showInfoMsg(ms.getKeyValue("pustToDSDMesg", ele), target) })
        result._3.foreach(ele => { ms.showInfoMsg(ms.getKeyValue("pustToDSDFailedMesg", ele), target) })
        
        //restore old values for refresh of the screen
        ms.saArtList.getCurrentIndexArticle.delDay = tempDelDay
        ms.selFLEnty.deliveryDaySID = tempDeliveryDaySID
        doStoreRefresh(target)
        //end of store save btn status check.
       }else ms.showInfo("noDSDChkBxSelted", target)
      } else {
        ms.showInfo("storesAssignQtyIsChanged", target)
      }
       
    } catch {
      case e: Exception => {
        log.error(" doSendToDSD() operation failed, reason: " ,e)
        ms.showErrorMsg("Send to DSD Operation Aborted " + e, target)
      }
    }
  } //end of doSave

  /**Calculation at store level*/
  def doCalcuAtStrore(target: AjaxRequestTarget): Unit = {
    log.info("SA Order doCalcuAtStrore() called......")
    try {
      ms.removeMsg(target)
      var currIndexArt = ms.saArtList.getCurrentIndexArticle
      if (currIndexArt != null) {
        currIndexArt.doRunCalcRoutine(RootAppConstants.STORE, ms.calcRoutine)
        currIndexArt = ms.saArtList.getCurrentIndexArticle
        ms.saArtList.launchStorePanel(target, currIndexArt)
        val stMsg = checkAnyNagStkordExst(currIndexArt)
        val suppMsg = checkIsCorrectMoqQty(currIndexArt)
        if (!stMsg.isEmpty || !suppMsg.isEmpty  ) {
        if(!stMsg.isEmpty) ms.showErrorMsg(ms.getKeyValue("nagStkOrd", stMsg), target)
        if(!suppMsg.isEmpty) ms.showErrorMsg(ms.getKeyValue("dcQtyNtFitToMoq", suppMsg), target)
         /*  To set the save button enable status 
          ms.buttonPanel.setStoreSaveBtnStatus(false, target)
           To set the send to dsd button status 
          ms.buttonPanel.setSendToDSDBtnStatus(false, target)*/
        } else {
        /* To set the calculation button status */
        ms.buttonPanel.setCalcBtnStatus(false, target)
      }
      }
    } catch {
      case e: Exception => {
        log.error("St calculation is failed in [doStCalc], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdStCalcFailed") +e), target)
      }
    }
  }

  /**Check if any Negative stock order exist*/
  def checkAnyNagStkordExst(saArt: SAArticleEntity): HashMap[String, String] = {
    val msg = HashMap[String, String]()
    var isBreak = false
    saArt.dcList.foreach(dcEnty => {
      if (!isBreak) {
        val negativeStEnty = dcEnty.stockList.filter(ele => ((ele.orderQuantity > ele.dbStockQuantity)
          && ((ele.orderQuantity - ele.dbStockQuantity) > ele.remainingQuantity))).headOption
        negativeStEnty.isDefined match {
          case true =>
            msg.+=("ordNr" -> negativeStEnty.get.orderNo); isBreak = true
          case _ =>
          /**Nothing to do*/
        }
      }
    })
    msg
  }
   /**Check if any supplier Qty is not fitted to MOQ value at DC level*/
  def checkIsCorrectMoqQty(saArt: SAArticleEntity): HashMap[String, String] = {
    val msg = HashMap[String, String]()
    var isBreak = false
    saArt.dcList.foreach(dcEnty => {
      if (!isBreak) {
        val wrongMoqEnty = dcEnty.supplierList.filter(ele => (ele.orderQuantity > 0 && ele.orderQuantity != UFMUtils.getRounded2DCSuppMOQ(OMXDRoundParamEntity(ele.orderQuantity, dcEnty.dcMoq, dcEnty.dcOrderFactor, ele.supplierMoq, ele.supplierOrderFactor)))).headOption
        wrongMoqEnty.isDefined match {
          case true => {
            log.info("Quantity does not match to moq value in DC: DC supplier Qty  " + wrongMoqEnty.get.orderQuantity + "Supplier moq" + wrongMoqEnty.get.supplierMoq.toString)
            msg.+=("suppNo" -> wrongMoqEnty.get.supplierNo.toString,"moq" -> (wrongMoqEnty.get.supplierMoq.toString+(if(wrongMoqEnty.get.supplierOrderFactor)"[X]" else "[ ]"))); isBreak = true
          }
          case _ =>
          /**Nothing to do*/
        }
      }
    })
    msg
  }

  /**
   * check the project is already exported
   *  if already exported then it shows screen rendered in READ mode
   */
  def isProExported() = {
    var isExp = false
    try {
      if (ms.selFLEnty != null && ms.getSAReadGlue != null) {
        isExp = ms.getSAReadGlue.getOrderStatus("'EXP'")
        if (!isExp) isExp = ms.getSAReadGlue.getPreOrderStatus()._2
      }
    } catch {
      case e: Exception => log.error("isProExported operation failed , reason:" ,e)
    }
    isExp
  }

  /** Sort the master list articles in ascending order */
  def sortingAddedArtEntities(masterList: ListBuffer[SAArticleEntity]): ListBuffer[SAArticleEntity] = {
    val _masterList = ListBuffer[SAArticleEntity]()
    masterList.foreach(art => {
      val sortedSupList = art.supplierList.sortBy(_.supplierNo)
      art.supplierList.clear
      sortedSupList.foreach(enty => art.supplierList.+=(enty))
    })
    val _tempQtyList = masterList.filter(ele => (ele.sgNr == null || ele.sgNr.trim().equals(""))).sortBy(ele => (ele.artNr, ele.subSys))
    _masterList.++=:(masterList.filter(ele => !(ele.sgNr == null || ele.sgNr.trim().equals(""))).sortBy(ele => (ele.sgNr, ele.artNr, ele.subSys))).++=:(_tempQtyList)
    _masterList
  } //end of sortingEntities

}//end class