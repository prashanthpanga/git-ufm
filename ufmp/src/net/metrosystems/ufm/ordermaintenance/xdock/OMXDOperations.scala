package net.metrosystems.ufm.ordermaintenance.xdock

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.masterdata.StoreInfoEntity
import net.metrosystems.ufm.common.masterdata.StoreInfoGlue
import net.metrosystems.ufm.ordermaintenance.entity.OMStoreSearchEntity
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.common.util.UFMUtils.{ getRounded2MOQ, getRounded2DCSuppMOQ }
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import scala.math.abs
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.RootAppConstants.STATUS_PRE_DEL
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.suppliercommunication.SCScreen
import net.metrosystems.base.util.DateUtil.{ getLogTime, getLogDuration }
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDStoreEntity
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import scala.collection.mutable.HashMap
import net.metrosystems.base.util.DateUtil
import java.util.Date
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDDCEntity

/**
 * Util class which are executed for order type 'Stoc Dist.'
 */
@serializable
class OMXDOperations(ms: OMScreen) {
  val validate = new OMXDValidation(ms)

  /**
   * To save articles to DB
   */
  def doArtSave(target: AjaxRequestTarget, isFromExport: Boolean = false): Boolean = {
    var isMsgShown = false
    try {
      log.info("Start: OMXD artilce save clicked"); val startTime = getLogTime
      printArticleInfo()
      ms.removeMsg(target)

      val sbRes = validate.isValidForSave(ms.xdArtPnl._masterList)
      (sbRes.length() > 0) match {
        case true => { isMsgShown = true; ms.showInfoMsg(sbRes.toString(), target) }
        case false => {
        val checkOrdEXistsList =  if  (ms.xdPnl.articlePnl.selFLEnty.get.isBbxdType && !ms.xdPnl.articlePnl.selFLEnty.get.isNewDist)  validate.checkDelDayExist(ms.xdArtPnl._masterList, target) else ListBuffer[(Long,Long,Date)]() 
             if(ms.xdPnl.articlePnl.selFLEnty.get.isNewDist) ms.xdArtPnl.readGlue.doSyncForRush(ms.xdArtPnl._masterList)
             else ms.xdArtPnl.readGlue.doSync(ms.xdArtPnl._masterList)
              setFilterDeliveryDate(target)
              ms.xdBtnPnl.setArtSavebtnStatus(false); ms.xdArtPnl.resetQtyOrPriceUpdVariableStatus()
              //doCallSuppCommunication(target)   
              if (!isFromExport) doArtRefresh(target)
              ms.showInfo("omsdSaveArticleSuccess", target)
              if(checkOrdEXistsList.size > 0) checkOrdEXistsList.foreach(ele => { ms.showInfoMsg(ms.getKeyValue("ordersExist", HashMap("ordNr" -> ele._1.toString, "supNr" -> ele._2.toString, "delDay" -> ms.rootSession.dateFormat.format(ele._3))), target) })

            }
          }
      log.info("End: OMXD artilce save clicked" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error("Articles sync operation with DB is failed in [doArtSave], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdSaveArticleFailed") + e.getMessage()), target)
      }
    }
    isMsgShown
  } //end of doSave

  /**
   * To refresh articles, it will sync with DB
   */
  def doArtRefresh(target: AjaxRequestTarget): Unit = {
    try {
      log.info("Start: OMXD artilce refresh clicked"); val startTime = getLogTime
      ms.removeMsg(target)
      ms.xdArtPnl._masterList.clear();
      ms.xdArtPnl._masterList.appendAll(ms.xdArtPnl.getEntityData(true).sortBy(artEnty => (artEnty.art, artEnty.variant, artEnty.gebi, artEnty.stocDelDay, artEnty.ordNo)))
      ms.xdArtPnl.selArtEnty_=(if (ms.xdArtPnl._masterList.size > 0) ms.xdArtPnl._masterList.head else null)
      /* Select all check box is unselected */
      ms.xdArtPnl.isAllArtsSelected_=(false)

      ms.xdBtnPnl.enableResendStatus = if(ms.xdArtPnl._masterList.filter(_.isSelected).size > 0)true else false
      ms.xdArtPnl.resetQtyOrPriceUpdVariableStatus()
      ms.xdBtnPnl.setButtonStatus(validate.getCurrentStatus(ms.xdArtPnl._masterList))
      target.add(ms.xdArtPnl.artWmc); target.add(ms.xdBtnPnl.artwmc)
      ms.xdDcPanel._dcmasterList.clear()
      ms.xdDcPanel._dcmasterList.appendAll(ms.xdArtPnl.selArtEnty.dcEntities.sortWith((a, b) => (a._dcno < b._dcno)))
      ms.xdDcPanel.canEditPrOrdQty = false
      target.add(ms.xdDcPanel.dcwmc) 
      //ms.showInfo("omsdRefreshSuccess", target)
      log.info("End: OMXD artilce refresh clicked" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error("Articles refresh (sync with DB) is failed in [doArtRefresh], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdRefreshFailed") + e.getMessage()), target)
      }
    }
  }

  /**
   * To mark the selected article as delete, for actual delete user has to save the data.
   */
  def doArtDelete(target: AjaxRequestTarget): Unit = {
    try {
      log.info(s"${RootAppConstants.TRANS_BEGIN} Start: OMXD artilce delete clicked"); val startTime = getLogTime
      ms.removeMsg(target)
      log.debug("Do Art delete operation")
      ms.xdArtPnl._masterList.filter(_.isSelected).view.foreach(delArt => {
        delArt.setChangeType(StateChangeType.DELETE)
        delArt.isSelected_=(false)
        ms.xdBtnPnl.setButtonStatus(STATUS_PRE_DEL)
        ms.xdBtnPnl.setArtSavebtnStatus(true)
      })
      target.add(ms.xdArtPnl.artWmc); target.add(ms.xdBtnPnl.artwmc)
      log.info(s"${RootAppConstants.TRANS_END} End: OMXD artilce delete clicked" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error("Articles delete is failed in [doArtDelete], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdArtDeleteFailed") + e.getMessage()), target)
      }
    }
  } //end of doDelete

  /**
   * This method will send the orders to supplier
   */
  def doSendOrder(target: AjaxRequestTarget): Unit = {
    try {
      ms.removeMsg(target)
      log.info(s"${RootAppConstants.TRANS_BEGIN} Start: OMXD export clicked"); val startTime = getLogTime
      (doArtSave(target, true)) match {
        case false => {
          val dbArtList = ms.xdArtPnl._masterList
          //callSupplierComm(dbArtList, RootAppConstants.UPDATE_MODE_PRICE_QUANTITY, true)
          if (ms.getFilterEntity.get.isRushNew && isArtViewMixedStExists()) {
            callSupplierComm(dbArtList, RootAppConstants.SEND_ORDER_MODE, true)
          } else {
            val reqMode = (ms.getFilterEntity.get.isRushNew) match {
              case true => RootAppConstants.SEND_ORDER_MODE
              case false => RootAppConstants.UPDATE_MODE_PRICE_QUANTITY
            }
            log.info("Start: OMXD export clicked with MODE:" + reqMode)
            callSupplierComm(dbArtList, reqMode)
          }
        }
        case true => /* Do nothing */
      }

      log.info(s"${RootAppConstants.TRANS_END} End: OMXD export clicked" + getLogDuration(startTime))

    } catch {
      case e: Exception => {
        log.error("Export is failed in [doArtExport], reason:",e)
        ms.showErrorMsg((ms.getKeyVal("omsdArtExportFailed") + e.getMessage()), target)
      }
    }
  }

  /**
   * This method will notify the RUSH order.
   */
  def doNotifyOrders(target: AjaxRequestTarget): Unit = {
    try {
      log.info(s"${RootAppConstants.TRANS_BEGIN} OMXD notify process started")
      log.debug("RUSH Orders doNotifyOrders called......")
      ms.removeMsg(target)

      /* First save it if it is not saved and then do the send order operation by checking save disable status */
      (ms.xdBtnPnl.artEnSaveStatus) match { case true => doArtSave(target); case false => /* Already saved*/ }

      (ms.xdBtnPnl.artEnSaveStatus) match {
        case false => {
          val masterArtList = ms.xdArtPnl._masterList
          callSupplierComm(masterArtList, RootAppConstants.NOTIFY_MODE)
        }

        case true => /* Not saved successfully */
      }
      log.info(s"${RootAppConstants.TRANS_END} OMXD notify process ended")
    } catch {
      case e: Exception => {
        log.error("Export is failed in [doArtExport], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdArtExportFailed") + e.getMessage()), target)
      }
    }
  }

  /**
   * To save the current article
   */
  def doStSave(target: AjaxRequestTarget): Unit = {
    try {
      log.info("Start: OMXD store save clicked"); val startTime = getLogTime
      ms.removeMsg(target)
      log.debug("Do St save operation")
      ms.xdBtnPnl.isStoreCalcDone match {
        case true => {
          val lbStArtEnty = ListBuffer[OMXDArticleEntity]().+=(ms.xdArtPnl.getCurrentIndexArticle)
          val sbRes = validate.isValidForSave(lbStArtEnty)
          (sbRes.length() > 0) match {
            case true => ms.showInfoMsg(sbRes.toString(), target)
            case false => {
              if(ms.xdArtPnl.selFLEnty.get.isNewDist) ms.xdArtPnl.readGlue.doSyncForRush(lbStArtEnty)
              else ms.xdArtPnl.readGlue.doSync(lbStArtEnty)
            if(ms.isNewDist) doStRefreshForRush(target, false)
            else doStRefresh(target, false)
              //ms.showInfo("omsdStSaveSuccess", target)
            }
          }
        }

        case _ => ms.showInfo("storesAssignQtyIsChanged", target)
      } //end of st calc check.
      log.info("End: OMXD store save clicked" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error("St view save is failed in [doStSave], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdStSaveFailed") + e.getMessage()), target)
      }
    }
  } //end of doSave

  /**
   * To refresh the current article in store view.
   */
  def doStRefresh(target: AjaxRequestTarget, fetchFromNew: Boolean = true): Unit = {
    try {
      log.info("Start: OMXD store refresh clicked"); val startTime = getLogTime
      ms.removeMsg(target)
      /* Get the current selected indexed article */
      var currIndexArticle = ms.xdArtPnl.getCurrentIndexArticle
      /* To check whether the selected article */
      if (currIndexArticle != null) {
        (currIndexArticle.tid == -1) match {
          case true => currIndexArticle.tid_=(ms.xdArtPnl.readGlue.getRuSuTid(currIndexArticle.projId));
          case _ => /* This is existing tid for an article */
        }
        log.debug(" Refreshed tid, ordNo, avg:" + currIndexArticle.tid + ", " + currIndexArticle.ordNo + ", " + currIndexArticle.avg)

        /* Get the only selected entity from DB, to refresh the store view */
        var dbOmSdArtEntyLi: Option[OMXDArticleEntity] = None

        (fetchFromNew && currIndexArticle.is1StAddArtcile) match {
          case true => dbOmSdArtEntyLi = ms.xdArtPnl.readGlue.getSelectedAddArticles(currIndexArticle.tidProjArtId).headOption
          case _ => dbOmSdArtEntyLi = ms.xdArtPnl.readGlue.getExistsArticle(currIndexArticle, fetchFromNew).headOption
        }

        log.debug("dbOmSdArtEnty" + dbOmSdArtEntyLi)
        dbOmSdArtEntyLi match {
          case Some(x) => {
            val selIndex = ms.xdArtPnl._masterList.indexOf(ms.xdArtPnl.getCurrentIndexArticle)
            if (selIndex != -1) {
              /* Update the master list entity with db entity, and then launch the store panel */
              /* Set calc fields, and dist upd status, QC_21566 fix */
              x.evaluateCalcFields()
              ms.xdArtPnl._masterList(selIndex) = x
              ms.xdArtPnl.launchStorePanel(x)
              ms.xdPnl.showStoreView(target)
            } //end of index and db entity check 	
          }

          case _ => log.error(" ****** Store fresh failed for (tid, ordNo, avg):" + currIndexArticle.tid + ", " + currIndexArticle.ordNo + ", " + currIndexArticle.avg)
        } //enf of match case.

        /* Set the button panel statuses accordingly */
        ms.xdBtnPnl.stEnSaveStatus_=(false); ms.xdBtnPnl.stEnCalcStatus_=(false);
        target.add(ms.xdBtnPnl.stwmc)
      } //end of selected entity null check.

      log.info("End: OMXD store refresh clicked" + getLogDuration(startTime))
      //ms.showInfo("omsdRefreshSuccess", target)
    } catch {
      case e: Exception => {
        log.error("St view refresh is failed in [doStRefresh], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdRefreshFailed") + e.getMessage()), target)
      }
    }
  } //end of doStRefresh
  
  
  
  /**
   * To refresh the current article in store view.
   */
  def doStRefreshForRush(target: AjaxRequestTarget, fetchFromNew: Boolean = true): Unit = {
    try {
      log.info("Start: OMXD Rush New store refresh clicked"); val startTime = getLogTime
      ms.removeMsg(target)
      /* Get the current selected indexed article */
      var currIndexArticle = ms.xdArtPnl.getCurrentIndexArticle
     
     
        log.debug(" Refreshed avg:" + currIndexArticle.avg)

        /* Get the only selected entity from DB, to refresh the store view */
        var dbOmSdArtEntyLi: Option[OMXDArticleEntity] = None
        
        (fetchFromNew && currIndexArticle.is1StAddArtcile) match {
          case true => dbOmSdArtEntyLi = ms.xdArtPnl.readGlue.getSelectedAddArticles(currIndexArticle.tidProjArtId).headOption
          case _ => dbOmSdArtEntyLi = ms.xdArtPnl.readGlue.getExistsArticleForRush(currIndexArticle, fetchFromNew).headOption
        }

        log.debug("dbOmSdArtEnty" + dbOmSdArtEntyLi)
        dbOmSdArtEntyLi match {
          case Some(x) => {
            val selIndex = ms.xdArtPnl._masterList.indexOf(ms.xdArtPnl.getCurrentIndexArticle)
            if (selIndex != -1) {
              /* Update the master list entity with db entity, and then launch the store panel */
              /* Set calc fields, and dist upd status, QC_21566 fix */
              x.evaluateCalcFieldsForRush()
              ms.xdArtPnl._masterList(selIndex) = x

              ms.xdArtPnl.launchStorePanel(x)
              ms.xdPnl.showStoreView(target)
            } //end of index and db entity check  
          }

          case _ =>{
            val selIndex = ms.xdArtPnl._masterList.indexOf(ms.xdArtPnl.getCurrentIndexArticle)
            val selectedArt = ms.xdArtPnl.selArtEnty
         
             selectedArt.dcEntities.flatMap(_.stEntities).filter(_.changeType==StateChangeType.UPDATE).foreach(_.distQty_=(0f) )
             if (selIndex != -1) {
              /* Update the master list entity with db entity, and then launch the store panel */
              /* Set calc fields, and dist upd status, QC_21566 fix */
              selectedArt.evaluateCalcFieldsForRush()
              ms.xdArtPnl._masterList(selIndex) = selectedArt

              ms.xdArtPnl.launchStorePanel(selectedArt)
              ms.xdPnl.showStoreView(target)
          }
            }
        } //enf of match case.

        /* Set the button panel statuses accordingly */
        ms.xdBtnPnl.stEnSaveStatus_=(false); ms.xdBtnPnl.stEnCalcStatus_=(false);
        target.add(ms.xdBtnPnl.stwmc)
      //} //end of selected entity null check.

      log.info("End: OMXD Rush New store refresh clicked" + getLogDuration(startTime))
      //ms.showInfo("omsdRefreshSuccess", target)
    } catch {
      case e: Exception => {
        log.error("St view refresh is failed in [doStRefresh], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdRefreshForRushFailed") + e.getMessage()), target)
      }
    }
  } //end of doStRefresh

  /**
   * To run the store calculation.
   */
  def doStCalc(target: AjaxRequestTarget): Unit = {
    try {
      ms.removeMsg(target)
     log.info(s"${RootAppConstants.TRANS_BEGIN} OMXD store calculation process started")
      val currIndexArt = ms.xdArtPnl.getCurrentIndexArticle
      var roundVal =0f
      if (currIndexArt != null) {

        (ms.getFilterEntity.get.isRushNew) match {
         case true => {
           roundVal = currIndexArt.dcEntities.flatMap(_.stEntities).foldLeft(0f)(_+_.distQty) 
           currIndexArt.ordQty =roundVal
         }
         case _ =>  roundVal = getRounded2DCSuppMOQ(currIndexArt.getRoundParams(currIndexArt.getStoreOrdQty))
        }
       currIndexArt.doRunCalcRoutine(currIndexArt.STORE, ms.xdStPnl.calcRoutine, roundVal)

        ms.xdArtPnl.launchStorePanel(currIndexArt); ms.xdPnl.showStoreView(target)
        target.add(ms.xdBtnPnl.stwmc)
        if ((currIndexArt.ordQty == roundVal) || (currIndexArt.ordQty == 0)) ms.xdBtnPnl.stEnCalcStatus_=(false)
        else ms.showErrorMsg(ms.getKeyValue("ordQtyNtFitToMoq", HashMap("suppNo" -> currIndexArt.suppNo.toString, "moq" -> (currIndexArt.suppMoq.toString + (if (currIndexArt.suppOrdFactor) "[X]" else "[ ]")))), target)
      }
       log.info(s"${RootAppConstants.TRANS_END} OMXD store calculation process ended")
    } catch {
      case e: Exception => {
        log.error("St calculation is failed in [doStCalc], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdStCalcFailed") + e.getMessage()), target)
      }
    }
  } //end of doStCalc

  /**
   * To show the article view.
   */
  def doStBackToArtView(target: AjaxRequestTarget): Unit = {
    try {
      ms.removeMsg(target)
      log.info(s"${RootAppConstants.TRANS_BEGIN} OMXD back to article view process started")
      ms.xdBtnPnl.isStoreCalcDone match {
        case true => {
          ms.xdBtnPnl.stEnSaveStatus match {
            case true => doStSave(target)
            case _ => /* Store save already done */
          }

          if(ms.getFilterEntity().get.isNewDist) ms.xdArtPnl._masterList.foreach(_.evaluateCalcFieldsForRush())
          else ms.xdArtPnl._masterList.foreach(_.evaluateCalcFields())

          /* Enable art save btn, if store is updated */
          if (ms.xdArtPnl._masterList.filter(_.isArtleUpdated()).nonEmpty) ms.xdBtnPnl.setArtSavebtnStatus(true)

          /* Show the article view and then update the btn status accordingly */
          ms.xdPnl.showArticleView(target)
          ms.xdBtnPnl.setButtonStatus(validate.getCurrentStatus(ms.xdArtPnl._masterList)); target.add(ms.xdBtnPnl.artwmc)
          ms.xdDcPanel._dcmasterList.clear()
          val currentArtindex = ms.xdArtPnl._masterList.indexOf(ms.xdArtPnl.getCurrentIndexArticle)
          val artEnty = ms.xdArtPnl._masterList(currentArtindex)
          ms.xdDcPanel._dcmasterList.appendAll(artEnty.dcEntities.sortWith((a, b) => (a._dcno < b._dcno)))
          
          target.add(ms.xdDcPanel.dcwmc) 
        }

        case _ => ms.showInfo("storesAssignQtyIsChanged", target)
      } //end of st calc check
      log.info(s"${RootAppConstants.TRANS_END} OMXD back to article view process ended")
    } catch {
      case e: Exception => {
        log.error("Back to article view is failed in [doStBackToArtView], reason:" ,e)
      }
    }
  }

  def doResend(target: AjaxRequestTarget): Unit = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} Start: OMXD Resend clicked"); val startTime = getLogTime
    val selOrds = ms.xdArtPnl._masterList.filter(_.isSelected).flatMap(_.dcEntities).groupBy(_.distOrderNo).keySet
    selOrds.isEmpty match {
      case true => ms.showErrorMsg(ms.getKeyVal("ReqAtLeastOneOrder"), target)
      case false => {
        var modifiedOrders = ""
        selOrds.foreach(ordNo => {
          if (filterSuppDCCommOrds4Resend(ms.xdArtPnl._masterList.flatMap(_.dcEntities).filter(_.distOrderNo == ordNo))) modifiedOrders = modifiedOrders + ordNo + ","
        })
        if (modifiedOrders.equals("")) {
          callSupplierComm(ms.xdArtPnl._masterList.filter(ele => ele.isSelected), RootAppConstants.UPDATE_MODE_PRICE_QUANTITY, false, true)
        } else ms.showErrorMsg(ms.getKeyValue("ordResendNtPossible", HashMap("ordNr" -> modifiedOrders.dropRight(1))), target)
      }
    }
    log.info(s"${RootAppConstants.TRANS_END} End: OMXD Resend clicked" + getLogDuration(startTime))
  } //end of doExport

  /**
   * Send the new or updated orders to the supplier communication screen.
   * @params:  dbOrdList - List of orders from DB, mode: "UPDATE_MODE_PRICE"/"UPDATE_MODE_QUANTITY"/"UPDATE_MODE_OM"
   */
  def callSupplierComm(masterArtList: ListBuffer[OMXDArticleEntity], mode: String, isSplitAllowed: Boolean = false, isResendOnly:Boolean = false) = {

    if (masterArtList.size > 0 && !(mode.trim().equals(""))) {

      log.debug("callSupplierComm from OMXD on " + mode)

      var submitParameters: PageParameters = new PageParameters
      val dtFmt = RootApp.dateFormat
      
      val artEntLi = masterArtList.filter(_.dbOrdQty >= 0)
      val selFLEnty = ms.xdArtPnl.selFLEnty
      val isDeliveryDateChanged = validate.isDelDayChanged(masterArtList)

      submitParameters.set("paramMode", mode)
      submitParameters.set("paramView", RootAppConstants.ORDER_MAINTENANCE)

      submitParameters.set("paramPuar", selFLEnty.get.puar)
      submitParameters.set("paramSlHierNo", RootApp.vl_HierLfd)
      submitParameters.set("paramSlNo", RootApp.vl)      
      submitParameters.set("paramDcNo", selFLEnty.get.dcNo)     
      submitParameters.set("isSplitAllowed", isSplitAllowed)
      submitParameters.set("paramResend", isResendOnly)
      submitParameters.set("delDatesForDCs", selFLEnty.get.dcDeldateMapToString(selFLEnty.get.dcDeldateMap))
      ms.pageParameters.set("delDatesForDCs", selFLEnty.get.dcDeldateMapToString(selFLEnty.get.dcDeldateMap))
      if (selFLEnty.get.ordDay != null)
        submitParameters.set("paramOrdDate", dtFmt.format(selFLEnty.get.ordDay))
      else submitParameters.set("paramOrdDate", "EMPTY")

      if (selFLEnty.get.delDayFrom != null){
        submitParameters.set("paramdelDate", dtFmt.format(selFLEnty.get.delDayFrom))
         ms.pageParameters.set("paramdelDate", dtFmt.format(selFLEnty.get.delDayFrom))}
      else {submitParameters.set("paramdelDate", "EMPTY"); ms.pageParameters.set("paramdelDate", "EMPTY")}

      if (selFLEnty.get.delDayUntil != null){
        submitParameters.set("paramDelDateUntil", dtFmt.format(selFLEnty.get.delDayUntil))
        ms.pageParameters.set("paramDelDateUntil", dtFmt.format(selFLEnty.get.delDayUntil))}
      else {submitParameters.set("paramDelDateUntil", "EMPTY"); ms.pageParameters.set("paramDelDateUntil",  "EMPTY")}

      if (selFLEnty.get.ordType != null && (mode == RootAppConstants.NOTIFY_MODE || mode == RootAppConstants.SEND_ORDER_MODE))
        submitParameters.set("paramOrdType", selFLEnty.get.ordType)
      else if (selFLEnty.get.ordType != null && selFLEnty.get.ordType.equals(RootAppConstants.RUSH_TYP) && (mode == RootAppConstants.UPDATE_MODE_PRICE || mode == RootAppConstants.UPDATE_MODE_QUANTITY || mode == RootAppConstants.UPDATE_MODE_PRICE_QUANTITY)) {
        submitParameters.set("paramOrdType", RootAppConstants.RUSH_TYP_UPDT)
        submitParameters.set("paramSup", selFLEnty.get.suppNos)
      }
      else if (selFLEnty.get.ordType != null && selFLEnty.get.ordType.equals(RootAppConstants.BBXD_TYP) && (mode == RootAppConstants.UPDATE_MODE_PRICE || mode == RootAppConstants.UPDATE_MODE_QUANTITY || mode == RootAppConstants.UPDATE_MODE_PRICE_QUANTITY)) {
        submitParameters.set("paramOrdType", RootAppConstants.BBXD_TYP_UPDT)
        submitParameters.set("paramSup", selFLEnty.get.suppNos)
      }
      else submitParameters.set("paramOrdType", "EMPTY")

      if (!(selFLEnty.get.ordType != null && (mode == RootAppConstants.NOTIFY_MODE || mode == RootAppConstants.SEND_ORDER_MODE))){
      if (selFLEnty.get.supNo != null && !selFLEnty.get.supNo.equals(""))
        submitParameters.set("paramSupNo", selFLEnty.get.supNo)
      else submitParameters.set("paramSupNo", "EMPTY")      
      submitParameters.set("paramDcNo", selFLEnty.get.dcNo)
      }
      
      if (selFLEnty.get.supNo != null && !selFLEnty.get.supNo.equals(""))
        submitParameters.set("paramSupNo", selFLEnty.get.supNo)
      else submitParameters.set("paramSupNo", "EMPTY")      
      submitParameters.set("paramDcNo", selFLEnty.get.dcNo)

      submitParameters.set("isDeliveryDateUpdate", isDeliveryDateChanged)
     
      if(selFLEnty.get.ordType != null && 
          (selFLEnty.get.ordType.equals(RootAppConstants.RUSH_TYP) || selFLEnty.get.ordType.equals(RootAppConstants.BBXD_TYP)) 
              && (mode == RootAppConstants.UPDATE_MODE_PRICE || mode == RootAppConstants.UPDATE_MODE_QUANTITY || mode == RootAppConstants.UPDATE_MODE_PRICE_QUANTITY)){
        submitParameters.set("paramOrdNoInCondition", artEntLi.flatMap(_.dcEntities).map(_.distOrderNo).distinct.mkString(","))
        ms.pageParameters.set("paramOrdNoInCondition", artEntLi.flatMap(_.dcEntities).map(_.distOrderNo).distinct.mkString(","))
      }
      else submitParameters.set("paramOrdNoInCondition", artEntLi.map(_.ordNo).distinct.mkString(","))
      ms.pageParameters.set("paramMode", mode)
      ms.pageParameters.set("isSplitAllowed", isSplitAllowed)
      ms.pageParameters.set("paramResend", isResendOnly)

      log.info("Submit parameters for nagavation to supplier communication screen from OMXD " + submitParameters)
      ms.setResponsePage(classOf[SCScreen], submitParameters.mergeWith(ms.pageParameters))
    }
  }

  def getCurrentStatus: String = validate.getCurrentStatus(ms.xdArtPnl._masterList)

  /**
   * To print the existing orders.
   */
  def printArticleInfo(artEntyOption: Option[OMXDArticleEntity] = None) = {
    if (artEntyOption == None) {
      ms.xdPnl.articlePnl._masterList.foreach(art => {
        log.debug("************ Art No: " + art.avg + " *** ord no:" + art.ordNo + " Art Status: " + art.getChangeType)
        art.stores.foreach(stEnty => {
          log.debug("    Store no:" + stEnty.sid + " --> " + stEnty.changeType)
        })
        log.debug("                                                               ")
      })
    } else {
      val art = artEntyOption.get
      log.debug("************ Art No: " + art.avg + " *** ord no:" + art.ordNo + " Art Status: " + art.getChangeType)
      art.stores.foreach(stEnty => {
        log.debug("    Store no:" + stEnty.sid + " --> " + stEnty.changeType)
      })
      art.stores.foreach(stEnty => {
        log.debug("    Store no:" + stEnty.sid + " - " + stEnty.distQty + " [" + stEnty.distQty1 + " - " + stEnty.distQty2 + " - " + stEnty.distQty3 + " - " + stEnty.distQty4 + " ]")
      })

      log.debug("                                                               ")
    }
  } //end of printArticleInfo

  /**
   * Will be used to enable/disable split button in supp.communication screen.
   */
  val isArtViewMixedStExists = () => {
    var result = false
    val lbStEnty = ms.xdArtPnl._masterList.map(art => {
      (!result && art.isSplitAllowed) match {
        case true => {
          val sts = art.stores.filter(_.distQty > 0)
          result = ((sts.filter(_.isIslandSt).nonEmpty && sts.filterNot(_.isIslandSt).nonEmpty) ||
            (sts.filter(st => st.isIslandSt && st.tid > 0).map(_.stGrId).distinct.size > 1))
        }
        case _ => /* Do nothing */
      }
    })

    result
  } //end of isArtViewMixedStExists

  /**
   * Save msg for ArtView.
   */
  val isArtViewSaveMsgRequired = () => {
    var result = false
    val lbStEnty = ms.xdArtPnl._masterList.map(art => {
      (!result && art.isSplitAllowed && (art.getChangeType == StateChangeType.ADD || art.getChangeType == StateChangeType.UPDATE) && art.isQtyChanged()) match { //
        case true => {
          result = ((art.isILandOrd() && (art.isMLandStModified || art.isILandStModified)) || (art.isMLandOrd() && art.isILandStModified))
        }
        case _ => /* Do nothing */
      }
    })

    result
  } //end of isArtViewMixedStExists

  /**
   * Save msg for St View.
   */
  val isStViewSaveMsgRequired = () => {
    var result = false
    val currArt = ms.xdArtPnl.getCurrentIndexArticle
    if (ms.xdArtPnl != null && currArt != null && currArt.isSplitAllowed &&
      (currArt.getChangeType == StateChangeType.ADD || currArt.getChangeType == StateChangeType.UPDATE) && currArt.isQtyChanged()) {
      result = ((currArt.isILandOrd() && (currArt.isMLandStModified || currArt.isILandStModified)) || (currArt.isMLandOrd() && currArt.isILandStModified))
    }

    result
  }

  val isArtSaveMsgReq = () => (ms.getFilterEntity.get.isRushUpd && isArtViewSaveMsgRequired())

  val isStSaveMsgReq = () => (ms.getFilterEntity.get.isRushUpd && isStViewSaveMsgRequired())

  def setFilterDeliveryDate(target: AjaxRequestTarget): Unit = {
    val oldDelDayFrom = ms.getFilterEntity.get.delDayFrom
    val oldDelDayUntil = ms.getFilterEntity.get.delDayUntil
    val newDelDayFrom = ms.xdPnl.articlePnl._masterList.groupBy(_.distDelDay).keySet.min
    val newDelDayUntil = ms.xdPnl.articlePnl._masterList.groupBy(_.distDelDay).keySet.max
    if (!(DateUtil.isSameDay(oldDelDayFrom, newDelDayFrom)) || (!DateUtil.isSameDay(oldDelDayUntil, newDelDayUntil))) {
      /**Setting new delivery dates in Filter entity*/
      ms.xdPnl.articlePnl.selFLEnty.get.delDayFrom_=(newDelDayFrom)
      ms.xdPnl.articlePnl.selFLEnty.get.delDayUntil_=(newDelDayUntil)

      ms.pageParameters.set("paramDelDayFrom", ms.rootSession.dateFormat format newDelDayFrom)
      ms.pageParameters.set("paramDelDayUntil", ms.rootSession.dateFormat format newDelDayUntil)
      /**Wrap the  delivery day*/
      ms.yellowPanel.vDeliveryDay_=((ms.rootSession.dateFormat format newDelDayFrom) + " - " + (ms.rootSession.dateFormat format newDelDayUntil))

      /**Setting new delivery dates in yellow panel*/
      target.add(ms.yellowPanel.delDayLink)
      /**Setting new delivery dates in Filter panel*/
      ms.yellowPanel.modalpanel.filterEnty.delDayFrom_=(newDelDayFrom); ms.yellowPanel.modalpanel.filterEnty.delDayUntil_=(newDelDayUntil)
      target.add(ms.yellowPanel.modalpanel.delDayFrom); target.add(ms.yellowPanel.modalpanel.delDayUntil)
    }

  }
  
  val suppCommStatusLi = List(RootAppConstants.STATUS_PR_UPD, RootAppConstants.STATUS_QU_UPD, RootAppConstants.STATUS_ADD, RootAppConstants.STATUS_PRE_DEL, RootAppConstants.STATUS_PR_QU_UPD)
  
  def filterSuppDCCommOrds4Resend(ordArtDCEnty: ListBuffer[OMXDDCEntity]): Boolean = (ordArtDCEnty.filter(artDC => suppCommStatusLi.contains(artDC.getUpdStatus)).size > 0 || ordArtDCEnty.head.ordStatus.equals(RootAppConstants.STATUS_DAT_UPD))
  
  def filterSuppCommOrds4Resend(ordArtEnty: ListBuffer[OMXDArticleEntity]): Boolean = (ordArtEnty.filter(art => suppCommStatusLi.contains(art.distUpdStatus)).size > 0 || ordArtEnty.head.ordStatus.equals(RootAppConstants.STATUS_DAT_UPD))
  def filterSuppCommArt4Resend(ordArtEnty: OMXDArticleEntity): Boolean = !(  suppCommStatusLi.contains(ordArtEnty.distUpdStatus)|| ordArtEnty.ordStatus.equals(RootAppConstants.STATUS_DAT_UPD))

}//end class