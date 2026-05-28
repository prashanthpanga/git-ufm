package net.metrosystems.ufm.ordermaintenance.stocdist

import java.util.Date

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import scala.math.abs

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.request.mapper.parameter.PageParameters

import net.metrosystems.base.util.DateUtil.getLogDuration
import net.metrosystems.base.util.DateUtil.getLogTime
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDArticleEntity
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDArticleOrderEntity
import net.metrosystems.ufm.suppliercommunication.SCScreen


/**
 * Util class which are executed for order type 'Stoc Dist.'
 */
@serializable
class OMSDOperations(ms: OMScreen) {
  val validate = new OMSDValidation(ms)

  /**
   * To save articles to DB
   */
  def doArtSave(target: AjaxRequestTarget): Unit = {
    try {
      log.info(s"${RootAppConstants.TRANS_BEGIN} Start: OMSD Article save clicked"); val startTime = getLogTime
      ms.removeMsg(target)
      val filterEntity  = ms.yellowPanel.modalpanel.filterEnty
      (filterEntity.artSelect == RootAppConstants.ONLY_ART || filterEntity.artSelect== RootAppConstants.ART_ORD )  match {
        case true => ms.sdArtOrdPnl.readGlue.doSync(ms.sdArtOrdPnl._masterList.flatMap(_.orderList).to[ListBuffer], false)
        case false => ms.sdArtPnl.readGlue.doSync(ms.sdArtPnl._masterList, false)
      }
      
     // ms.sdArtPnl.readGlue.doSync(artList, false)
      ms.sdBtnPnl.setArtSavebtnStatus(false); ms.sdBtnPnl.canEditCurrDist_=(false)
      log.info("End: OMSD artilce save clicked" + getLogDuration(startTime))
      doCallSuppCommunication(target)
      ms.showInfo("omsdSaveArticleSuccess", target)
    } catch {
      case e: Exception => {
        log.error("Articles sync operation with DB is failed in [doArtSave], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdSaveArticleFailed") + e.getMessage()), target)
      }
    }
    log.info(s"${RootAppConstants.TRANS_END} OMSD Article save process ended")
  } //end of doSave

  /**
   * To refresh articles, it will sync with DB
   */
  def doArtRefresh(target: AjaxRequestTarget): Unit = {
    try {
      log.info("Start: OMSD article refresh clicked"); val startTime = getLogTime
      ms.removeMsg(target)
      var selArtDelDay: Date = null
      var selArtStatus: String = null
      val filterEntity = ms.yellowPanel.modalpanel.filterEnty
      (filterEntity.artSelect == RootAppConstants.ONLY_ART || filterEntity.artSelect == RootAppConstants.ART_ORD) match {
        case true => {
          ms.sdArtOrdPnl._masterList.clear()
          var artList = ms.sdArtOrdPnl.getEntityData(true)
          artList = artList.map(ele => {
            if (ms.MoqPermap.isDefinedAt(ele.projId))
              ele.orderList.map(_.reqPerc__=(ms.MoqPermap.get(ele.projId).getOrElse(0)))
            ele
          }).sortBy(artEnty => (artEnty.art, artEnty.variant, artEnty.gebi))
          ms.sdArtOrdPnl._masterList.appendAll(artList)
          ms.sdArtOrdPnl.selArtEnty_=(if (ms.sdArtOrdPnl._masterList.size > 0) ms.sdArtOrdPnl._masterList.head else null)
          ms.sdArtOrdPnl.isAllArtsSelected_=(false)
          ms.sdArtOrdPnl.tabIndex = 1
          target.add(ms.sdArtOrdPnl.artWmc)
          target.appendJavaScript("$('input:text:visible:enabled:first').select();")
          selArtDelDay = { if (ms.sdArtOrdPnl.selArtEnty != null) { ms.sdArtOrdPnl.selArtEnty.distDelDay } else { if (ms.sdArtOrdPnl._masterList.size > 0) ms.sdArtOrdPnl.selArtEnty.distDelDay else null } }
          selArtStatus = { if (ms.sdArtOrdPnl.selArtEnty != null) { ms.sdArtOrdPnl.selArtEnty.distUpdStatus } else { if (ms.sdArtOrdPnl._masterList.size > 0) ms.sdArtOrdPnl.selArtEnty.distUpdStatus else null } }
        }
        case false => {
          ms.sdArtPnl._masterList.clear()
          var artList = ms.sdArtPnl.getEntityData(true)
          ms.sdPnl.showArticleView(target)
          artList = artList.map(ele => {
            if (ms.MoqPermap.isDefinedAt(ele.projId))
              ele.reqPerc__=(ms.MoqPermap.get(ele.projId).getOrElse(0))
            ele
          }).sortBy(artEnty => (artEnty.art, artEnty.variant, artEnty.gebi, artEnty.stocDelDay, artEnty.ordNo))
          ms.sdArtPnl._masterList.appendAll(artList)
          ms.sdArtPnl.selArtEnty_=(if (ms.sdArtPnl._masterList.size > 0) ms.sdArtPnl._masterList.head else null)
          ms.sdArtPnl.isAllArtsSelected_=(false)
          target.add(ms.sdArtPnl.artWmc)
          selArtDelDay = { if (ms.sdArtPnl.selArtEnty != null) { ms.sdArtPnl.selArtEnty.distDelDay } else { if (ms.sdArtPnl._masterList.size > 0) ms.sdArtPnl.selArtEnty.distDelDay else null } }
          selArtStatus = { if (ms.sdArtPnl.selArtEnty != null) { ms.sdArtPnl.selArtEnty.distUpdStatus } else { if (ms.sdArtPnl._masterList.size > 0) ms.sdArtPnl.selArtEnty.distUpdStatus else null } }
        }
      }
      /*ms.sdArtPnl._masterList.clear();
     // ms.sdArtPnl._masterList.appendAll(ms.sdArtPnl.getArticles().sortBy(artEnty => (artEnty.art, artEnty.variant, artEnty.gebi, artEnty.stocDelDay, artEnty.ordNo)))
      ms.sdArtPnl.selArtEnty_=(if (ms.sdArtPnl._masterList.size > 0) ms.sdArtPnl._masterList.head else null)
       Select all check box is unselected 
      ms.sdArtPnl.isAllArtsSelected_=(false)
      target.add(ms.sdArtPnl.artWmc)

      ms.sdBtnPnl.canEditCurrDist_=(false)
      val selArtDelDay = { if (ms.sdArtPnl.selArtEnty != null) { ms.sdArtPnl.selArtEnty.distDelDay } else { if (ms.sdArtPnl._masterList.size > 0) ms.sdArtPnl.selArtEnty.distDelDay else null } }
      val selArtStatus = { if (ms.sdArtPnl.selArtEnty != null) { ms.sdArtPnl.selArtEnty.distUpdStatus } else { if (ms.sdArtPnl._masterList.size > 0) ms.sdArtPnl.selArtEnty.distUpdStatus else null } }*/
      ms.sdBtnPnl.setButtonStatus(selArtDelDay, selArtStatus);
      target.add(ms.sdBtnPnl.artwmc)
      log.info("End: OMSD article refresh clicked" + getLogDuration(startTime))
      //ms.showInfo("omsdRefreshSuccess", target)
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
      log.info(s"${RootAppConstants.TRANS_BEGIN} Start: OMSD article delete clicked"); val startTime = getLogTime
      ms.removeMsg(target)
      log.debug("Do Art delete operation")
      ms.sdArtPnl._masterList.filter(_.isSelected).view.foreach(delArt => {
        delArt.setChangeType(StateChangeType.DELETE)
        delArt.isSelected_=(false)
        ms.sdBtnPnl.setArtSavebtnStatus(true)
      })
      target.add(ms.sdArtPnl.artWmc); target.add(ms.sdBtnPnl.artwmc)
      log.info(s"${RootAppConstants.TRANS_END} End: OMSD article delete clicked" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error("Articles delete is failed in [doArtDelete], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdArtDeleteFailed") + e.getMessage()), target)
      }
    }
  } //end of doDelete

  /**
   * To make the article eligible for qty upd
   */
  def doArtQtyUpd(target: AjaxRequestTarget): Unit = {
    try {
      log.info(s"${RootAppConstants.TRANS_BEGIN} Start: OMSD article qty update clicked"); val startTime = getLogTime
      ms.removeMsg(target)
      log.debug("Do Art qty upd operation")
      ms.sdBtnPnl.canEditCurrDist_=(true)
      target.add(ms.sdArtPnl.artWmc)
      log.info(s"${RootAppConstants.TRANS_END} End: OMSD article qty update clicked" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error("Quantity update is failed in [doArtQtyUpd], reason:",e)
        ms.showErrorMsg((ms.getKeyVal("omsdQtyUpdFailed") + e.getMessage()), target)
      }
    }
  } //end of doQtyUpd

  /**
   * To export the data.
   */
  def doArtExport(target: AjaxRequestTarget): Unit = {
    try {
      log.info(s"${RootAppConstants.TRANS_BEGIN} Start: OMSD export clicked"); val startTime = getLogTime
      ms.removeMsg(target)
       val filterEntity  = ms.yellowPanel.modalpanel.filterEnty
      (filterEntity.artSelect == RootAppConstants.ONLY_ART || filterEntity.artSelect == RootAppConstants.ART_ORD) match {
        case true => {
          ms.sdArtPnl.readGlue.doSync(ms.sdArtOrdPnl._masterList.flatMap(_.orderList).to[ListBuffer], true)
        }
        case false => {
          ms.sdArtPnl.readGlue.doSync(ms.sdArtPnl._masterList, true)
        }
      }
        ms.sdBtnPnl.setArtSavebtnStatus(false); ms.sdBtnPnl.canEditCurrDist_=(true)
      /* If user do export in 'new' mode the screen will refresh in 'exp' mode*/
      ms.sdArtPnl.readGlue.setFilterNewDistStatus(true)
      ms.pageParameters.set("paramIsNewDist", true)
      ms.yellowPanel.modalpanel.filterEnty.isNewDist_=(true)
     // ms.yellowPanel.modalpanel.filterEnty.artSelect = RootAppConstants.ONLY_ORD
      ms.yellowPanel.disTypeValue_=(ms.yellowPanel.getDisplayType)
      target.add(ms.yellowPanel.wmc)
      log.info("End: OMSD export clicked" + getLogDuration(startTime))
      doArtRefresh(target)
      ms.showInfo("omsdArtExportSuccess", target)
    } catch {
      case e: Exception => {
        log.error("Export is failed in [doArtExport], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdArtExportFailed") + e.getMessage()), target)
      }
    }
    log.info(s"${RootAppConstants.TRANS_END}  export process ended")
  }

  /**
   * To save the current article
   */
  def doStSave(target: AjaxRequestTarget): Unit = {
    try {
      log.info("Start: OMSD store save clicked"); val startTime = getLogTime
      ms.removeMsg(target)
      log.debug("Do St save operation")
      val filterEntity  = ms.yellowPanel.modalpanel.filterEnty
      (filterEntity.artSelect == RootAppConstants.ONLY_ART || filterEntity.artSelect == RootAppConstants.ART_ORD) match {
        case true => {
          ms.sdBtnPnl.isStoreCalcDone match {
            case true => {
              val lbStArtEnty = ListBuffer[OMSDArticleEntity]().++=(ms.sdArtOrdPnl.getCurrentIndexArticle.orderList)
              //printArticleInfo(Option(lbStArtEnty(0)))
              ms.sdArtOrdPnl.readGlue.doSync(lbStArtEnty, false)
              doStRefresh(target, false)
            }

            case _ => ms.showInfo("storesAssignQtyIsChanged", target)
          } //end of st calc check.

        } //ms.sdArtOrdPnl.readGlue.doSync(ms.sdArtOrdPnl._masterList.flatMap(_.orderList).to[ListBuffer], false)
        case false => {
          ms.sdBtnPnl.isStoreCalcDone match {
            case true => {
              val lbStArtEnty = ListBuffer[OMSDArticleEntity]().+=(ms.sdArtPnl.getCurrentIndexArticle)
              //printArticleInfo(Option(lbStArtEnty(0)))
              ms.sdArtPnl.readGlue.doSync(lbStArtEnty, false)
              doStRefresh(target, false)
            }

            case _ => ms.showInfo("storesAssignQtyIsChanged", target)
          } //end of st calc check.

        }
      }
            log.info("End: OMSD store save clicked" + getLogDuration(startTime))
      ms.showInfo("omsdStSaveSuccess", target)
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
      log.info("Start: OMSD store refresh clicked"); val startTime = getLogTime
      ms.removeMsg(target)
      val filterEntity  = ms.yellowPanel.modalpanel.filterEnty
      (filterEntity.artSelect == RootAppConstants.ONLY_ART || filterEntity.artSelect == RootAppConstants.ART_ORD) match {
        case true => {
          /* Get the current selected indexed article */
          var currIndexArticle = ms.sdArtOrdPnl.getCurrentIndexArticle
          /* To check whether the selected article */
          if (currIndexArticle != null) {

            /* Get the only selected entity from DB, to refresh the store view */
            var dbOmSdArtEntyLi: Option[OMSDArticleOrderEntity] = None
            dbOmSdArtEntyLi = ms.sdArtOrdPnl.readGlue.getOrdersForArticle(currIndexArticle).headOption
            /* (fetchFromNew && currIndexArticle.is1StAddArtcile) match {
          case true => dbOmSdArtEntyLi = ms.sdArtPnl.readGlue.getSelectedAddArticles(null,currIndexArticle.projArtId).headOption
          case _    => dbOmSdArtEntyLi = ms.sdArtPnl.readGlue.getExistsArticle(currIndexArticle, fetchFromNew).headOption
        }*/
            dbOmSdArtEntyLi = dbOmSdArtEntyLi.map(ele => {
              if (ms.MoqPermap.isDefinedAt(ele.projId))
                ele.reqPerc__=(ms.MoqPermap.get(ele.projId).getOrElse(0))
              ele
            })
            log.debug("dbOmSdArtEnty" + dbOmSdArtEntyLi)
            dbOmSdArtEntyLi match {
              case Some(x) => {
                val selIndex = ms.sdArtOrdPnl._masterList.indexOf(ms.sdArtOrdPnl.getCurrentIndexArticle)
                if (selIndex != -1) {
                  /* Update the master list entity with db entity, and then launch the store panel */
                  ms.sdArtOrdPnl._masterList(selIndex) = x

                  ms.sdArtOrdPnl.launchStorePanel(x,ms.sdArtOrdStPnl.orderNr)
                  ms.sdPnl.showStoreView(target)
                } //end of index and db entity check  
              }

              case _ => log.error(" ****** Store fresh failed for (tid, ordNo, avg):" + currIndexArticle.avg)
            } //enf of match case.

            /* Set the button panel statuses accordingly */
            ms.sdBtnPnl.stEnSaveStatus_=(false); ms.sdBtnPnl.stEnCalcStatus_=(false);
            target.add(ms.sdBtnPnl.stwmc)
            log.info("End: OMSD store refresh clicked" + getLogDuration(startTime))
          } //end of selected entity null check.
        }
        case false => {
          /* Get the current selected indexed article */
          var currIndexArticle = ms.sdArtPnl.getCurrentIndexArticle
          /* To check whether the selected article */
          if (currIndexArticle != null && currIndexArticle.tid != -1) {
            log.debug(" Refreshed tid, ordNo, avg:" + currIndexArticle.tid + ", " + currIndexArticle.ordNo + ", " + currIndexArticle.avg)

            /* Get the only selected entity from DB, to refresh the store view */
            var dbOmSdArtEntyLi: Option[OMSDArticleEntity] = None

            (fetchFromNew && currIndexArticle.is1StAddArtcile) match {
              case true => dbOmSdArtEntyLi = ms.sdArtPnl.readGlue.getSelectedAddArticles(currIndexArticle.tidProjArtId).headOption
              case _    => dbOmSdArtEntyLi = ms.sdArtPnl.readGlue.getExistsArticle(currIndexArticle, fetchFromNew).headOption
            }
            dbOmSdArtEntyLi = dbOmSdArtEntyLi.map(ele => {
              if (ms.MoqPermap.isDefinedAt(ele.projId))
                ele.reqPerc__=(ms.MoqPermap.get(ele.projId).getOrElse(0))
              ele
            })
            log.debug("dbOmSdArtEnty" + dbOmSdArtEntyLi)
            dbOmSdArtEntyLi match {
              case Some(x) => {
                val selIndex = ms.sdArtPnl._masterList.indexOf(ms.sdArtPnl.getCurrentIndexArticle)
                if (selIndex != -1) {
                  /* Update the master list entity with db entity, and then launch the store panel */
                  ms.sdArtPnl._masterList(selIndex) = x

                  ms.sdArtPnl.launchStorePanel(x)
                  ms.sdPnl.showStoreView(target)
                } //end of index and db entity check  
              }

              case _ => log.error(" ****** Store fresh failed for (tid, ordNo, avg):" + currIndexArticle.tid + ", " + currIndexArticle.ordNo + ", " + currIndexArticle.avg)
            } //enf of match case.

            /* Set the button panel statuses accordingly */
            ms.sdBtnPnl.stEnSaveStatus_=(false); ms.sdBtnPnl.stEnCalcStatus_=(false);
            target.add(ms.sdBtnPnl.stwmc)
            log.info("End: OMSD store refresh clicked" + getLogDuration(startTime))
          } //end of selected entity null check.
        }
      }


      //ms.showInfo("omsdRefreshSuccess", target)
    } catch {
      case e: Exception => {
        log.error("St view refresh is failed in [doStRefresh], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdRefreshFailed") + e.getMessage()), target)
      }
    }
  } //end of doStRefresh
  
  

  /**
   * To run the store calculation.
   */
  def doStCalc(target: AjaxRequestTarget): Unit = {
    try {
      ms.removeMsg(target)
      log.info(s"${RootAppConstants.TRANS_BEGIN} Store calculation process started")
      val filterEntity = ms.yellowPanel.modalpanel.filterEnty
      (filterEntity.artSelect == RootAppConstants.ONLY_ART || filterEntity.artSelect == RootAppConstants.ART_ORD) match {
        case true => {
          var currIndexArticle = ms.sdArtOrdPnl.getCurrentIndexArticle
          if (currIndexArticle != null) {

            (ms.sdArtOrdStPnl.orderNr == 0) match {
              case true => {
                var isDecimal=false
                if(ms.sdArtOrdPnl.getCurrentIndexArticle.moq% 1 != 0){
                isDecimal=true
                }
                else{
                isDecimal=false
                }
                var boxArtCalCheck = if(isDecimal ==true && RootApp.sqsBoxCap(filterEntity.puar.toInt).equalsIgnoreCase("1") && currIndexArticle.ordFactor == false && currIndexArticle.kgPiece==1)true else false
                log.info("box checckkkkkkkkkkkkk in storeee"+boxArtCalCheck)
                val calcEnty = currIndexArticle.doRunCalcRoutine(currIndexArticle.STORE, ms.sdArtOrdPnl.calcRoutine, reqPerc = currIndexArticle.reqPerc,isBoxArtCalCheck=boxArtCalCheck)

                val lstNegDCs = calcEnty.get.distEntity.filter(_.remQty < 0)
                if (calcEnty != None && lstNegDCs.size > 0) {
                  lstNegDCs.foreach(dc => {
                    ms.showErrorMsg((ms.getKeyVal("omStDistExceedsRemQty") + abs(dc.remQty)), target)

                  })

                } else {
                  ms.sdArtOrdPnl.launchStorePanel(currIndexArticle, ms.sdArtOrdStPnl.orderNr)
                  ms.sdPnl.showStoreView(target)
                  ms.sdBtnPnl.stEnCalcStatus_=(false); target.add(ms.sdBtnPnl.stwmc)
                }
              }
              case false => {
                currIndexArticle.orderList.filter(_.ordNo == ms.sdArtOrdStPnl.orderNr).headOption match {
                  case Some(ordEnty) => {
                    val maxAllowedNegitavieQty = UFMUtils.maxAllowedQtyBasedOnPerc(currIndexArticle.moq, currIndexArticle.ordFactor, currIndexArticle.reqPerc)
                    (ordEnty.checkRemQty <= 0 && abs(ordEnty.checkRemQty) > maxAllowedNegitavieQty) match {
                      case true => { ms.showErrorMsg((ms.getKeyVal("omStDistExceedsRemQty") + abs(ordEnty.checkRemQty)), target) }
                      case false => {
                          ms.sdArtOrdPnl.launchStorePanel1(currIndexArticle, ms.sdArtOrdStPnl.orderNr)
                          ms.sdPnl.showStoreView(target)
                          ms.sdBtnPnl.stEnCalcStatus_=(false); target.add(ms.sdBtnPnl.stwmc)
                      }
                    }

                  }
                  case None =>
                }
              }
            }
          }

        }
        case false => {
          /* Get the current selected indexed article */
          var currIndexArticle = ms.sdArtPnl.getCurrentIndexArticle
          val maxAllowedNegitavieQty = UFMUtils.maxAllowedQtyBasedOnPerc(currIndexArticle.moq, currIndexArticle.ordFactor, currIndexArticle.reqPerc)
          (currIndexArticle.remQty <= 0 && abs(currIndexArticle.remQty) > maxAllowedNegitavieQty) match {
            case true => { ms.showErrorMsg((ms.getKeyVal("omStDistExceedsRemQty") + abs(currIndexArticle.remQty)), target) }
            case false => {
              if (currIndexArticle != null) {
                ms.sdArtPnl.launchStorePanel(currIndexArticle)
                ms.sdPnl.showStoreView(target)

                ms.sdBtnPnl.stEnCalcStatus_=(false); target.add(ms.sdBtnPnl.stwmc)
              } //end of null check.
            }
          }
        }
      }
    } catch {
      case e: Exception => {
        log.error("St calculation is failed in [doStCalc], reason:" ,e)
        ms.showErrorMsg((ms.getKeyVal("omsdStCalcFailed") + e.getMessage()), target)
      }
    }
   log.info(s"${RootAppConstants.TRANS_END} Store calculation process ended")
  } //end of doStCalc

  /**
   * To show the article view.
   */
  def doStBackToArtView(target: AjaxRequestTarget): Unit = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} OMSD back to art view process started")
    try {
      ms.removeMsg(target)
      ms.sdBtnPnl.isStoreCalcDone match {
        case true => {
          ms.sdBtnPnl.stEnSaveStatus match {
            case true => doStSave(target)
            case _ => /* Store save already done */
          }
          val filterEntity = ms.yellowPanel.modalpanel.filterEnty
          (filterEntity.artSelect == RootAppConstants.ONLY_ART || filterEntity.artSelect == RootAppConstants.ART_ORD) match {
          case true => {
          ms.sdArtOrdPnl._masterList.foreach(_.evaluateCalcFields())   
          /* Enable art save btn, if store is updated */
          if (ms.sdArtOrdPnl._masterList.filter(_.isArtleUpdated()).nonEmpty) ms.sdBtnPnl.setArtSavebtnStatus(true)
          /* Show the article view and then update the btn status accordingly */
          ms.sdBtnPnl.setButtonStatus(ms.sdArtOrdPnl.selArtEnty.distDelDay, ms.sdArtOrdPnl.selArtEnty.distOrdStatus)
          target.add(ms.sdBtnPnl.artwmc)
          ms.sdPnl.showArticleView(target)
          }
          case false => {
          ms.sdArtPnl._masterList.foreach(_.evaluateCalcFields())
          /* Enable art save btn, if store is updated */
          if (ms.sdArtPnl._masterList.filter(_.isArtleUpdated()).nonEmpty) ms.sdBtnPnl.setArtSavebtnStatus(true)
            /* Show the article view and then update the btn status accordingly */
            ms.sdBtnPnl.setButtonStatus(ms.sdArtPnl.selArtEnty.distDelDay, ms.sdArtPnl.selArtEnty.distOrdStatus)
            target.add(ms.sdBtnPnl.artwmc)
            ms.sdPnl.showArticleView(target) 
            }
          }
        }
        case _ => ms.showInfo("storesAssignQtyIsChanged", target)
      } //end of st calc check
    } catch {
      case e: Exception => {
        log.error("Back to article view is failed in [doStBackToArtView], reason:" ,e)
      }
    }
    log.info(s"${RootAppConstants.TRANS_END} OMSD back to art view process ended")
  }

  /**
   * Send the updated orders to the supplier communication screen.
   * @params:  dbOrdList - List of orders from DB, mode: "UPDATE_MODE_PRICE"/"UPDATE_MODE_QUANTITY"/"UPDATE_MODE_OM"
   */
  def doCallSuppCommunication(target: AjaxRequestTarget) = {
    val dbArtList = ms.sdArtPnl._masterList
    if (!(ms.getFilterEntity.get.isNewDist)) {

      log.debug("%%%%%%%%%%%%%%%%%%%%%%%%%% DB ORDERS %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%")

      val mode = validate.getUpdateMode(dbArtList)
      log.debug("mode in callSupplierComm: " + mode)

      if (dbArtList.size > 0 && !(mode.trim().equals(""))) {
        callSupplierComm(dbArtList, mode)
      } else {
        log.info("Either article list is empy or mode is empty, now we call the refresh insted of calling supplier communication.")
        doArtRefresh(target)
      }
    } else doArtRefresh(target)
  } //end of callSupplierComm

  /**
   * Send the updated orders to the supplier communication screen.
   * @params:  dbOrdList - List of orders from DB, mode: "UPDATE_MODE_PRICE"/"UPDATE_MODE_QUANTITY"/"UPDATE_MODE_OM"
   */
  def callSupplierComm(dbArtList: ListBuffer[OMSDArticleEntity], mode: String) = {
    if (dbArtList.size > 0 && !(mode.trim().equals(""))) {
      log.debug("callSupplierComm from OMSD " + mode)
      var submitParameters: PageParameters = new PageParameters
      val dtFmt = RootApp.dateFormat
      val artEntLi = dbArtList.filter(_.isExportReq())
      val selFLEnty = ms.sdArtPnl.selFLEnty
      val orders = new StringBuffer()

      /* 
     * Prepare the orders for the multiple DC's.
     * If more than one dc exists set the dc parameter as blank
     * other wise set the dc number  as parameter.
     */
      submitParameters.set("paramMode", mode)
      submitParameters.set("paramView", RootAppConstants.ORDER_MAINTENANCE)

      submitParameters.set("paramPuar", selFLEnty.get.puar)
      submitParameters.set("paramSlHierNo", RootApp.vl_HierLfd)
      submitParameters.set("paramSlNo", RootApp.vl)
      submitParameters.set("paramDcNo", selFLEnty.get.dcNo)
      if (selFLEnty.get.ordDay != null)
        submitParameters.set("paramOrdDate", dtFmt.format(selFLEnty.get.ordDay))
      else submitParameters.set("paramOrdDate", "EMPTY")

      /**check navigation from stock order to stock distribution, set the dates*/
      if (selFLEnty.get.delDayFrom != null && ms.isBacktoStockView) {
        val newDelDayFrom = artEntLi.groupBy(_.distDelDay).keySet.min
        ms.pageParameters.set("paramDelDayFrom", dtFmt.format(newDelDayFrom))
        submitParameters.set("paramdelDate", dtFmt.format(newDelDayFrom))
        ms.pageParameters.set("paramdelDate", dtFmt.format(newDelDayFrom))
      } else if (selFLEnty.get.delDayFrom != null)
        submitParameters.set("paramdelDate", dtFmt.format(selFLEnty.get.delDayFrom))
      else submitParameters.set("paramdelDate", "EMPTY")

      if (selFLEnty.get.delDayUntil != null && ms.isBacktoStockView) {
        val newDelDayUntil = artEntLi.groupBy(_.distDelDay).keySet.max
        ms.pageParameters.set("paramDelDayUntil", dtFmt.format(newDelDayUntil))
        submitParameters.set("paramDelDateUntil", dtFmt.format(newDelDayUntil))
        ms.pageParameters.set("paramDelDateUntil", dtFmt.format(newDelDayUntil))
      } else if (selFLEnty.get.delDayUntil != null)
        submitParameters.set("paramDelDateUntil", dtFmt.format(selFLEnty.get.delDayUntil))
      else submitParameters.set("paramDelDateUntil", "EMPTY")

      if (selFLEnty.get.ordType != null) {
        if(selFLEnty.get._disOrdTyp.equals(RootAppConstants.STOC_DIST_TYP_UI) && selFLEnty.get.orderView.equals(RootAppConstants.SELF_SERVICE_STOCK_ORDER_UI)) {
          submitParameters.set("paramOrdType", RootAppConstants.SSSO_TYP)
        } else {
          submitParameters.set("paramOrdType", selFLEnty.get.ordType)
          //UFM-663(re-open)
          ms.pageParameters.set("paramOrdType", selFLEnty.get.ordType)
        }
      } else {
        submitParameters.set("paramOrdType", "EMPTY")
      }
      // only distinct article order no's have return by this method
      artEntLi.distinct.foreach(artEle => {
        orders.append(artEle.ordNo).append(",")
      })

      /* deleting last character "," from the 	orders StringBuffer */
      if (orders != null && orders.length() > 0) { orders.deleteCharAt(orders.lastIndexOf(",")) }
      submitParameters.set("paramOrdNoInCondition", orders.toString())
      //UFM-663(re-open)
      ms.pageParameters.set("paramOrdNoInCondition", orders.toString())
      ms.pageParameters.set("paramOrdNoInCondition4Stock", "")
      ms.pageParameters.set("ordNoInCondition4StockSupEx", "")
      submitParameters.set("isDeliveryDateUpdate", ms.sdPnl.articlePnl._masterList.filter(artEnty => (artEnty.isDelDayChanged || artEnty.distOrdStatus == RootAppConstants.STATUS_DAT_UPD)).size >0)
      ms.pageParameters.set("paramMode", mode)

      log.info("Submit parameters for nagavation to supplier communication screen from OMSD " + submitParameters)
      ms.setResponsePage(classOf[SCScreen], submitParameters.mergeWith(ms.pageParameters))
    } //end of dbOrdList check.
  } //end of callSupplierComm

  def doBackToStockOrderView() = {
    try {
      ms.setResponsePage(classOf[OMScreen], ms.getOmSelStockFilter())
    } catch {
      case e: Exception => log.error("Back to stock order view is failed in [doBackToStockOrderView], reason:",e)
    }
  }

  /**
   * To print the existing orders.
   */
  def printArticleInfo(artEntyOption: Option[OMSDArticleEntity] = None) = {
    if (artEntyOption == None) {
      ms.sdPnl.articlePnl._masterList.foreach(art => {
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

}//end class