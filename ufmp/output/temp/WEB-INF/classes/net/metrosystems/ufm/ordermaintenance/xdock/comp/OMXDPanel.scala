package net.metrosystems.ufm.ordermaintenance.xdock.comp

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants.STATUS_ADD
import net.metrosystems.base.web.RootAppConstants.STATUS_EPR
import net.metrosystems.base.web.RootAppConstants.STATUS_NEW
import net.metrosystems.base.web.RootAppConstants.STATUS_PRE_DEL
import net.metrosystems.base.web.RootAppConstants.STATUS_UPD
import net.metrosystems.base.web.RootAppConstants.STATUS_DAT_UPD
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDStoreEntity
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDDCEntity
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior

/**
 * Order Maintenance base panel for type cross doing (BBXD and RUSH)
 */
class OMXDPanel(id: String, loggedInUserId: String, ms: OMScreen) extends Panel(id) {
  
  /* Variables which will be used in onConfigure */
  var showArtView = true  
  val liNew = List(STATUS_NEW)
  
  val selFLEnty = ms.getFilterEntity()
  
  /* creating the DIV Blocks, so one can address the article in one call and the store Block */
  val artWmc = MSWebMarkupContainer("artWmc") (MSCompSettings(() => showArtView, () => true))  
  artWmc.setOutputMarkupId(true)
  artWmc.setOutputMarkupPlaceholderTag(true)
  this.add(artWmc)

  val stWmc = MSWebMarkupContainer("stWmc") (MSCompSettings(() => !showArtView, () => true))
  stWmc.setOutputMarkupId(true)
  stWmc.setOutputMarkupPlaceholderTag(true)
  this.add(stWmc)
  
  /* Article table */
  val articlePnl = new OMXDArticlePanel("stDistArtPanel", loggedInUserId, ms)
  artWmc add articlePnl
  
  var liDCEntities = ListBuffer[OMXDDCEntity]()
  def getDCEntities: ListBuffer[OMXDDCEntity] = {
    if (!articlePnl._masterList.isEmpty) {
      val headEle = articlePnl._masterList.head
      liDCEntities.clear
      liDCEntities.appendAll(headEle.dcEntities.sortWith((a, b) => (a._dcno < b._dcno)))
    }
    liDCEntities
  }
  getDCEntities
/* UFM 117 introduced dc panle for only Rush new type*/
  val artDCPanel = new OMXDDCPanel("omxdDCPanel", liDCEntities, ms)
    //artDCPanel.setOutputMarkupId(true)
  if (liDCEntities.size>0){
   artDCPanel.setVisible(true)
 }else{
   artDCPanel.setVisible(false)
 }
    artWmc add artDCPanel
 

  /* Store table */
  val storePnl = new OMXDStorePanel("stDistStorePanel", Map[Int, List[OMXDStoreEntity]](), articlePnl, ms)
  stWmc add storePnl

  /**
   * To show the article view.
   */
   def showArticleView(target: AjaxRequestTarget) = {
    showArtView = true; ms.xdBtnPnl.showArticleView = true;
    target.add(artWmc); target.add(stWmc)
    target.add(ms.xdBtnPnl.artwmc); target.add(ms.xdBtnPnl.stwmc)
    // target.appendJavaScript("var txtfield=$('input.[tabIndex=" + (articlePnl.currArtOnPaginatorIndex) + "]');$(txtfield).select();")
    target.appendJavaScript("var txtfield=$('input.[tabIndex=" + (articlePnl.currArtOnPaginatorIndex) + "]');$('#pageList').find('.selected').removeClass('selected');$(txtfield).parent().parent().addClass('selected');")
  }
  /**
   * To show the store view.
   */
  def showStoreView(target: AjaxRequestTarget) = {
    showArtView = false; ms.xdBtnPnl.showArticleView = false; 
    target.add(artWmc); target.add(stWmc)
    target.add(ms.xdBtnPnl.artwmc); target.add(ms.xdBtnPnl.stwmc)
  }
  
  /* To know whether New Status Exists or not*/
  lazy val isNewStatusExists = () => { articlePnl._masterList.filter(omsdArtEnty => liNew.contains(omsdArtEnty.distOrdStatus)).headOption != None }
  
  lazy val isNewStatusExistsForRush = () => { articlePnl._masterList.filter(omsdArtEnty =>omsdArtEnty.ordQty > 0).headOption != None }
  
  /* To know whether EPR Status Exists or not (distUpdStatus = ADD and distOrdStatus = EPR will not consider as EPR status )*/
  lazy val isEPRStatusExists = () => { articlePnl._masterList.flatMap(_.dcEntities).filter( ele => (!ele.getUpdStatus.equals(STATUS_ADD) && ele.distOrdStatus.equals(STATUS_EPR))).headOption != None }
 
  lazy val isADDEPRStatusExists = () => { articlePnl._masterList.filter( ele => (ele.distUpdStatus.equals(STATUS_ADD) && ele.distOrdStatus.equals(STATUS_EPR))).headOption != None }
  
  lazy val canEnableExpModeSave = () => { articlePnl._masterList.filter( ele => (ele.distUpdStatus.equals(STATUS_ADD) || ele.distUpdStatus.equals(STATUS_UPD) || ele.distUpdStatus.equals(STATUS_PRE_DEL))).headOption != None }
 
  lazy val canEnableNewModeSave = () => { articlePnl._masterList.filter( ele => (ele.changeType != StateChangeType.NONE )).headOption != None }
  
  /* To know whether DAT_UPD Status Exists or not (ordStatus = DAT_UPD )*/
  lazy val isDATUPDStatusExists = () => { articlePnl._masterList.flatMap(_.dcEntities).filter( ele => ele.ordStatus.equals(STATUS_DAT_UPD)).headOption != None }
 
  
  /* To know whether all the records are with EPR status or not */
  lazy val isAllRecsWithEPRStaus = () => { (articlePnl._masterList.flatMap(_.dcEntities).filter( ele => (!ele.getUpdStatus.equals(STATUS_ADD) && ele.distOrdStatus.equals(STATUS_EPR))).size == articlePnl._masterList.flatMap(_.dcEntities).size)}



  def isAllRecWithEXPStatus={
    (articlePnl._masterList.filter( ele => (ele.distOrdStatus.equals("EXP") && ele.ordStatus.equals("EXP")  && DateUtil.isPastDate(ele.distDelDay))).size == articlePnl._masterList.size)
  }




}//end of class.