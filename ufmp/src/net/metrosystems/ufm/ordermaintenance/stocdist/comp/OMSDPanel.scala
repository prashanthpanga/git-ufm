package net.metrosystems.ufm.ordermaintenance.stocdist.comp

import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDStoreEntity
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.RootAppConstants.{STATUS_NEW, STATUS_ADD, STATUS_EPR, STATUS_PRE_DEL, STATUS_UPD,STATUS_DAT_UPD,ONLY_ART,ART_ORD}
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDArticleEntity

/**
 * Order Maintenance base panel which holds the order information.
 */
class OMSDPanel(id: String, loggedInUserId: String, ms: OMScreen) extends Panel(id) {
  
  /* Variables which will be used in onConfigure */
  var showArtView = true  
  val liNew = List(STATUS_NEW)
  def showArtOrdView = 
    (ms.yellowPanel.modalpanel.filterEnty.artSelect == ONLY_ART || ms.yellowPanel.modalpanel.filterEnty.artSelect== ART_ORD )
   
  
   val ordWmc = MSWebMarkupContainer("orderWmc") (MSCompSettings(() => !showArtOrdView, () => true))    
  ordWmc.setOutputMarkupId(true)
  ordWmc.setOutputMarkupPlaceholderTag(true)
  this.add(ordWmc)
  /* creating the DIV Blocks, so one can address the article in one call and the store Block */
  val artWmc = MSWebMarkupContainer("artWmc") (MSCompSettings(() => showArtView, () => true))    
  artWmc.setOutputMarkupId(true)
  artWmc.setOutputMarkupPlaceholderTag(true)
  ordWmc.add(artWmc)

  val stWmc = MSWebMarkupContainer("stWmc") (MSCompSettings(() => !showArtView, () => true))   
  stWmc.setOutputMarkupId(true)
  stWmc.setOutputMarkupPlaceholderTag(true)
  ordWmc.add(stWmc)
  
  val artOrdWmc = MSWebMarkupContainer("artOrderWmc") (MSCompSettings(() => showArtOrdView, () => true))    
  artOrdWmc.setOutputMarkupId(true)
  artOrdWmc.setOutputMarkupPlaceholderTag(true)
  this.add(artOrdWmc)
  /* creating the DIV Blocks, so one can address the article in one call and the store Block */
  val artOrdArtWmc = MSWebMarkupContainer("artOrdWmc") (MSCompSettings(() => showArtView, () => true))    
  artOrdArtWmc.setOutputMarkupId(true)
  artOrdArtWmc.setOutputMarkupPlaceholderTag(true)
  artOrdWmc.add(artOrdArtWmc)

  val artOrdstWmc = MSWebMarkupContainer("artOrdstWmc") (MSCompSettings(() => !showArtView, () => true))   
  artOrdstWmc.setOutputMarkupId(true)
  artOrdstWmc.setOutputMarkupPlaceholderTag(true)
  artOrdWmc.add(artOrdstWmc)
  
  /* Article table */
  val articlePnl = new OMSDArticlePanel("stDistArtPanel", loggedInUserId, ms)
  val articleOrdPnl = new OMSDArticleOrderPanel("stDistArtOrdPanel", loggedInUserId, ms)
  artWmc add articlePnl
  artOrdArtWmc add articleOrdPnl

  /* Store table */
  val storePnl = new OMSDStorePanel("stDistStorePanel", Map[Int, List[OMSDStoreEntity]](), articlePnl, ms)
  val storeArtOrdPnl = new OMSDArtOrdStorePanel("stDistArtOrdStorePanel", Map[Int, List[OMSDStoreEntity]](), articleOrdPnl, ms)
  stWmc add storePnl 
  artOrdstWmc add storeArtOrdPnl
  
  def showArticleView(target: AjaxRequestTarget) = {
    showArtView = true; ms.sdBtnPnl.showArticleView = true; 
    target.add(artOrdWmc);target.add(ordWmc)
   // target.add(artOrdArtWmc); target.add(artOrdstWmc);target.add(artWmc); target.add(stWmc)
    target.add(ms.sdBtnPnl.artwmc); target.add(ms.sdBtnPnl.stwmc)
    if(showArtOrdView){target.appendJavaScript("$('#pageList > tbody').find('tr[tabindex=" + articleOrdPnl.currArtOnPaginatorIndex + "]').click();")}
    else {target.appendJavaScript("var txtfield=$('input.[tabIndex=" + (articlePnl.currArtOnPaginatorIndex) + "]');$(txtfield).select();")}
  }
  
  def showStoreView(target: AjaxRequestTarget) = {
    showArtView = false; ms.sdBtnPnl.showArticleView = false; 
    if(showArtOrdView){target.add(artOrdArtWmc); target.add(artOrdstWmc) }else {target.add(artWmc); target.add(stWmc)}
    target.add(ms.sdBtnPnl.artwmc); target.add(ms.sdBtnPnl.stwmc)
  }
  
  /* To know whether NewStatus Exists or not*/
  lazy val isNewStatusExists = () => { if(showArtOrdView) articleOrdPnl._masterList.flatMap(_.orderList).filter( ele => liNew.contains(ele.distOrdStatus)).headOption != None else articlePnl._masterList.filter(omsdArtEnty => liNew.contains(omsdArtEnty.distOrdStatus)).headOption != None }
  
  lazy val isEPRStatusExists = () => { articlePnl._masterList.filter( ele => (!ele.distUpdStatus.equals(STATUS_ADD) && ele.distOrdStatus.equals(STATUS_EPR))).size>0 }
  
  lazy val canEnableExpModeSave = () => { articlePnl._masterList.filter( ele => (ele.distUpdStatus.equals(STATUS_ADD) || ele.isNewlyAddedArticle  || ele.distUpdStatus.equals(STATUS_UPD) || ele.distUpdStatus.equals(STATUS_PRE_DEL) || ele.distUpdStatus.equals(STATUS_DAT_UPD))).headOption != None }
 
  lazy val canEnableNewModeSave = () => { if(showArtOrdView) articleOrdPnl._masterList.flatMap(_.orderList).filter( ele => (ele.getChangeType() != StateChangeType.NONE )).headOption != None else articlePnl._masterList.filter( ele => (ele.changeType != StateChangeType.NONE )).headOption != None }
  
  /* To know whether all the records are with EPR status or not */
  lazy val isAllRecsWithEPRStaus = () => { (articlePnl._masterList.filter( ele => (!ele.distUpdStatus.equals(STATUS_ADD) && ele.distOrdStatus.equals(STATUS_EPR))).size == articlePnl._masterList.size)} 
  
  var tempArticleEntity:OMSDArticleEntity = null

}//end of class.