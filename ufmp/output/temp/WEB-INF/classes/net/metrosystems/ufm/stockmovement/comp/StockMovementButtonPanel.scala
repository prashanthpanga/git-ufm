package net.metrosystems.ufm.stockmovement.comp

import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.ufm.stockmovement.StockMovementScreen
import net.metrosystems.base.web.component.panel.MSButtonPanel
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.util.MSCompSettings

class StockMovementButtonPanel(id: String, ms: StockMovementScreen) extends MSButtonPanel(id)  {
  

  /** Button form */
  val btnPanelForm = new Form("stOrdButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

 var isDataExists = (ms.lbStockArtList != null && ms.lbStockArtList.size > 0)
  
   /** Container to hold the button components for StOrdTransfer */
  val artWmc = new WebMarkupContainer("btnArtWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(ms.isArtBlockVisible)
    }
  } //end of btnwmc  
  artWmc.setOutputMarkupId(true)
  artWmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(artWmc)
  
  val storeWmc = new WebMarkupContainer("storeWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(ms.isStoreBlockVisible)
    }
  } //end of btnwmc  
  storeWmc.setOutputMarkupId(true)
  storeWmc.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(storeWmc)
 

  val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Store Movement refresh button triggered")
    ms.removeMsg(target)
    ms.doRefresh(target)
  }
  
  val doArtFilterFunc = (target: AjaxRequestTarget) => {
    log.debug("Store Movement refresh button triggered")
    ms.removeMsg(target)
    ms.doArtPanelFilter(target)
  }
  val doStoreFilterFunc = (target: AjaxRequestTarget) => {
    log.debug("Store Movement refresh button triggered")
    ms.removeMsg(target)
    ms.doStorePanelFilter(target)
  }
  
  val doBackToArtFunc = (target: AjaxRequestTarget) => {
    log.debug("Store Movement Store Back button triggered")
    ms.removeMsg(target)
    ms.showArtDCView(target)
  }



  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /** Adding buttons to the button Panel */
  var refresh = MSAjaxLink("refresh", doRefreshFunc, doErrorFunc, artWmc, toolTip = "Refresh")(MSCompSettings(() => true, () => true))
  val showAllArtRec = MSAjaxLink("showAllArtRec", doArtFilterFunc, doErrorFunc, artWmc, toolTip = "Show All")(MSCompSettings(() => ms.isArtRecentFilterApplied, () => ms.isArtRecentFilterApplied))
  val showFiltedArtList = MSAjaxLink("showFiltedArtList", doArtFilterFunc, doErrorFunc, artWmc, toolTip = "Show Recent Updates")(MSCompSettings(() => !ms.isArtRecentFilterApplied, () => !ms.isArtRecentFilterApplied))
  
  val showAllStoreRec = MSAjaxLink("showAllStoreRec", doStoreFilterFunc, doErrorFunc, storeWmc, toolTip = "Show All")(MSCompSettings(() => ms.isStoreRecentFilterApplied, () => ms.isStoreRecentFilterApplied))
  val showFiltedStoreList = MSAjaxLink("showFiltedStoreList", doStoreFilterFunc, doErrorFunc, storeWmc, toolTip = "Show Recent Updates")(MSCompSettings(() => !ms.isStoreRecentFilterApplied, () => !ms.isStoreRecentFilterApplied))
  
  /** Adding buttons to the button Panel */
  var backToArt = MSAjaxLink("storeBackToArt", doBackToArtFunc, doErrorFunc, storeWmc, toolTip = "Back")(MSCompSettings(() => true, () => true))

  /** Set markup ids to the components */
  refresh.setOutputMarkupId(true)
  


}