package net.metrosystems.ufm.stockassignment

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings

class StockAssignHistoryButtonPanel(id: String, mainPage: StockAssignmentScreen) extends StockAssignButtonAction(id) {
  /* Button form */
  val btnPanelForm = new Form("StockAssButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  /* To set the visibility of the buttons, 
	 * currently we are using one variable for all buttons, 
	 * if required individual variables can be maintained */

  var isDataExists = (mainPage.masterArtDcStList != null && mainPage.masterArtDcStList.size > 0)
  var isArtDCBlockVisible = true

  var enableExport = false
  var enableCalculate = false
  var enableArtDcSaveStatus = false
  var enableStoreSaveStatus = false
  var enableStockOrdReq = false

  /* Container to hold the button components for Article and Dc block */
  val artWMC = new WebMarkupContainer("artwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDataExists && isArtDCBlockVisible)
    }
  } //end of artWMC def 

  artWMC.setOutputMarkupId(true)
  artWMC.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(artWMC)

  /* Adding buttons to the button Panel */
    val artDcSaveDisableOnClick = (target: AjaxRequestTarget) => {}
    val artDcSaveDisable = MSAjaxLink("ArtDcSaveDisable", artDcSaveDisableOnClick, (target: AjaxRequestTarget) => {}, artWMC,toolTip = "Save")(MSCompSettings(() => !enableArtDcSaveStatus, () => false))
  artDcSaveDisable.setOutputMarkupId(true)
	artDcSaveDisable.setOutputMarkupId(true)

  /* Adding buttons to the button Panel */
	var artDcSaveOnClick = (target: AjaxRequestTarget) => {}
	var artDcSave = MSAjaxLink("ArtDcSave", artDcSaveOnClick,(target: AjaxRequestTarget) => {}, artWMC,toolTip = "Save")(MSCompSettings(() => enableArtDcSaveStatus, () => false))
  artDcSave.setOutputMarkupId(true)

	val artDcAddOnClick = (target: AjaxRequestTarget) => {}
	val artDcAdd = MSAjaxLink("ArtDcAdd", artDcAddOnClick, (target: AjaxRequestTarget) => {}, artWMC,toolTip = "Add")(MSCompSettings(() => false, () => false))
  artDcAdd.setOutputMarkupId(true)

	val artDcExportOnClick = (target: AjaxRequestTarget) => {}
	val artDcExport = MSAjaxLink("ArtDcExport", artDcExportOnClick, (target: AjaxRequestTarget) => {}, artWMC,toolTip = "Export")(MSCompSettings(() => enableExport, () => false))
  artDcExport.setOutputMarkupId(true)

	val artDcExportDisableOnClick = (target: AjaxRequestTarget) => {}
	val artDcExportDisable = MSAjaxLink("ArtDcExportDisable", artDcExportDisableOnClick, (target: AjaxRequestTarget) => {}, artWMC,toolTip = "Export")(MSCompSettings(() => !enableExport, () => false))
  artDcExportDisable.setOutputMarkupId(true)

	val artDcRefreshOnClick = (target: AjaxRequestTarget) => mainPage.doArtDCRefresh(target)
	val artDcRefresh = MSAjaxLink("ArtDcRefresh", artDcRefreshOnClick, (target: AjaxRequestTarget) => {}, artWMC,toolTip = "Refresh")
  artDcRefresh.setOutputMarkupId(true)

  var artDcShowStocOrd = MSAjaxLink("ShowStockOrd",
    (target: AjaxRequestTarget) => {}, (target: AjaxRequestTarget) => {}, artWMC,toolTip = "SSO")(MSCompSettings(() => enableStockOrdReq, () => false))

  var artDcShowStocOrdDisable = MSAjaxLink("ShowStockOrdDisable",
    (target: AjaxRequestTarget) => {
      //mainPage.doExport(target)
    }, (target: AjaxRequestTarget) => {}, artWMC,toolTip = "SSO")(MSCompSettings(() => !enableStockOrdReq, () => false))

  /* Container to hold the button components for Store block */
  val storeWMC = new WebMarkupContainer("storewmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDataExists && !isArtDCBlockVisible)
    }
  } //end of artWMC def 

  storeWMC.setOutputMarkupId(true)
  storeWMC.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(storeWMC)

  
  /* Adding buttons to the button Panel */
  	val storeSaveDisableOnClick = (target: AjaxRequestTarget) => {}
  	val storeSaveDisable = MSAjaxLink("StoreSaveDisable", storeSaveDisableOnClick, (target: AjaxRequestTarget) => {}, storeWMC,toolTip = "Save")(MSCompSettings(() => !enableStoreSaveStatus, () => false))
  storeSaveDisable.setOutputMarkupId(true)

  /* Adding buttons to the button Panel */
	val storeSaveOnClick = (target: AjaxRequestTarget) => {}
	val storeSave = MSAjaxLink("StoreSave", storeSaveOnClick, (target: AjaxRequestTarget) => {}, storeWMC,toolTip = "Save")(MSCompSettings(() => enableStoreSaveStatus, () => false))
  storeSave.setOutputMarkupId(true)
  
	val storeCalcOnClick = (target: AjaxRequestTarget) => {}
	val storeCalc = MSAjaxLink("StoreCalc", storeCalcOnClick, (target: AjaxRequestTarget) => {}, storeWMC,toolTip = "Calculate")(MSCompSettings(() => enableCalculate, () => false))
  storeCalc.setOutputMarkupId(true)

	val storeCalcDisableOnClick = (target: AjaxRequestTarget) => {mainPage.doCalculate(target, true)}
	val storeCalcDisable = MSAjaxLink("StoreCalcDisable", storeCalcDisableOnClick, (target: AjaxRequestTarget) => {}, storeWMC,toolTip = "Calculate")(MSCompSettings(() => !enableCalculate, () => false))
  storeCalcDisable.setOutputMarkupId(true)

	val storeBackToArtOnClick = (target: AjaxRequestTarget) => {mainPage.doBackToArt(target)}
	val storeBackToArt = MSAjaxLink("StoreBackToArt", storeBackToArtOnClick, (target: AjaxRequestTarget) => {}, storeWMC,toolTip = "Back")
  storeBackToArt.setOutputMarkupId(true)

	val storeRefreshOnClick = (target: AjaxRequestTarget) => {}
	val storeRefresh = MSAjaxLink("StoreRefresh", storeRefreshOnClick, (target: AjaxRequestTarget) => {}, storeWMC,toolTip = "Refresh")
  storeRefresh.setOutputMarkupId(true)

  /* To enable/disable the save button */
  override def setBtnVisibility(isArtDCView: Boolean, target: AjaxRequestTarget) = {
    this.isArtDCBlockVisible = isArtDCView
    target.add(artWMC)
    target.add(storeWMC)
  } //end of setSaveEnabled
}//end of StockAssignButtonPanel