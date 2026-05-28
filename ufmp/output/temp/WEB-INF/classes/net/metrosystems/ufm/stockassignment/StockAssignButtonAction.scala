package net.metrosystems.ufm.stockassignment

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel
import net.metrosystems.base.web.component.link.MSAjaxLink

/**
 * Class to maintain the button panel actions related to stock assignment including history.
 * each button panel class in stock assignment has to be extended this class. 
 */
abstract class StockAssignButtonAction(id: String) extends MSButtonPanel(id) {
	/* To enable/disable the art dc save button */
	def setArtDcSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {}
	
	/* To enable/disable the store save button */
  def setStoreSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {}
  
  /* To enable/disable the calc button */
  def setCalcBtnStatus(isCalcReq: Boolean, target: AjaxRequestTarget) = {}
  
  /* To enable/disable the save button */
  def setExportBtnStatus(isExportReq: Boolean, target: AjaxRequestTarget) = {}
  
  /* To set the visibility status of button panel, either ArtDcView/Store View */
  def setBtnVisibility(isArtDCView: Boolean, target: AjaxRequestTarget) = {}
  
  /* To enable/disable the add article button */
  def setAddArticleBtnStatus(isAddArtReq: Boolean, target: AjaxRequestTarget) = {}
  
  def setHistoryBtnStatus(isHistory: Boolean, target: AjaxRequestTarget) = {}
  
  def setStocOrdReqBtnStatus(isStocOrdReq: Boolean, target: AjaxRequestTarget) = {}
  
  /* To know whether the store is modified or not */
  def isStoreModified: Boolean = false
  
  def isStoreCalcDone: Boolean = true
  
  /* To get he store panel save button markupid */
  def getStoreSaveMarkupId:Any = null
  
  /* To get he store panel calculation button markupid */
  def getStoreCalcMarkupId:Any = null
  
  /*To enable/disable the recalc button*/
  def setArtDcRecalc(isRecal: Boolean, target: AjaxRequestTarget){}
  def setArtDcKeyDist(isRecal: Boolean, target: AjaxRequestTarget){}
  
  /*To enable/disable the art exchange for all button*/
  def setArtExchangeForAll(isArtExchange: Boolean, target: AjaxRequestTarget){}
  
  def setStoreRefreshBtnStatus(isArtEx: Boolean, target: AjaxRequestTarget) = {}
}