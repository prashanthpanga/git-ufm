package net.metrosystems.ufm.stockordercorr

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.panel.MSButtonPanel

/**
 * Class to maintain the button panel actions related to stock order.
 * Stock Order button panel class extends this class. 
 */
class StockOrderCorrButtonAction(id: String) extends MSButtonPanel(id) {
	/* To enable/disable save button */
	def setSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {}
	
  
  /* To enable/disable the order button */
	def setOrdCorrBtnStatus(isOrderReq: Boolean, target: AjaxRequestTarget) = {}
  
  /* To enable/disable the refresh button */
	def setRefreshBtnStatus(isRefreshReq: Boolean, target: AjaxRequestTarget) = {}
  
	
 /* To set the visibility status of button panel based on  ArtView  */
   def setBtnVisibility(isArtView: Boolean, target: AjaxRequestTarget) = {}
  
  /* To get the save button markupid */
  def getSaveMarkupId:Any = null   
}//end of StockOrderCorrButtonAction