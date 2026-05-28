package net.metrosystems.ufm.storequantities

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel

/**
 * Class to maintain the button panel actions related to stock order.
 * Stock Order button panel class extends this class. 
 */
abstract class StoreQtyButtonAction(id: String) extends MSSaveCancelButtonPanel(id) {
	/* To enable/disable save button */
	def setSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {}
	
	/* To enable/disable the order button */
	def setRelease1BtnStatus(isRelease1Req: Boolean, target: AjaxRequestTarget) = {}
  
	/* To enable/disable the order button */
	def setRelease2BtnStatus(isRelease2Req: Boolean, target: AjaxRequestTarget) = {}
	
	/* To enable/disable the refresh button */
	def setRefreshBtnStatus(isRefreshReq: Boolean, target: AjaxRequestTarget) = {}
  
	
	/* To set the visibility status of button panel based on  ArtView  */
   def setBtnVisibility(isArtView: Boolean, target: AjaxRequestTarget) = {}
  
	/* To get the save button markupid */
	def getSaveMarkupId:Any = null
	
	/*  set save btn click status to true/false to avoid multiple click event action  */
	def setSaveBtnClickStatus(isSaveClickReq: Boolean) = {}
	
    	
	
}//end of StockOrderCorrButtonAction