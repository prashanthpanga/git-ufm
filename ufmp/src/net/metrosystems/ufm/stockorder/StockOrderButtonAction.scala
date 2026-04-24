package net.metrosystems.ufm.stockorder

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.panel.MSButtonPanel
import net.metrosystems.base.web.component.panel.MSSaveCancelButtonPanel

/**
 * Class to maintain the button panel actions related to stock order.
 * Stock Order button panel class extends this class. 
 */
abstract class StockOrderButtonAction(id: String) extends MSSaveCancelButtonPanel(id) {
	/* To enable/disable save button */
	def setSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {}
	
	/* To enable/disable the notify button */
	def setNotifyBtnStatus(isNotifyReq: Boolean, target: AjaxRequestTarget) = {}
  
  /* To enable/disable the order button */
	def setOrderBtnStatus(isOrderReq: Boolean, target: AjaxRequestTarget) = {}
  
  /* To enable/disable the refresh button */
	def setRefreshBtnStatus(isRefreshReq: Boolean, target: AjaxRequestTarget) = {}
  
  /* To enable/disable the store report button */
	def setReportBtnStatus(isReportReq: Boolean, target: AjaxRequestTarget) = {}
	
 /* To set the visibility status of button panel based on  ArtView  */
   def setBtnVisibility(isArtView: Boolean, target: AjaxRequestTarget) = {}
  
  /* To get the save button markupid */
  def getSaveMarkupId:Any = null   
}//end of StockOrderButtonAction