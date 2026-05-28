package net.metrosystems.ufm.stockorder

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.panel.MSButtonPanel

/**
 * Class to maintain the button panel actions related to stock order update mode.
 * Stock Order update button panel class extends this class. 
 */
class StockOrderUpdateButtonAction(id: String) extends MSButtonPanel(id) {
	/* To enable/disable price update button */
	def setPriceUpdateBtnStatus(isPriceUpdateReq: Boolean, target: AjaxRequestTarget) = {}
	
	/* To enable/disable the quantity update button */
	def setQtyUpdateBtnStatus(isQtyUpdateReq: Boolean, target: AjaxRequestTarget) = {}
  
	/* To enable/disable the stock correction button */
	def setStockCorrBtnStatus(isStockCorrReq: Boolean, target: AjaxRequestTarget) = {}
  
	/* To enable/disable the close order button */
	def setCloseOrderBtnStatus(isClsOrderReq: Boolean, target: AjaxRequestTarget) = {}
  
	/* To enable/disable the save button */
	def setSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {}
	
	/* To set the visibility status of button panel based on  stock order update view  */
    def setBtnVisibility(isStockUpdateView: Boolean, target: AjaxRequestTarget) = {}
  
}//end of StockOrderUpdateButtonAction

