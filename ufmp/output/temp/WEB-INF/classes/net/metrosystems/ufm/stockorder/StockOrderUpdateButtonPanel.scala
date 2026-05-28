package net.metrosystems.ufm.stockorder

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.util.UFMLogger
import StockOrderUpdateButtonPanel.log

object StockOrderUpdateButtonPanel {
  val log = UFMLogger.namedLog(classOf[StockOrderUpdateButtonPanel].getCanonicalName()) 
}

class StockOrderUpdateButtonPanel(id: String, mainPage : StockOrderScreen) extends StockOrderUpdateButtonAction(id) {
	/* Button form */
	val btnPanelForm = new Form("StkOrdUpdateButtonForm")
	this.add (btnPanelForm)
	this.setOutputMarkupId(true)
	btnPanelForm.setOutputMarkupId(true)
	
	/* To set the visibility of the buttons, 
	 * currently we are using one variable for all buttons, 
	 * if required individual variables can be maintained */
	
//	var isDataExists  = (mainPage.masterArtDcStList != null && mainPage.masterArtDcStList.size > 0)
	var isArtBlockVisible = true

	var enablePriceUpdBtn = true
	var enableQtyUpdBtn = true
	var enableStkCorrBtn = true
	var enableClsOrdBtn = true
	var enableSaveBtn = true
	
	/* Container to hold the button components for stock order */
	val stkOrdUpdWMC = new WebMarkupContainer("StkOrdUpdWMC") {
		override protected def onConfigure() = {	   
    	//setVisibilityAllowed(isDataExists && isArtDCBlockVisible)	
		  setVisibilityAllowed(true) //@ToDo - set visibility based on requirement
	  }
	}//end of stkOrdUpdWMC  
	
	stkOrdUpdWMC.setOutputMarkupId(true)
	stkOrdUpdWMC.setOutputMarkupPlaceholderTag(true)
	btnPanelForm.add(stkOrdUpdWMC)
  
	/* Adding Stock Order Update Disable button to the button Panel */			
	var stkOrdPriceUpdDisable = MSAjaxLink("StkOrdPriceUpdDisable", (target: AjaxRequestTarget) => {},
	    (target: AjaxRequestTarget) => {}, stkOrdUpdWMC, toolTip = "Price Update")(MSCompSettings(() => !enablePriceUpdBtn, () => false))
	stkOrdPriceUpdDisable.setOutputMarkupId(true)
	stkOrdUpdWMC.add(stkOrdPriceUpdDisable)
	
    /* Adding Stock Order Price Update button to the button Panel */			
	var stkOrdPriceUpd = MSAjaxLink("StkOrdPriceUpd", 
	    (target: AjaxRequestTarget) => {
	      //mainPage.doPriceUpdate(target)
	    	log.debug("Price Update  button Clicked........")  
	    },(target: AjaxRequestTarget) => {}, stkOrdUpdWMC, toolTip = "Price Update")(MSCompSettings(() => enablePriceUpdBtn, () => true))
	stkOrdPriceUpd.setOutputMarkupId(true)
	stkOrdUpdWMC.add(stkOrdPriceUpd)
	
	/* Adding Stock Order Quantity Update Disable button to the button Panel */
	var stkOrdQtyUpdDisable =  MSAjaxLink("StkOrdQtyUpdDisable", 
	    (target: AjaxRequestTarget) => {
	    },(target: AjaxRequestTarget) => {}, stkOrdUpdWMC, toolTip = "Qty Update")(MSCompSettings(() => !enableQtyUpdBtn, () => false))
	stkOrdQtyUpdDisable.setOutputMarkupId(true)
	stkOrdUpdWMC.add(stkOrdQtyUpdDisable)
	
    /* Adding Stock Order Quantity Update button to the button Panel */		
	var stkOrdQtyUpd =  MSAjaxLink("StkOrdQtyUpd", 
	    (target: AjaxRequestTarget) => {
	    	 //mainPage.doQuantityUpdate(target)
	    	log.debug("Quantity Update button Clicked........") 
	    },(target: AjaxRequestTarget) => {}, stkOrdUpdWMC, toolTip = "Qty Update")(MSCompSettings(() => enableQtyUpdBtn, () => true))
	stkOrdQtyUpd.setOutputMarkupId(true)
	stkOrdUpdWMC.add(stkOrdQtyUpd)
	
	/* Adding Stock Order Stock Correction Disable button to the button Panel */	
	var stkOrdStkCorrDisable =  MSAjaxLink("StkOrdStkCorrDisable", 
	    (target: AjaxRequestTarget) => {
	    },(target: AjaxRequestTarget) => {}, stkOrdUpdWMC, toolTip = "Stock Correction")(MSCompSettings(() => !enableStkCorrBtn, () => false))
	stkOrdStkCorrDisable.setOutputMarkupId(true)
	stkOrdUpdWMC.add(stkOrdStkCorrDisable)
	
	/* Adding Stock Order Stock Correction button to the button Panel */	
	var stkOrdStkCorr =  MSAjaxLink("StkOrdStkCorr", 
	    (target: AjaxRequestTarget) => {
	    	//mainPage.doStockCorrection(target)
	    	log.debug("Stock Correction button Clicked........") 	      
	    },(target: AjaxRequestTarget) => {}, stkOrdUpdWMC, toolTip = "Stock Correction")(MSCompSettings(() => enableStkCorrBtn, () => true))
	stkOrdStkCorr.setOutputMarkupId(true)
	stkOrdUpdWMC.add(stkOrdStkCorr)	
	
	/* Adding Stock Order Close Order Disable button to the button Panel */
	var stkOrdCloseDisable = MSAjaxLink("StkOrdCloseDisable", 
	    (target: AjaxRequestTarget) => {},(target: AjaxRequestTarget) => {}, stkOrdUpdWMC, toolTip = "Close Order")(MSCompSettings(() => !enableClsOrdBtn, () => true))
	stkOrdCloseDisable.setOutputMarkupId(true)
	stkOrdUpdWMC.add(stkOrdCloseDisable)
	
	/* Adding Stock Order Close Order button to the button Panel */
	var stkOrdClose = MSAjaxLink("StkOrdClose", 
	    (target: AjaxRequestTarget) => {
	       	//mainPage.doStkOrdClose(target)
	    	log.debug("Stock Order Close button Clicked........") 	      
	    },(target: AjaxRequestTarget) => {}, stkOrdUpdWMC, toolTip = "Close Order")(MSCompSettings(() => enableClsOrdBtn, () => true))
	stkOrdClose.setOutputMarkupId(true)
	stkOrdUpdWMC.add(stkOrdClose)	
	
	/* Adding Stock Order Save Disable button to the button Panel */
	var stkOrdSaveDisable = MSAjaxLink("StkOrdSaveDisable", 
	    (target: AjaxRequestTarget) => {},(target: AjaxRequestTarget) => {}, stkOrdUpdWMC, toolTip = "Save")(MSCompSettings(() => !enableSaveBtn, () => false))
	stkOrdSaveDisable.setOutputMarkupId(true)
	stkOrdUpdWMC.add(stkOrdSaveDisable)	

	/* Adding Stock Order Save button to the button Panel */
	var stkOrdSave = MSAjaxLink("StkOrdSave", 
	    (target: AjaxRequestTarget) => {
	      //mainPage.doSave(target)
	      log.debug("Stock Order Save button Clicked........") 
	    },(target: AjaxRequestTarget) => {}, stkOrdUpdWMC, toolTip = "Save")(MSCompSettings(() => enableSaveBtn, () => true))
	stkOrdSave.setOutputMarkupId(true)
	stkOrdUpdWMC.add(stkOrdSave)		

    /* To enable/disable the Price Update button */
    override def setPriceUpdateBtnStatus(isPriceUpdateReq: Boolean, target: AjaxRequestTarget) = {
		this.enablePriceUpdBtn = isPriceUpdateReq 
  	    target.add(stkOrdUpdWMC)
    }//end of setPriceUpdateBtnStatus	
	
	/* To enable/disable the quantity update button */
	override def setQtyUpdateBtnStatus(isQtyUpdateReq: Boolean, target: AjaxRequestTarget) = {
	  	this.enableQtyUpdBtn = isQtyUpdateReq 
  	    target.add(stkOrdUpdWMC)
	}//end of setQtyUpdateBtnStatus
  	
    /* To enable/disable the stock correction button */
	override def setStockCorrBtnStatus(isStockCorrReq: Boolean, target: AjaxRequestTarget) = {
	  	this.enableStkCorrBtn = isStockCorrReq 
  	    target.add(stkOrdUpdWMC)	  
	}//end of setStockCorrBtnStatus
  	
    /* To enable/disable the close order button */
	override def setCloseOrderBtnStatus(isClsOrderReq: Boolean, target: AjaxRequestTarget) = {
	  	this.enableClsOrdBtn = isClsOrderReq 
  	    target.add(stkOrdUpdWMC)	  
	}//end of setCloseOrderBtnStatus
	
    /* To enable/disable the save button */
	override def setSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {
	   	this.enableSaveBtn = isSaveReq 
  	    target.add(stkOrdUpdWMC)	  
	}//end of setSaveBtnStatus
	
	/* To set the button visibility */
	override def setBtnVisibility(isStockUpdateView: Boolean, target: AjaxRequestTarget) = {
		this.isArtBlockVisible = isStockUpdateView  			
		target.add(stkOrdUpdWMC)
	}//end of setBtnVisibility

}//end of StockOrderUpdateButtonPanel