package net.metrosystems.ufm.stockorder.comp

import scala.annotation.serializable

import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.CheckBox
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.RepeatingView
import org.apache.wicket.model.IModel

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.ufm.stockorder.entity.{StkOrdDCEntity, StkOrdDelDayEntity}

class StockOrderDCPanel (id: String, vmDC: IModel[StkOrdDCEntity], orderStartIndex: Int, dcOrderDayIndex: Int, mainPage: StockOrderScreen) extends Panel(id) {
  
	//Repeating View for StockOrderDelDayPanel
    val wmc = new WebMarkupContainer("wmcDelday")
	wmc.setOutputMarkupId(true) 
    add(wmc)  
  
    var dcDelDayRV = new RepeatingView("StkOrdDelDayRv")
    dcDelDayRV.setOutputMarkupId(true)
    wmc.add(dcDelDayRV)
    
    val lbDelDay = vmDC.getObject().delDayEntities.map(ele=>{ele.dcSupNo_=(vmDC.getObject().dcSuppNr) 
      ele})
    var vmDelDayEntity: IModel[StkOrdDelDayEntity] = null
    
    /*Adding DC information per panel*/
    add(new MSLabel("dcSuppNr",VarModel(vmDC.getObject().dcSuppNr.toString())))
    add(new CheckBox("factor", VarModel(vmDC.getObject().factor)))
    add(new MSLabel("moq",VarModel(vmDC.getObject().moq.toString())))
    add(new MSLabel("availStock",VarModel(vmDC.getObject().remQty)))
    
    add(new MSLabel("onOrder1",VarModel(vmDC.getObject().onOrdQty1)))
    add(new MSLabel("onOrder2",VarModel("-")))
    add(new MSLabel("onOrder3",VarModel(vmDC.getObject().onOrdQty3)))
    
    
	  /**
	   * To add the new Delivery Day on click of + button
	   */
	   /* var btnAddDelDay= new MSAjaxLink("addDelDay") {
	  	private val serialVersionUID: Long  = 1L	  
	  		def onClick(target: AjaxRequestTarget) = {		  	
			  	/* To populate a new Delivery Day panel*/
					try {	
						
					 println (" Plus Button Click")	
											
					} catch { case e: Throwable => log.error("",e) }				
			  }//end of onClick
	  	
	  		def onError(target: AjaxRequestTarget) = {}
	  }; 
	  add(btnAddDelDay) */
  	var i = 0	 
    lbDelDay.foreach(dde => {
    	vmDelDayEntity = VarModel[StkOrdDelDayEntity](dde)
        dcDelDayRV.add(new StockOrderDelDayPanel(dcDelDayRV.newChildId(),vmDelDayEntity, orderStartIndex, dcOrderDayIndex + i * 2, mainPage).setOutputMarkupId(true))
        i += 1
	    }
    )//end of foreach
    
  /* Setter method of the VarModel to set the DelDay Entity*/
   def delDayEntSet(deldayEnt:StkOrdDelDayEntity,x:StkOrdDelDayEntity) = {
		val ordLi = x.ordEntities
	    x.ordEntities.clear()
	    x.ordEntities.appendAll(deldayEnt.ordEntities)
	    log.debug("order entities==============:"+x.ordEntities)
   }    
}//end of StockOrderDCPanel