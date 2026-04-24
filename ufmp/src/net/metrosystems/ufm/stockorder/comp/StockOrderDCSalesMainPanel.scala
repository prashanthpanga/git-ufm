package net.metrosystems.ufm.stockorder.comp

import scala.annotation.serializable
import scala.collection.mutable.ArrayBuffer

import org.apache.wicket.AttributeModifier
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.RepeatingView
import org.apache.wicket.model.{IModel, Model}

import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.ufm.stockorder.entity.StkOrdDCEntity
import net.metrosystems.base.util.UFMLogger.log

class StockOrderDCSalesMainPanel (id: String, vmDC: IModel[ArrayBuffer[StkOrdDCEntity]], orderStartIndex: Int, delDayStartIndex: Int, mainPage: StockOrderScreen,artNo:Int,varNo:Int,gebiNo:Int) extends Panel(id) {
  
    //Repeating View for StockOrderDC Panel
    var dcPanelRV = new RepeatingView("StkOrdDCSalesPanelRv")
    
    dcPanelRV.setOutputMarkupId(true)
    add(dcPanelRV)
    
    val lbDC = vmDC.getObject()
    var dcOrderDayIndex = 0
    lbDC.foreach(ele => { 
    	val vmdc = VarModel[StkOrdDCEntity](ele)
    	val curPan = new StockOrderDCSalesPanel(dcPanelRV.newChildId(),vmdc, orderStartIndex, delDayStartIndex + dcOrderDayIndex, mainPage,artNo,varNo,gebiNo,ele.dcSuppNr).setOutputMarkupId(true)
    	curPan.add(new AttributeModifier("name", new Model("dc" + ele.dcSuppNr)))
	    dcPanelRV.add(curPan)
	    //	*2 for each set of 2 fields(qty and price) for each combination of (art & supplier) * (DC & delivDay)
	    dcOrderDayIndex += ele.delDayEntities.size * 2
	    }
    )//end of foreach
    
}//end of StockOrderDCMainPanel