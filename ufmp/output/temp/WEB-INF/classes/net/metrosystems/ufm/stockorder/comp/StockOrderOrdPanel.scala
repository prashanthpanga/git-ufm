package net.metrosystems.ufm.stockorder.comp

import scala.annotation.serializable
import scala.collection.mutable.ArrayBuffer

import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.RepeatingView
import org.apache.wicket.model.IModel

import net.metrosystems.base.web.behavior.{TableClickSelectionBehavior, TableHighlightBehavior}
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.ufm.stockorder.entity.StkOrdOrderEntity

class StockOrderOrdPanel (id: String, vm: IModel[ArrayBuffer[StkOrdOrderEntity]], orderStartIndex: Int, dcOrderDayIndex: Int, mainPage: StockOrderScreen) extends Panel(id) {

  /* Repeating View for StockOrderDelDayPanel */
    var orderRowRV = new RepeatingView("StkOrdOrderRowRv")
    orderRowRV.setOutputMarkupId(true)
    add(orderRowRV)
    
    /* Get the Orders list buffer from the var model object */
    val lbOrders = vm.getObject()
    
    var vmOrdEnt: IModel[StkOrdOrderEntity] = null
    /* Repeat the order row panel for each order  */
    var i = 0
    lbOrders.foreach(eleOrdEnt => { 
        vmOrdEnt = VarModel(eleOrdEnt)
        /*
         * US1310
         * The user is restricted to place orders if the blocking code is > 0 for the selected delivery day 
         */
        
         if(eleOrdEnt.sperrStat != 0)
        	 orderRowRV.add(new StockOrderEmptyRow(orderRowRV.newChildId(), vmOrdEnt, orderStartIndex + i,  dcOrderDayIndex, mainPage).setOutputMarkupId(true))
         else
        	 orderRowRV.add(new StockOrderOrderRow(orderRowRV.newChildId(),vmOrdEnt, mainPage.selFLEnty, orderStartIndex + i,  dcOrderDayIndex, mainPage).setOutputMarkupId(true))
         
        i += 1
        
    	}
    )
    
  add(new TableClickSelectionBehavior("#addOrderTbl"))
  add(new TableHighlightBehavior("#addOrderTbl"))
    
}//end of StockOrderOrdPanel