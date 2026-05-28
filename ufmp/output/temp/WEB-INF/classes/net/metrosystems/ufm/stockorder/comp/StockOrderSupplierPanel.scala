package net.metrosystems.ufm.stockorder.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.asScalaBuffer
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.RepeatingView
import org.apache.wicket.model.IModel
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.stockorder.entity.StkOrdSupplierEntity
import net.metrosystems.ufm.stockorder.entity.StkOrdArticleEntity
/**
 * This class holds the Supplier Row Component information.
 * The number of supplier rows is determined by the StkOrdSupplierEntity List that each Article has.
 * 
 * @param id  the unique id
 * @param liSuppliers the list of StkOrdSupplierEntity
 */

class StockOrderSupplierPanel(id: String, vmSupp: IModel[java.util.List[StkOrdSupplierEntity]],mainPage: StockOrderScreen,artEle:StkOrdArticleEntity) extends Panel(id) {
  
    /*Repeating View for StockOrderSupplier Row */
    var supplierPanelRV = new RepeatingView("StkOrdSuppRowRv")
    add(supplierPanelRV)
  
    /* A VarModel , that holds the StkOrdSupplierEntity is passed on to the SupplierRow Component, so that it can render */
 /*
      * Sorting the Suppliers by SupplierName
      * QC22021
     */
    
    val lbSuppEnty = vmSupp.getObject()  //.sortBy(_.suppName.trim())
    var vmSuppEnt: IModel[StkOrdSupplierEntity] = null

    lbSuppEnty.foreach(ele => { 
    	 vmSuppEnt = VarModel(ele)
         supplierPanelRV.add(new StockOrderSupplierRow(supplierPanelRV.newChildId(),vmSuppEnt,mainPage,artEle))
	    }
    )
   
}//end of StockOrderSupplierPanel