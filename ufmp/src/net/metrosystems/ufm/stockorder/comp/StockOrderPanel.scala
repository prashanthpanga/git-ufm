package net.metrosystems.ufm.stockorder.comp

import scala.annotation.serializable

import org.apache.wicket.AttributeModifier
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.{IModel, Model}

import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.ufm.stockorder.entity.StkOrdArticleEntity
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.stockorder.entity.StkOrdHistoricalSalesEntity
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.stockorder.entity.StkOrdSelectedFilterEntity
class StockOrderPanel(id: String, vm: IModel[StkOrdArticleEntity], orderStartIndex: Int, delDayStartIndex: Int, mainPage: StockOrderScreen,artEle:StkOrdArticleEntity,puarEntity:StkOrdSelectedFilterEntity) extends Panel(id) {
  /* Get the list of suppliers from the stock order article entity
   * and pass the list to the Stock Order Supplier Panel
   */
  var suppliersLB = vm.getObject().suppEntities
 
  /*Increment the current Supplier Position for tabindex */
  mainPage.currSuppPos +=1	
  
  /* Container for adding Styles dynamically to Stock Order Screen*/
  var divCSS= new WebMarkupContainer("divCSS")
  divCSS.setOutputMarkupId(true)
  add(divCSS)

  /* Get the list of DC's from the stock order article entity
   * and pass the list to the Stock Order DC Panel
   */  
  var dcLB = vm.getObject().dcEntities
  
  val vmsup = VarModel.forList(suppliersLB)
  val vmdc = VarModel(dcLB)
  
  //divCSS.add(new AttributeModifier("class", true, new Model[String](if (artIndex % 2 == 0) "even" else "odd")))
  
  divCSS.add(new StockOrderArticlePanel("stockOrderArticlePanel",vm,puarEntity).setOutputMarkupId(true))
  divCSS.add(new StockOrderSupplierPanel("stockOrderSupplierPanel",vmsup,mainPage,artEle).setOutputMarkupId(true))
  
  /* Calculating Width for StockorderScreen*/
  val delDayDiff = mainPage.ttDelDays
  //dcLB.foreach(ele => delDayDiff = ele.delDayEntities.size)

  var width=0.0
  /*if(vmdc.getObject().size==1)  {
    if((delDayDiff)==1){
      width=87.2
    } else {
      width=(49+(34.1*(delDayDiff))+(3.8*(delDayDiff+1)))
    }
  } else {
    if((delDayDiff)==1){
      width=(49+(34.1 * vmdc.getObject().size) + (4 * vmdc.getObject().size))
    } else {
      width=(49+(34.1 * ((delDayDiff) * (vmdc.getObject().size)))+ (3.8 * ((delDayDiff) * (vmdc.getObject().size))))
    }
  }*/
  
   if(vmdc.getObject().size==1)  {
    if((delDayDiff)==1){
      width=100.2
    } else {
      width=(62+(34.1*(delDayDiff))+(3.8*(delDayDiff+1)))
    }
  } else {
    if((delDayDiff)==1){
      width=(62+(34.1 * vmdc.getObject().size) + (4 * vmdc.getObject().size))
    } else {
      width=(62+(34.1 * ((delDayDiff) * (vmdc.getObject().size)))+ (3.8 * ((delDayDiff) * (vmdc.getObject().size))))
    }
  }
  divCSS.add(new AttributeModifier("style",new Model("width:"+width.toString()+"em;")))  
  
  val art = vm.getObject
  divCSS.add(new AttributeModifier("name", new Model(art.artNr + "#" + art.varNr + "#" + art.gebiNr)))
  divCSS.add(new StockOrderDCMainPanel("stockOrderDCMainPanel", vmdc, orderStartIndex, delDayStartIndex, mainPage).setOutputMarkupId(true))
  val StockOrderDCSalesMainPanel = new StockOrderDCSalesMainPanel("stockOrderDCMainPanel1", vmdc, orderStartIndex, delDayStartIndex, mainPage,art.artNr,art.varNr,art.gebiNr).setOutputMarkupId(true)
  divCSS.add(StockOrderDCSalesMainPanel)
  if(mainPage.pageParameters.get("paramHistSaleInfo").toString().equals("false")){
    StockOrderDCSalesMainPanel.setVisible(false)
  //divCSS.add(new StockOrderDCSalesMainPanel("stockOrderDCMainPanel1", vmdc, orderStartIndex, delDayStartIndex, mainPage).setOutputMarkupId(true)).setVisible(false)
    }else{
   // divCSS.add(new StockOrderDCSalesMainPanel("stockOrderDCMainPanel1", vmdc, orderStartIndex, delDayStartIndex, mainPage).setOutputMarkupId(true)).setVisible(true)
    StockOrderDCSalesMainPanel.setVisible(true)
  }
  
 //divCSS.add(new AttributeModifier("class", true, new Model[String](if (artIndex % 2 == 0) "even" else "odd")))
  

}//end of StockOrderPanel