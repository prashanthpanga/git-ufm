package net.metrosystems.ufm.flexibleorder

import scala.annotation.serializable

import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.ufm.flexibleorder.comp.{FlexOrderArtListPanel, FlexOrderFilterPanel, FlexOrderStoreListPanel}

/**
 *  Status - frist strike 
 * have in mind that order of filter, artlist and storelist is not free, as they all have references: * Storelist is set from within filter so storelist comes first and filter can refer to it * artlist is referencing filter so filter comes first ==> storelist than filter than artlist *   
 */
class FlexibleOrderScreen extends RootWebpage {    def  yellowPanel = new EmptyPanel("yellowPanel");   def pageCaption: String = { "FlexOrder" };   def buttonPanel = new EmptyPanel("buttonPanel");  def content(): String = {"Flexible Order" };
  setOutputMarkupId(true)	
  val flexOrderGlue = new FlexibleOrderGlue(this)  
  
  var  flexOrderStoreOverviewComp = new FlexOrderStoreListPanel ("storelist", flexOrderGlue)
  flexOrderStoreOverviewComp.setOutputMarkupId(true)
  this add(flexOrderStoreOverviewComp);

  
  val flexOrderFilterComp = new FlexOrderFilterPanel ("filter", flexOrderGlue)
  this add (flexOrderFilterComp);
  
  val flexOrderArtListComp = new FlexOrderArtListPanel ("artlist", flexOrderGlue)
  flexOrderArtListComp.setOutputMarkupId(true)
  this add(flexOrderArtListComp);
  
  
  
}