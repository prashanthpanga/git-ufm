package net.metrosystems.test.stockassignshow

import org.apache.wicket.markup.html.panel.Panel

import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.EmptyPanel

class StockAssignStoreScreen extends RootWebpage {

  def pageCaption(): String = { "Stock Assignment Showcase" }
  def buttonPanel = new EmptyPanel("buttonPanel")

  def yellowPanel(): Panel = { new StockAssignmentFilter("yellowPanel") }
  
//  def getPage(): Page = { null }
  
  this.add(new StockAssignStorePanel("stockAssignStorePanel"))

}