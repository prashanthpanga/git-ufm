package net.metrosystems.test.mixinprocess

import org.apache.wicket.markup.html.panel.Panel

import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.EmptyPanel



class Mbo extends RootWebpage {
//  pageParam: PageParameters 
//  def this() = this(new PageParameters())
  
  
  def pageCaption(): String = { "Mixin Test ... " }
  def yellowPanel(): Panel = { new EmptyPanel("yellowPanel") }
  def buttonPanel = new EmptyPanel("buttonPanel")
  this.add(new MboBasePanel("basepanel"))
  

  //the idea is to have a 
  // Basepanel that will be extended with a trait that holds the Components hierarchy 
  // and one or more trait(s) which mixes in the process
  //
  // As the Process Trait is restricted to be mixed in only if the CompHierarchy is also mixed in , it can access all components.
  //
  // by that we can mix in different processes to a CompHierarchy - think of FlexOrder Dialog that has different processes for 
  // BBXD, PAXD, DSD and RUSH : You need only the for Processes, but u mix them in (loose coupling...).
  
  // The descision, what panel with wich Process is loaded, is done on the pageParam
  
  

}