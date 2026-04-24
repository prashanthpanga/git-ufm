package net.metrosystems.base.web.component.panel

import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.behavior.KeyBehavior

/**
 * MBo:
 * Default FilterPanel for the modalWindow that is called on the MSYellowPanel
 * BEWARE althoug your are providing an MSSubmitLink, the validation of the form is NOT done - the f8Callback is using Ajax, so no FormProcessing ...
 */
abstract class MSFilterPanel(id: String, modal: MSModalWindow) extends Panel(id) {
  
  setOutputMarkupId(true)

  // F8 now added to Yellowpanel ... .
//  var f8CallbackFN :(AjaxRequestTarget) => Unit = (target: AjaxRequestTarget)=> {
//    println(" ... got a call on F8 ")
//    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
//     /* !!!!! BEWARE
//     * this is ajax so NO FORM PROSESSING IS DONE HERE until you request it -eg. via
//     *  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur") 
//     *  in the implementing class AFTER you added all FormComponents to the Form !!!    */    
//    onExecute(target)
//  }
//  
//  val f8Behavior =new F8Behavior(f8CallbackFN) 
//  modal.add(f8Behavior)
//  
  var f7FocusComp: Component= null
  def onExecute : (AjaxRequestTarget) => Unit
  def onAbort : (AjaxRequestTarget) => Unit
  
  override def onInitialize() {
    super.onInitialize()
    this.getPage().add(KeyBehavior(119, onExecute))
    this.getPage().add(KeyBehavior(13, onExecute))
  }
}