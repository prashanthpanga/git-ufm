package net.metrosystems.base.web.component.panel

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.ResourceModel
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.behavior.KeyBehavior

/**
 * MBo:
 * Base class for all YellowPanels
 * It ads F7 Behavior
 * The ModalWindow will be set with a Panel that usually extends the FilterPanel. 
 * By that the F8 Behavior will be added
 * 
 * have in mind that due to Markup Inheritance in the childs Markup u have to use 
 * wicket:extend instead of wicket:panel !!! 
 */
abstract class MSYellowPanel(id: String) extends Panel(id) {
 
  setOutputMarkupId(true)
  
  val modal: MSModalWindow = new MSModalWindow("modal")
  //Title is defined as method as it need to be called when the user switch
  // the locale
  def title = new ResourceModel("lModalTitle").getObject().trim()
  modal.setTitle(title);
  val modalpanel : MSFilterPanel
  /* MBo:
   * Callback method that will be called from javascript on F7 - see F7Behavior for binding
   * overwrite this method to change the action that will take place in response to f7 keystroke
   */

  override def onInitialize() {
    super.onInitialize()
    modal.setContent(modalpanel)
    add(modal)
    val f7CallbackFN = (target: AjaxRequestTarget) => {
    log.trace("f7 called ...")
      //      println("f7 called ...")
    target.focusComponent(modalpanel.f7FocusComp)
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  }
    //    // keybindings added to the panel  itself are not called  10.04.2013 MBO
    this.getPage() add (KeyBehavior(118, f7CallbackFN))
    //    //    println("... initalized MSYellowPanel")

  }
  
}