package net.metrosystems.ufm.articleosproinfo.comp

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.request.mapper.parameter.PageParameters

import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.ufm.articleosproinfo.AOSPInfoScreen

class AOSPFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: AOSPInfoScreen) extends MSFilterPanel(id, modal) {

	  /** onExecute called when F7 is pressed*/
  def onExecute = (target: AjaxRequestTarget) => {
    
  } //end of onExecute  

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
   
  } //end of onAbort

}