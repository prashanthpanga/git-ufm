package net.metrosystems.ufm.template.comp
import net.metrosystems.ufm.template.TemplateScreen
import net.metrosystems.base.web.component.panel.MSButtonPanel
import org.apache.wicket.ajax.AjaxRequestTarget

class TemplateButtonPanel (id: String, mainPage : TemplateScreen) extends MSButtonPanel(id) {
	var enableStatus = false
 	
  /* To enable/disable the save button */
  def setBtnEnabled(isEnabled: Boolean, target: AjaxRequestTarget) = {
  }//end of setSaveEnabled

}