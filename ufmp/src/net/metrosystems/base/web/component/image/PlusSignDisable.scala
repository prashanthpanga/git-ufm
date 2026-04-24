package net.metrosystems.base.web.component.image

import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings

class PlusSignDisable(id: String) extends Panel(id) {
  this add MSAjaxLink("img_disable_add", (target: AjaxRequestTarget) => Unit)(MSCompSettings(()=>true,() => false))
}//end of class.

