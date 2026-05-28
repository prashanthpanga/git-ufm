package net.metrosystems.base.web.component.image

import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.link.MSAjaxLink

class GreenCircle(id: String) extends Panel(id) {
  this add MSAjaxLink("img_green_circle", (target: AjaxRequestTarget) => Unit)
}//end of class.