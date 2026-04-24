package net.metrosystems.base.web.component.image

import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget

class YellowCircle(id: String) extends Panel(id) {
  this add MSAjaxLink("img_yellow_circle", (target: AjaxRequestTarget) => Unit)
}