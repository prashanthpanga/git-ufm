package net.metrosystems.base.web.component.image

import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.web.component.util.MSCompSettings

class FactorCalcDisable(id: String) extends Panel(id) {
  this add MSAjaxLink("img_factor_share_disabled", (target: AjaxRequestTarget) => Unit)(MSCompSettings(()=>true,() => false))
}