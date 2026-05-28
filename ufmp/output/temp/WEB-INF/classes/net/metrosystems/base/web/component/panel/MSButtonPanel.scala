package net.metrosystems.base.web.component.panel
import org.apache.wicket.markup.html.panel.Panel

class MSButtonPanel(id: String) extends Panel(id) {
  override def getLocale() = {
    getSession().getLocale()
  }
  setOutputMarkupId(true)
}