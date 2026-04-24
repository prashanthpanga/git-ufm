package net.metrosystems.ufm.orderschema.osdefinition.comp

import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.ResourceModel

import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen

class OSArticleSearchModal(id: String,modal: MSModalWindow , mainPage: OSDetailsScreen) extends Panel(id) {

  setOutputMarkupId(true)
  
  def title = new ResourceModel("osSearchModalTitle").getObject().trim()
  modal.setTitle(title);
  
  val articleSPanel=new OSArticleSearchPanel("articleSearchPanel", mainPage)
  add(articleSPanel)

}
