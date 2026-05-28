package net.metrosystems.ufm.stockassignment.comp

import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.model.ResourceModel
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.markup.html.border.Border
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import net.metrosystems.ufm.stockassignment.entity.StockAssignSelectedEntity

class StockAssignmentExchangeArtSearchModel(id: String,modal: MSModalWindow , mainPage: StockAssignmentScreen,filterEty:StockAssignSelectedEntity) extends Panel(id) {

  setOutputMarkupId(true)
  
  def title = new ResourceModel("exArtSearchModalTitle").getObject().trim()
  modal.setTitle(title);
  
  val articleSPanel=new StockAssignmentExchangeArtSearchPanel("articleSearchPanel", mainPage,filterEty)
  add(articleSPanel)

}