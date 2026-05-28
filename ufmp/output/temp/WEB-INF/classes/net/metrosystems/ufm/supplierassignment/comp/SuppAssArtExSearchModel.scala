package net.metrosystems.ufm.supplierassignment.comp

import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.model.ResourceModel
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.markup.html.border.Border
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.ufm.supplierassignment.SupplierAssignmentScreen
import net.metrosystems.ufm.supplierassignment.entity.SuppAssSelectedEntity
import net.metrosystems.ufm.supplierassignment.entity.SuppAssArtExEntity
import net.metrosystems.ufm.supplierassignment.entity.SuppAssFilterEntity
import net.metrosystems.ufm.supplierassignment.entity.SuppAssArticleEntity
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import java.util.Date
import net.metrosystems.ufm.supplierassignment.SAScreen

class SuppAssArtExSearchModel(id: String
                                       ,modal: MSModalWindow 
                                       // ,mainPage: SupplierAssignmentScreen
                                       ,mainPage: Option[Any]
                                       ,searchEntity: Option[SuppAssArticleEntity]
                                       ,artInfo: Option[ArticleInfoEntity]
                                       ,orderDate : Date
                                       ,deliveryDayStore: Date 
                                       ,cutOff: Int
                                       ,suppAssFilterEntity: SuppAssFilterEntity
                                       ) extends Panel(id) {

  setOutputMarkupId(true)
  /*parentParam.get.asInstanceOf[OMFilterEntity]
  var parentParam:Option[Any] = None*/
  
  def title = new ResourceModel("exArtSearchModalTitle").getObject().trim()
  modal.setTitle(title);
  
  val articleSPanelSuppAss = new SuppAssArtExSearchPanel("suppAssSearchPanel", mainPage, searchEntity, artInfo, orderDate, deliveryDayStore, cutOff, suppAssFilterEntity)
  add (articleSPanelSuppAss)

}