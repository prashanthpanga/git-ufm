package net.metrosystems.ufm.pricemaintenance.comp
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.model.Model
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import scala.collection.mutable.ListBuffer
import java.util.List
import java.util.LinkedList
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.label.{MSCurrencyLabel, MSLabel}
import net.metrosystems.ufm.common.util.ArticlePromotionEntity
import net.metrosystems.ufm.pricemaintenance.entity.PMEntity

class PricePromotionPanel(model: ModalWindow, id: String, selected:PMEntity,promoDetail:ArticlePromotionEntity ) extends Panel(id) {
  var artNoVal =selected.artNr
  var variantVal = selected.varNr
  var bdlVal = selected.gebiNr
  var descVal = selected.artDesc
  var  listOfEntity  = new LinkedList[ArticlePromotionEntity]()
  if(promoDetail!=null){
    listOfEntity.add(promoDetail)
  }
  log.info("inside PricePromotionpanel")
  var ldv = new ListDataProvider[ArticlePromotionEntity](listOfEntity)
  val promoIdList:ListBuffer[ArticlePromotionEntity] = new ListBuffer[ArticlePromotionEntity]()
  
  val promoWMC = new WebMarkupContainer("promoWMC")
  val promoLdv = new ListDataProvider[ArticlePromotionEntity](listOfEntity)
  
  val promoDv = new DataView[ArticlePromotionEntity]("promoDv", ldv){
    @Override
    def populateItem(item: Item[ArticlePromotionEntity]){
      var promoEntity: ArticlePromotionEntity = item.getModelObject
      item.setOutputMarkupId(true)
      
      val wmc2 = new RowWMC("wmc2", item)
      item.add(wmc2)
      if(promoEntity.promotionId != 0){
        wmc2.add(new MSLabel("promoIdVal", VarModel(promoEntity.promotionId.toString)))
      }else{
        wmc2.add(new MSLabel("promoIdVal", VarModel("-")))
      }
      wmc2.add(new MSLabel("promoPrice", VarModel(promoEntity.promotionPrice.toString)))
    }
  }
  promoDv setOutputMarkupId(true)
  promoWMC setOutputMarkupId(true)
  promoWMC add promoDv
  
  val artNoValLabel = new MSLabel("artNoVal", VarModel(artNoVal))
  val variantValLabel = new MSLabel("variantVal", VarModel(variantVal))
  val bdlValLabel = new MSLabel("bdlVal", VarModel(bdlVal))
  val descValLabel = new MSLabel("descVal", VarModel(descVal))

  artNoValLabel setOutputMarkupId(true)
  variantValLabel setOutputMarkupId(true)
  bdlValLabel setOutputMarkupId(true)
  descValLabel setOutputMarkupId(true)
  artNoValLabel setOutputMarkupId(true)
  variantValLabel setOutputMarkupId(true)
  bdlValLabel setOutputMarkupId(true)
  descValLabel setOutputMarkupId(true)
  this add artNoValLabel
  this add variantValLabel
  this add bdlValLabel
  this add descValLabel
  this add promoWMC
}