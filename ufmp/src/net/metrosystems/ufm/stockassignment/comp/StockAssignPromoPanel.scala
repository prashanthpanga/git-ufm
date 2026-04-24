package net.metrosystems.ufm.stockassignment.comp

import java.util.Date
import scala.annotation.serializable
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.stockassignment.entity.{StockAssignArticleEntity, StockAssignPromoEntity, StockAssignPromoGlue}
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.util.ArticlePromotionEntity
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue

class StockAssignPromoPanel(id: String, modal: MSModalWindow)extends Panel(id) {
	setOutputMarkupId(true)
	
	
	var artNoVal = "-"
	var variantVal = "-"
	var bdlVal = "-"
	var descVal = "-"
    var promoIdVal = "-"
	
	val artNoValLabel = new MSLabel("artNoVal", VarModel(artNoVal))
	val variantValLabel = new MSLabel("variantVal", VarModel(variantVal))
	val bdlValLabel = new MSLabel("bdlVal", VarModel(bdlVal))
	val descValLabel = new MSLabel("descVal", VarModel(descVal))
	val promoIdValLabel = new MSLabel("promoIdVal", VarModel(promoIdVal))
	
	artNoValLabel setOutputMarkupId(true)
	variantValLabel setOutputMarkupId(true)
	bdlValLabel setOutputMarkupId(true)
	descValLabel setOutputMarkupId(true)
	promoIdValLabel setOutputMarkupId(true)
	
	this add artNoValLabel
	this add variantValLabel
	this add bdlValLabel
	this add descValLabel
	this add promoIdValLabel
	
	def loadArticleInfo(stockAssignArticleEntity :StockAssignArticleEntity, delDay: Date){
	  artNoVal = stockAssignArticleEntity.artNo.toString
	  variantVal = stockAssignArticleEntity.varNo.toString
	  bdlVal = stockAssignArticleEntity.bundleNo.toString
	  descVal = stockAssignArticleEntity.articleDesc
	  
	  var promoIdList: ListBuffer[ArticlePromotionEntity] = new PromotionInfoGlue().getArtListPromoInfo(new java.sql.Date(delDay.getTime), stockAssignArticleEntity.avg, true)
	  
	  promoIdVal = "-"
	  if(!promoIdList.isEmpty && promoIdList.size > 0){
	    promoIdVal = promoIdList.head.promotionId.toString
	    for(promo <- promoIdList.tail){
	    	promoIdVal += ", " + promo.promotionId.toString
	    }
	  }
	  
	}
}