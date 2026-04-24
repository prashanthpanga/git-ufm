package net.metrosystems.ufm.stockassignment.comp

import java.lang.Override
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.{bufferAsJavaList, seqAsJavaList}
import scala.collection.mutable.ListBuffer
import scala.math.BigDecimal.double2bigDecimal
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.label.{MSCurrencyLabel, MSLabel}
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.stockassignment.entity.{StockAssignArticleEntity, StockAssignStoreEntity}
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import net.metrosystems.ufm.supplierassignment.entity.SAStoreEntity
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.util.storeadlinfo.entity.StoreAdlInfoEntity

class StockAssignStorePromoPanel(id: String, modal: MSModalWindow)extends Panel(id) {
	setOutputMarkupId(true)
	
	val promoInfoGlue = new PromotionInfoGlue
	var artNoVal = "-"
    var variantVal = "-"
    var bdlVal = "-"
    var descVal = "-"
    var dcVal = "-"
    var sidVal = "-"
	  
    val promoIdList:ListBuffer[StoreAdlInfoEntity] = new ListBuffer[StoreAdlInfoEntity]()
	
	val promoWMC = new WebMarkupContainer("promoWMC")
	val promoLdv = new ListDataProvider[StoreAdlInfoEntity](promoIdList)
	
	val promoDv = new DataView[StoreAdlInfoEntity]("promoDv", promoLdv){
	  @Override
	  def populateItem(item: Item[StoreAdlInfoEntity]){
	    var promoEntity: StoreAdlInfoEntity = item.getModelObject
	    item.setOutputMarkupId(true)
	    
	    val wmc2 = new RowWMC("wmc2", item)
	    item.add(wmc2)
	    if(promoEntity.promoId != 0){
	      wmc2.add(new MSLabel("promoIdVal", VarModel(promoEntity.promoId.toString)))
	    }else{
	      wmc2.add(new MSLabel("promoIdVal", VarModel("-")))
	    }
	    
	    wmc2.add(new MSCurrencyLabel("salesPriceVal", VarModel(promoEntity.salesPrice)))
	    if(promoEntity.promoPrice != 0){
	    	wmc2.add(new MSCurrencyLabel("promoPriceVal", VarModel(promoEntity.promoPrice)))
	     }else{
	      wmc2.add(new MSLabel("promoPriceVal", VarModel("-")))
	    }
	  }
	}
	promoDv setOutputMarkupId(true)
	promoWMC setOutputMarkupId(true)
	promoWMC add promoDv
	
	val artNoValLabel = new MSLabel("artNoVal", VarModel(artNoVal))
	val variantValLabel = new MSLabel("variantVal", VarModel(variantVal))
	val bdlValLabel = new MSLabel("bdlVal", VarModel(bdlVal))
	val descValLabel = new MSLabel("descVal", VarModel(descVal))
	val dcValLabel = new MSLabel("dcVal", VarModel(dcVal))
	val sidValLabel = new MSLabel("sidVal", VarModel(sidVal))
	
	val commentValList:ListBuffer[StoreAdlInfoEntity] = new ListBuffer[StoreAdlInfoEntity]()
	val commentLdv = new ListDataProvider[StoreAdlInfoEntity](commentValList)
	
	val commentDv = new DataView[StoreAdlInfoEntity]("commentDv", commentLdv){
	  @Override
	  def populateItem(item: Item[StoreAdlInfoEntity]){
	     val commentWMC2 = new RowWMC("commentWMC2", item)
	    item.add(commentWMC2)
	    val comEntity:StoreAdlInfoEntity = item.getModelObject
	    item setOutputMarkupId true
	    commentWMC2.add(new MSLabel("commentVal", VarModel(comEntity.comment)))
	  }
	}
	
	val commentWMC = new WebMarkupContainer("commentWMC")
	commentWMC.setOutputMarkupId(true)
	commentWMC.setVisible(true)

	artNoValLabel setOutputMarkupId(true)
	variantValLabel setOutputMarkupId(true)
	bdlValLabel setOutputMarkupId(true)
	descValLabel setOutputMarkupId(true)
	dcValLabel setOutputMarkupId(true)
	sidValLabel setOutputMarkupId(true)
	
	this add artNoValLabel
	this add variantValLabel
	this add bdlValLabel
	this add descValLabel
	this add dcValLabel
	this add sidValLabel
	commentWMC add commentDv
	this add commentWMC
	this add promoWMC
	
	def loadArticleInfo(promoInfo: Boolean, stockAssignArticleEntity :StockAssignArticleEntity, stockAssignStoreEntity: StockAssignStoreEntity, delDay: Date){
	  artNoVal = stockAssignArticleEntity.artNo.toString
	  variantVal = stockAssignArticleEntity.varNo.toString
	  bdlVal = stockAssignArticleEntity.bundleNo.toString
	  descVal = stockAssignArticleEntity.articleDesc
	  dcVal = stockAssignStoreEntity.dcNumber.toString
	  sidVal = stockAssignStoreEntity.sid.toString
	  
	  commentValList.clear
	  commentValList.addAll(promoInfoGlue.loadComment(ArtVarGeb(stockAssignArticleEntity.artNo, 
			  							stockAssignArticleEntity.varNo, 
			  							stockAssignArticleEntity.bundleNo), 
			  							new java.sql.Date(delDay.getTime),
			  							stockAssignStoreEntity.sid))
			  							
	  if (commentValList.isEmpty)
		  commentValList.add(new StoreAdlInfoEntity("-", -1, -1f, -1f))
			  							
	  promoIdList.clear
	  if(promoInfo){
		  promoIdList.addAll(promoInfoGlue.loadAllPrices(ArtVarGeb(stockAssignArticleEntity.artNo, 
			  		stockAssignArticleEntity.varNo, 
			  		stockAssignArticleEntity.bundleNo),
			  		new java.sql.Date(delDay.getTime),
			  		stockAssignStoreEntity.sid))
	  }else{
		  promoIdList.addAll(promoInfoGlue.loadSalesPrices(ArtVarGeb(stockAssignArticleEntity.artNo, 
			  		stockAssignArticleEntity.varNo, 
			  		stockAssignArticleEntity.bundleNo),
			  		new java.sql.Date(delDay.getTime),
			  		stockAssignStoreEntity.sid))
	  }

	
			  		
	}
	
		
	
	def loadSAArticleInfo(promoInfo: Boolean, saArticleEntity :SAArticleEntity, saStoreEntity: SAStoreEntity, delDay: Date){
	  artNoVal = saArticleEntity.artNr.toString
	  variantVal = saArticleEntity.varNr.toString
	  bdlVal = saArticleEntity.gebiNr.toString
	  descVal = saArticleEntity.desc
	  dcVal = saStoreEntity.dcNo.toString
	  sidVal = saStoreEntity.sid.toString
	  
	  commentValList.clear
	  commentValList.addAll(promoInfoGlue.loadComment(ArtVarGeb(saArticleEntity.artNr, 
			  							saArticleEntity.varNr, 
			  							saArticleEntity.gebiNr), 
			  							new java.sql.Date(delDay.getTime),
			  							saStoreEntity.sid))
			  							
	  if (commentValList.isEmpty)
		  commentValList.add(new StoreAdlInfoEntity("-", -1, -1f, -1f))
			  							
	  promoIdList.clear
	  if(promoInfo){
		  promoIdList.addAll(promoInfoGlue.loadAllPrices(ArtVarGeb(saArticleEntity.artNr, 
			  		saArticleEntity.varNr, 
			  		saArticleEntity.gebiNr),
			  		new java.sql.Date(delDay.getTime),
			  		saStoreEntity.sid))
	  }else{
		  promoIdList.addAll(promoInfoGlue.loadSalesPrices(ArtVarGeb(saArticleEntity.artNr, 
			  		saArticleEntity.varNr, 
			  		saArticleEntity.gebiNr),
			  		new java.sql.Date(delDay.getTime),
			  		saStoreEntity.sid))
	  }

	
			  		
	}

}