package net.metrosystems.ufm.storequantities.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import org.apache.wicket.model.Model
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.storequantities.entity.{ StoreQtyArticleEntity, StoreQtyGlue}
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.ufm.common.util.ArticlePromotionEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import scala.math.Ordering.Implicits._

class StoreQtyPromotionPanel(model: ModalWindow, id:String, sqae: StoreQtyArticleEntity,stHierLfd:Int ) extends Panel(id) {

  val session = getSession().asInstanceOf[RootSession]
  val _masterList: ListBuffer[ArticlePromotionEntity] = new ListBuffer()
	_masterList.appendAll(sqae.promoList.sortWith((a,b)=> a.validFrom>b.validFrom))
	 val sqpform = new Form("sqpform")
   	add(sqpform)
   
   	val sqpmainwmc = new WebMarkupContainer("sqpmainwmc")
   	sqpmainwmc.setOutputMarkupId(true)
   	sqpform.add(sqpmainwmc)
 
   /* Data provider for the table */
   	var ldv = new ListDataProvider[ArticlePromotionEntity](_masterList)
  	/* Data view for the table */
   	var sqpdataview = prepareDataView(ldv)
   	sqpmainwmc.add(sqpdataview)   
   	
  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareDataView(ldv: ListDataProvider[ArticlePromotionEntity]): DataView[ArticlePromotionEntity] = {
    var sqpdataview = new DataView[ArticlePromotionEntity]("sqpdtable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[ArticlePromotionEntity]) {
        val wmc = new WebMarkupContainer("wmc")
        val sqpEntity = item.getModelObject()
        val evenOddModel = new Model(if (item.getIndex() % 2 == 0) "even" else "odd")
        wmc.add(new AttributeModifier("class", true, evenOddModel))
        item.setOutputMarkupId(true)
        item add wmc

        /* Wicket binding and column binding value object */
        var artnr 	= new MSLabel("artnr", VarModel(sqae.artNr))
        var varnr 	= new MSLabel("varnr", VarModel(sqae.varNr))
        var artdesc = new MSLabel("artdesc", VarModel(sqae.artDesc))
        var vardesc = new MSLabel("vardesc", VarModel(sqae.varDesc))
        var werbid 	= new MSLabel("werbid", VarModel(sqpEntity.promotionId))
        var promoType  = new MSLabel("promotype", VarModel(sqpEntity.promoType))
        var von 	= new MSLabel("von", VarModel(session.dateFormat.format(sqpEntity.validFrom)))
        var bis 	= new MSLabel("bis", VarModel(session.dateFormat.format(sqpEntity.validTo)))
        var abgang 	= new MSLabel("abgang", VarModel(sqpEntity.abgang))
        var wvk 	= new MSLabel("wvk", VarModel(sqpEntity.promotionPrice))

        wmc.add(artnr)
        wmc.add(varnr)
        wmc.add(artdesc)
        wmc.add(vardesc)
        wmc.add(werbid)
        wmc.add(promoType)
        wmc.add(von)
        wmc.add(bis)
        wmc.add(abgang)
        wmc.add(wvk)
      } //end of populateItem
    } //end of DataView

    //sqpdataview setItemsPerPage(PAGE_SIZE)
    sqpdataview
  } //end of creating a DataView.    	
  

  /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", sqpform,
    (target: AjaxRequestTarget, form: Form[_]) => {
      model.close(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  sqpmainwmc.add(okButton)	
	
  /**
   * To get the entity data from the DB
   */
  def getEntityData(): ListBuffer[ArticlePromotionEntity] = {
    var entityData: ListBuffer[ArticlePromotionEntity] = new ListBuffer()
    try {
      
        val sqGlue = new  StoreQtyGlue()
     // entityData.++=:(sasdGlue.getStockDetails(parent.getStockDetailsParams()))
        
         entityData = new PromotionInfoGlue().getArtListPromoInfo(DateUtil.today, sqae.avg, false,null,stHierLfd = stHierLfd,isReq14DaysPromo=true)
      
      //Sample data creation
      //entityData.+=(ArticlePromotionEntity(1004711,4.5f, "","",60,499))
      
      
      /* Set the status of a check box based on the, existing order list in the current DC */
      entityData.foreach(ele => {
        /* To set the display date format dd.MM.yyyy, from date object displayed field */
        //ele.strDeliveryDay_=(DateUtil.getDisplayDate(ele.deliveryDay))
      })
    } catch {
      case e: Exception => log.error("Fetching  data is failed:" ,e)
    }
    entityData
  }//end of getEntityData
   
}// end of class StoreQtyPromotionPanel