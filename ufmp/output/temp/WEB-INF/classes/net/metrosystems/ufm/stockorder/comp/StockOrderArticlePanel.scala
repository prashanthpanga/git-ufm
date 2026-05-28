package net.metrosystems.ufm.stockorder.comp

import scala.annotation.serializable
import org.apache.wicket.markup.html.form.CheckBox
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.stockorder.entity.StkOrdArticleEntity
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.stockorder.entity.StkOrdSelectedFilterEntity
import net.metrosystems.base.web.component.util.MSCompSettings


class StockOrderArticlePanel(id: String, vm: IModel[StkOrdArticleEntity],puarEntity:StkOrdSelectedFilterEntity) extends Panel(id){

	var stkOrdArticleEntity = vm.getObject()
	val artDesc = if (stkOrdArticleEntity.artDesc != null) stkOrdArticleEntity.artDesc else ""
	val sortText = if (stkOrdArticleEntity.sortText != null) stkOrdArticleEntity.sortText else ""
	val sizeText = if (stkOrdArticleEntity.sizeText != null) stkOrdArticleEntity.sizeText else ""
	val fullsortText = if (stkOrdArticleEntity.fullsortText != null) stkOrdArticleEntity.fullsortText else ""
	
	add(new MSLabel("sortGrp", VarModel(if(stkOrdArticleEntity.sortGrp==0)"" else stkOrdArticleEntity.sortGrp.toString())))
	add(new MSLabel("artNr", VarModel(stkOrdArticleEntity.artNr.toString())))
	add(new MSLabel("varNr", VarModel(stkOrdArticleEntity.varNr.toString())))
	add(new MSLabel("gebiNr", VarModel(stkOrdArticleEntity.gebiNr.toString())))
	add(new MSLabel("subSysNr", VarModel(if(stkOrdArticleEntity.subSysNr==0)"" else stkOrdArticleEntity.subSysNr.toString())))
		add(new MSLabel("artDesc", VarModel(
									    if(stkOrdArticleEntity.artDesc.size<29){
									    	stkOrdArticleEntity.artDesc}
									    else{
									    	stkOrdArticleEntity.artDesc.substring(0,29)
									    })).add(new AttributeModifier("title", artDesc)))
	
	//add(new MSLabel("artDesc", VarModel(stkOrdArticleEntity.artDesc)).add(new SimpleAttributeModifier("title", artDesc)))
    if(RootApp.sortFullTextCheck(puarEntity.puar.toInt)!= null){
      add(new MSLabel("sortText", VarModel(
                      if(fullsortText.size<32){
                        fullsortText}
                      else{
                       fullsortText.substring(0,32)
                      })).add(new AttributeModifier("title", fullsortText)))
      var sizeTextMSCSettings = MSCompSettings(()=>false)
      add(MSLabel("sizeText", VarModel(stkOrdArticleEntity.sizeText))(sizeTextMSCSettings))
    }
    else{
    add(new MSLabel("sortText", VarModel(stkOrdArticleEntity.sortText)).add(new AttributeModifier("title", sortText)))
	  add(new MSLabel("sizeText", VarModel(stkOrdArticleEntity.sizeText)).add(new AttributeModifier("title", sizeText)))
    }
    add(new MSLabel("merchGrp", VarModel(stkOrdArticleEntity.merchGrp)))
	add(new MSLabel("cbb", VarModel(stkOrdArticleEntity.cbb.toString())))
	add(new CheckBox("isKg", VarModel(stkOrdArticleEntity.isKg)))
	
}//end of StockOrderArticlePanel

     
