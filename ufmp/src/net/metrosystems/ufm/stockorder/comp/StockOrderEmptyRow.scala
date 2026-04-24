package net.metrosystems.ufm.stockorder.comp

import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.behavior.{TableClickSelectionBehavior, TableHighlightBehavior}
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.textfield.{MSRichCurrTextField, MSRichGenTextField}
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.ufm.stockorder.entity.StkOrdOrderEntity
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.AttributeModifier


class StockOrderEmptyRow(id: String, vm: IModel[StkOrdOrderEntity], orderIdx: Int, delivDayIdx: Int, mainPage: StockOrderScreen) extends Panel(id) {
  
  var stkOrdOrderEntity = vm.getObject()
  val mPage = mainPage
  
  this setOutputMarkupId (true)
  
  var vModelQty = VarModel(stkOrdOrderEntity.ordQty, stkOrdOrderEntity.ordQty_=)
  add(textBoxWithTab("ordQty", vModelQty, classOf[Float],0))
  
  var vModelPrice = VarModel(stkOrdOrderEntity.ufmPrice, stkOrdOrderEntity.ufmPrice_=)
  add(currField("ufmPrice", vModelPrice,10000 ))

  
  //var bubp = stkOrdOrderEntity.suppNr.
  add(new MSLabel("bubpmms", VarModel(""))).setVisible(true).setEnabled(false)
  
//  add(new MSLabel("ordNr", VarModel(""))).setVisible(true).setEnabled(false)
//  add(new MSLabel("ordStatus", VarModel(""))).setVisible(true).setEnabled(false)
  
  add(new TableClickSelectionBehavior("#addOrderTbl"))
  add(new TableHighlightBehavior("#addOrderTbl"))
  
  //Define Textbox with Tabindex
  def textBoxWithTab[T](markupid: String,  model: IModel[T], cls: java.lang.Class[T], indexspace: Int): MSRichGenTextField[T] = {
    val textField = MSRichGenTextField(markupid, model, cls){MSCompSettings(()=>true,()=>false)}
    textField.add(new AttributeModifier("tabindex", getTabIndexForQty() + ""))
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    	def onUpdate(target: AjaxRequestTarget) {
    	}
    })
    textField
  }//end of textBox
  

  // this method creates an ajax enabled currency field.  
  def currField(markupid: String, model: IModel[BigDecimal],indexspace: Int): MSRichCurrTextField = {
    val textField = MSRichCurrTextField(markupid, model){MSCompSettings(()=>true,()=>false)}
    textField.add(new AttributeModifier("tabindex", getTabIndexForPrice() + ""))
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
      }
    })
    textField
  }  // end of  currField  
  
  
  def getTabIndexForQty() :Int = {
	//is *2 because there are two fields(quantity and price for each day)
	mainPage.tabIndexStartValue + orderIdx * mainPage.totalDelDaysDc * 2 + delivDayIdx
  }
  
  def getTabIndexForPrice() :Int = {
  	getTabIndexForQty() + 1
  }
  	

}