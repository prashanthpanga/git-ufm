package net.metrosystems.ufm.stockorder.comp

import java.text.SimpleDateFormat
import java.util.Date
import scala.annotation.serializable
import scala.util.control.Breaks.{break, breakable}
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.RepeatingView
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.ufm.stockorder.entity.StkOrdDelDayEntity
import net.metrosystems.base.web.model.CoreModel
import org.apache.wicket.model.Model
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.util.DateUtil

class StockOrderDelDayPanel(id: String, vm: IModel[StkOrdDelDayEntity], orderStartIndex: Int, dcOrderDayIndex: Int, mainPage: StockOrderScreen) extends Panel(id) {

  var deldayindex=0

   
  var visibleflag:Boolean=true
 // println(vm.getObject().dcSupNo+":"+DateUtil.getDisplayDate(vm.getObject().delDay))
  if(mainPage.MapOfvalues.get(vm.getObject().dcSupNo+":"+DateUtil.getDisplayDate(vm.getObject().delDay)).isDefined)visibleflag=mainPage.MapOfvalues.get(vm.getObject().dcSupNo+":"+DateUtil.getDisplayDate(vm.getObject().delDay)).get.toBoolean
  
  
  //Repeating View for StockOrderDelDayPanel
  var dcOrdRV = new RepeatingView("StkOrdOrdRv")
  dcOrdRV.setOutputMarkupId(true)
  add(dcOrdRV)

  var sdfToDate = new SimpleDateFormat("dd.MM.yyyy")
  var DelDay: Date = vm.getObject().delDay
  val delDayField = new MSRichDateTextField("delDay", VarModel(vm.getObject().delDay,vm.getObject().delDay_=), sdfToDate.toPattern()).add(getColorCode(visibleflag))
  val currentOrdersQuantity = new MSRichFloatTextField("currentOrdersQuantity", VarModel(vm.getObject().newOrdersQuantity, null), 2)
  val exportedOrdersQuantity = new MSRichFloatTextField("exportedOrdersQuantity", VarModel(vm.getObject().exportedOrdersQuantity, null), 2)
  
  
  
  delDayField.setEnabled(false)
  exportedOrdersQuantity.setEnabled(false)
  currentOrdersQuantity.setEnabled(false)
  currentOrdersQuantity.setOutputMarkupId (true)
//  val delDayField = new MSRichDateTextField("delDay", VarModel(vm.getObject().delDay,vm.getObject().delDay_=))
  
 
  
   /**
   * To Get Color Code Based On Margin Value 
   */
  def getColorCode(color:Boolean) = {
      color match {
      case true => getBlackAttModifier
      case _   => getRedAttModifier
    }
  } //end of getColorCode()
  
  /**
   * To set the black color font.
   */
  def getBlackAttModifier(): AttributeModifier = {
    var style = "color:black;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getBlackAttModifier

  /**
   * To set the red color font.
   */
  def getRedAttModifier(): AttributeModifier = {
    var style="background-color:#FCB9B9; color:Red;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getRedAttModifier


  delDayField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    	def onUpdate(target: AjaxRequestTarget) {

    	  /*
    	   * Enable after discuss
    	   */
//    	  vm.getObject().ordEntities.foreach(ele=> {
//    	    ele.delDay = delDayField.getModelObject()
//    	  })
    	}
    }
  )
  
  // need to enable below line of code once it is confirmed.
  //    if (isOrdExists(vm.getObject()))delDayField.setEnabled(false)

  var ordersLB = vm.getObject().ordEntities.map(ele=>{ele.dcSupNo_=(vm.getObject().dcSupNo)
    ele})

  val vmorders = VarModel(ordersLB)

  add(delDayField)
  add(exportedOrdersQuantity)
  add(currentOrdersQuantity)
  
  dcOrdRV.add(new StockOrderOrdPanel("OrderPanel", vmorders, orderStartIndex, dcOrderDayIndex, mainPage).setOutputMarkupId(true))

  /*
   * Check for the order availability for the given delivery Day
   */
  def isOrdExists(delDay: StkOrdDelDayEntity): Boolean = {
    var result = false
    breakable {
      delDay.ordEntities.foreach(ele => {
        if (ele._ordNr != 0) {
          result = true
          break
        }
      }) // end of  foreach
    } // end of break 	
    result

  } // end of validate

}//end of StockOrderDelDayPanel