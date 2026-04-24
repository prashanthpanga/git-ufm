package net.metrosystems.ufm.stockorder.comp

import scala.annotation.serializable
import org.apache.wicket.markup.html.form.CheckBox
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.IModel
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.base.web.component.textfield.{MSRichCurrTextField, MSRichGenTextField}
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.stockorder.StockOrderScreen
import scala.collection.mutable.{ HashMap, ListBuffer, ListMap }
import java.text.DecimalFormatSymbols
import net.metrosystems.base.web.component.textfield.CurrencyPatternFieldValidator
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.markup.html.panel.FeedbackPanel
import org.apache.wicket.util.visit.IVisitor
import org.apache.wicket.util.visit.IVisit
import net.metrosystems.ufm.stockorder.entity.StkOrdSupplierEntity
import org.apache.wicket.{ AttributeModifier, Component }
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.component.textfield.CurrencyMoqPatternFieldValidator
import net.metrosystems.ufm.stockorder.entity.StkOrdArticleEntity
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils.{getGreenBoldAttModifier, getRedAttModifier}
import scala.math.round
/**
 * This class is the individual Row component for the Supplier Information.
 * The row is rendered based on each StkOrdSupplierEntity that is passed from the StockOrderSupplierPanel.
 * 
 * @param id  the unique id
 * @param im  the VarModel that holds the StkOrdSupplierEntity
 */
class StockOrderSupplierRow(id: String,im: IModel[StkOrdSupplierEntity],mainPage:StockOrderScreen,artEle:StkOrdArticleEntity) extends Panel(id) {
  
  var stkOrdSupplierEntity = im.getObject()
  var tabIndexForSupplierBbup = 100000
  val separator = new DecimalFormatSymbols(RootApp.getDBLocale4Number).getDecimalSeparator()
  this setOutputMarkupId (true)
  var tabIndexForMoq = 100000
  
  def getRounded2MOQ(dist: Float, moq: Float,moqFactor:Boolean) = {
    var tDist = dist
    if (moqFactor) {
      val rem = getOneDicimal(dist % moq)
      if (rem != 0) tDist = tDist - rem + moq
    } else {
      val rem = getOneDicimal(dist % 1f)
      if (rem != 0) tDist = tDist - rem + 1f
    }
    tDist
  } // end of getRounded2MOQ
  /**
   * Get Decimal function
   */
  def getOneDicimal(value: Float) = {
    log.info("sabithaaaaaa"+value)
    round(value * 10000).toFloat / 10000
  } // end of getOneDicimal
  /*Bind the individual components to the VarModel*/
  add(new MSLabel("suppNr", VarModel(stkOrdSupplierEntity.suppNr))).setVisible(true)
  val suppNameWmc = MSWebMarkupContainer("stkOrdSuppNameWmc", stkOrdSupplierEntity.suppName)
  suppNameWmc.setOutputMarkupId(true)
  suppNameWmc.setOutputMarkupPlaceholderTag(true)
  suppNameWmc.add(new MSLabel("suppName", VarModel((stkOrdSupplierEntity.suppName.length() >17) match{
    case true => stkOrdSupplierEntity.suppName.substring(0, 17) + "..."
    case false => stkOrdSupplierEntity.suppName
  }))).setVisible(true)
  add(suppNameWmc)
  add(new MSLabel("palFactor", VarModel(stkOrdSupplierEntity.palFactor))).setVisible(true)
 // add(new MSLabel("moq", VarModel(stkOrdSupplierEntity.moq))).setVisible(true)
  add (new CheckBox("isMultiple",VarModel(stkOrdSupplierEntity.isMultiple)))
  
  var oldMoq = stkOrdSupplierEntity.moq
  var moqTextBox = new MSRichCurrTextField("moq", VarModel(stkOrdSupplierEntity.moq, stkOrdSupplierEntity.setSupMoq_=), 2)
  moqTextBox.add(new AttributeModifier("tabindex", tabIndexForMoq + ""))
  if(stkOrdSupplierEntity.isFromLocalSupMoq){
  moqTextBox.add(getRedAttModifier())}
  if(artEle.isKg){moqTextBox.setEnabled(true)}else{moqTextBox.setEnabled(false)}
  add(moqTextBox)

  moqTextBox.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onError(target: AjaxRequestTarget, rte: RuntimeException) = {
      moqTextBox.setDefaultModelObject(stkOrdSupplierEntity.moq.toString.replace('.', separator))
      target.add(moqTextBox)
    }
    moqTextBox.add(new CurrencyMoqPatternFieldValidator())
    moqTextBox.add(new AjaxEventBehavior("onBlur") {
      def onEvent(target: AjaxRequestTarget) {
        target.getPage().visitChildren(classOf[FeedbackPanel], new IVisitor[FeedbackPanel, Void]() {
          override def component(component: FeedbackPanel, visit: IVisit[Void]) {
            if (component.isVisibleInHierarchy() && component.anyMessage()) {
              target.appendJavaScript("$('input[tabindex=" + (tabIndexForMoq - 1) + "]').select()")
              target.add(component);
            }
          }
        })
      }
    })
    override def onUpdate(target: AjaxRequestTarget) {
      mainPage.removeMsg(target)
      var isMultiple =  false
      artEle.suppEntities.foreach(sup=>{
                 if(sup.suppNr == stkOrdSupplierEntity.suppNr)
                 {
                   sup.isSUpMoqModified = false
                   isMultiple = sup.isMultiple
                 }
               })
      artEle.dcEntities.foreach(dc => {
        dc.delDayEntities.foreach(ele =>{

         val filtertedSupp = ele.ordEntities.filter(_.suppNr == stkOrdSupplierEntity.suppNr)
         filtertedSupp.foreach( ele=> {
           var moq = moqTextBox.getDefaultModelObjectAsString().toString().replace(',', '.')
           if (RootApp.sqsBoxCap(mainPage.selFLEnty.puar.toInt).equalsIgnoreCase("1") && (artEle.cbb==1) && (artEle.isKg==true) && (isMultiple == true)){
             val ordQty = getRounded2MOQ(ele.ordQtytemp*moq.toFloat,moq.toFloat,isMultiple)
             ele.ordQty = ordQty
           }
           if(isMultiple==false){
             if(ele.ordQty<=moq.toFloat && ele.ordQty>0){
             val ordQty = moq.toFloat
             ele.ordQty = ordQty
             }
             if(ele.ordQty>moq.toFloat && ele.ordQty>0){
             val ordQty = ele.ordQty
             ele.ordQty = ordQty
             }
           }
           else{
           val ordQty = getRounded2MOQ(ele.ordQty,moq.toFloat,isMultiple)
           ele.ordQty = ordQty
           }
          // if(ele.ordQty>0f){
            log.info("sabithaaaa")
//           if(stkOrdSupplierEntity.moq == 0f){
//             //log.info("moqqq"+stkOrdSupplierEntity.moq)
//             mainPage.btnPanel.setSaveBtnStatus(false, target)
//           }else if(oldMoq.equals(moq)){
//             
//              //mainPage.btnPanel.setSaveBtnStatus(false, target)
//             }else{
               log.info("someone"+oldMoq+" "+moq.toFloat)
               artEle.suppEntities.foreach(sup=>{
                 if(sup.suppNr == stkOrdSupplierEntity.suppNr)
                 {
                    log.info("sabithaaaa1")
                   sup.isSUpMoqModified =true
                   
                 }
               })
               if((moq.toFloat != 0f) && (oldMoq!=moq.toFloat) && (ele.ordQty >0f)){
              mainPage.btnPanel.setSaveBtnStatus(true, target)}
            //  }
//          // }
        })

          })
          })
          val viewID = mainPage.repeatingViewMap.get((artEle.artNr,artEle.varNr,artEle.gebiNr)).get
          println("***********************" + viewID)
         // val childRv = mainPage.stoPanelRV.get(repeatingViewId)
          val childRv1 = mainPage.stoPanelRV.get(viewID)

          //target.add(childRv)
          target.add(childRv1)

      
     // target.add(moqTextBox)
    }
    
  })
  
  /*UFM-457: BUBP permanent Maintenance*/
  var bubpTextBox = new MSRichCurrTextField("mmsBubp", VarModel(stkOrdSupplierEntity.getSupBubp.toFloat, stkOrdSupplierEntity.setSupBubp_=), 4)
  bubpTextBox.add(new AttributeModifier("tabindex", tabIndexForSupplierBbup + ""))
  add(bubpTextBox)

  bubpTextBox.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onError(target: AjaxRequestTarget, rte: RuntimeException) = {
      bubpTextBox.setDefaultModelObject(stkOrdSupplierEntity.getSupBubp.toString.replace('.', separator))
      target.add(bubpTextBox)
    }
    bubpTextBox.add(new CurrencyPatternFieldValidator())
    bubpTextBox.add(new AjaxEventBehavior("onBlur") {
      def onEvent(target: AjaxRequestTarget) {
        target.getPage().visitChildren(classOf[FeedbackPanel], new IVisitor[FeedbackPanel, Void]() {
          override def component(component: FeedbackPanel, visit: IVisit[Void]) {
            if (component.isVisibleInHierarchy() && component.anyMessage()) {
              target.appendJavaScript("$('input[tabindex=" + (tabIndexForSupplierBbup - 1) + "]').select()")
              target.add(component);
            }
          }
        })
      }
    })
    override def onUpdate(target: AjaxRequestTarget) {
      mainPage.removeMsg(target)
      if (RootApp.priceDevPercBuyers.toFloat > 0 && (stkOrdSupplierEntity.getSupBubp != 0.0 && (stkOrdSupplierEntity.getSupBubp != stkOrdSupplierEntity.getOldSupBubp))) {
        stkOrdSupplierEntity.isSupBubpModified = true
        mainPage.hmArtList.foreach({ art =>
          art._2.foreach { supEnty => supEnty.isArtModified = true }
        })
        var devPer = UFMUtils.getDeviationPercentage(stkOrdSupplierEntity.getOldSupBubp.toFloat, stkOrdSupplierEntity.getSupBubp.toFloat)
        if (devPer > RootApp.priceDevPercBuyers.toFloat) target.appendJavaScript("if(!confirm( ' " + mainPage.getKeyValue("price_deviation", HashMap("precentage" -> RootApp.priceDevPercBuyers)) + "'  )){return $('input[tabindex=" + (tabIndexForSupplierBbup - 1) + "]').select();}")
        if(stkOrdSupplierEntity.getBUBPPerm)mainPage.btnPanel.setSaveBtnStatus(true, target)
      } else {
        stkOrdSupplierEntity.setSupBubp_=(stkOrdSupplierEntity.getOldSupBubp)
      }
      target.add(bubpTextBox)
    }
  })

  var cbBUBPPerm = MSAjaxCheckBox("BUBPPerm", VarModel(stkOrdSupplierEntity.getBUBPPerm, stkOrdSupplierEntity.setBUBPPerm_=), (target: AjaxRequestTarget) => { stkOrdSupplierEntity.setBUBPPerm_=(stkOrdSupplierEntity.getBUBPPerm) })(MSCompSettings(() => true, () => (stkOrdSupplierEntity.getBUBPToCB)))
  cbBUBPPerm.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      stkOrdSupplierEntity.setBUBPPerm_=(stkOrdSupplierEntity.getBUBPPerm)
    }
  })
  add(cbBUBPPerm)

} // End of StockOrderSupplierRow