package net.metrosystems.ufm.totalOrderAmount

import java.text.SimpleDateFormat
import java.util.Date
import scala.collection.JavaConversions._
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.{AjaxFormComponentUpdatingBehavior, AjaxFormValidatingBehavior}
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.markup.html.form.{IChoiceRenderer, DropDownChoice, _}
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.{MSRichDateTextField, MSRichGenTextField}
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.EksgVo
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import scala.collection.mutable.ListBuffer

/**
 * MBO:
 * This panel is shown as content of modalWindow in TotalOrderAmountScreen
 * User will give his input and on clicking OK the TotalOrderAmount will be reloaded with new Data,
 * wich is sent via PageParameters
 *
 */
class TotalOrderAmountFilterPanel(id: String, modal: MSModalWindow, submitParameters: PageParameters, ms:TotalOrderAmount)
  extends MSFilterPanel(id, modal) {
  
  val session = getSession().asInstanceOf[RootSession]   
  //val dateFormat = DateFormat.getDateInstance(DateFormat.MEDIUM, getSession.getLocale()).asInstanceOf[SimpleDateFormat]
  val dateFormat = session.dateFormat
  log.debug("dateFormat: " + dateFormat.toPattern())

  val oneDay: Long = (1000.0 * 60 * 60 * 24).toLong
  val form = new Form("form")

  //  val lSuppl = "Lieferant:"
  //  val lOrderDate = "BestellTag:"
  //  val lDeliveryDate = "LieferTag:"

 //  var eksgList = session.getAllEksg //new TotalOrderAmountGlue().loadAll()
  
     var puarList: ListBuffer[String] = ListBuffer()
  setpuarList()
  def setpuarList() = {
//    val z = ms.screenPuarList.get("totalorderamount").get.map(_.toInt)
//    val r = session.getAllEksg.map(assortment => assortment.eksg.toString)
    val puars = ms.screenPuarList.get("totalorderamount") match {
      case Some(x) => session.getAllEksg.map(assortment => assortment.eksg.toString()).distinct.intersect(ms.screenPuarList.get("totalorderamount").get)
      case None    => session.getAllEksg.map(assortment => assortment.eksg.toString())
    }
   puarList.appendAll(puars.distinct) 
   
  }
  var eksgList: ListBuffer[EksgVo]=  ListBuffer() 

 if(puarList.size > 0)  eksgList = puarList.map(ele => EksgVo(ele.toInt))
 

  var varEKSG = new EksgVo(submitParameters.getValues("eksg").head.toInt)
  var varSupplier = submitParameters.getValues("supplier").head.toString

  var orderDateVar = {
    submitParameters.get("orderday").toString match {
      case s: String if s.size > 0 => dateFormat.parse(s)
      case "" => null
      case _ => new Date // should not happen
    }
  }

  var deliveryDayFromVar = dateFormat.parse(submitParameters.getValues("deliveryfrom").head.toString)
  var deliveryDayUntilVar = dateFormat.parse(submitParameters.getValues("deliveryuntil").head.toString)

  add(form)

  // conversion  
  val eksg = new DropDownChoice("puarCombo", VarModel(varEKSG, varEKSG_=), eksgList,
    new IChoiceRenderer[EksgVo] {
      override def getDisplayValue(elem: EksgVo) = elem.eksg.asInstanceOf[AnyRef]
      override def getIdValue(elem: EksgVo, index: Int) = elem.eksg.toString
    })
  eksg.setOutputMarkupId(true)
  f7FocusComp = eksg
//  eksg.add(new FocusBehavior())
//  eksg.add(new AttributeAppender("class", new Model("f7focus"), ""))
  form.add(eksg)
  eksg.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })

  var supplier = MSRichGenTextField("supplierField", VarModel(this.varSupplier, this.varSupplier_=))
  supplier.setOutputMarkupId(true)
  supplier.add(new PatternValidator("[0-9,; ]+"))

  form.add(supplier)

  val orderDate = new MSRichDateTextField("orderDate", VarModel(orderDateVar, orderDateVar_= _))
  orderDate.setOutputMarkupId(true)

  form.add(orderDate)

  val deliveryDateFrom = new MSRichDateTextField("deliveryDateFrom", VarModel(deliveryDayFromVar, deliveryDayFromVar_= _))
  deliveryDateFrom.setOutputMarkupId(true)
  deliveryDateFrom.setRequired(true)
  form.add(deliveryDateFrom)

  val deliveryDateUntil = new MSRichDateTextField("deliveryDateUntil", VarModel(deliveryDayUntilVar, deliveryDayUntilVar_= _))
  deliveryDateUntil.setOutputMarkupId(true)
  form.add(deliveryDateUntil)

  orderDate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (orderDateVar != null) {
        if (orderDateVar.getTime > deliveryDayFromVar.getTime) {
          deliveryDayFromVar = new Date(orderDateVar.getTime + oneDay)
          target.add(deliveryDateFrom)
          deliveryDayUntilVar = new Date(orderDateVar.getTime + oneDay)
          target.add(deliveryDateUntil)
        }
      }
    }
  })

  deliveryDateFrom.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (deliveryDayUntilVar != null) {
        if (deliveryDayUntilVar.getTime < deliveryDayFromVar.getTime) {
          deliveryDayUntilVar = deliveryDayFromVar
          target.add(deliveryDateUntil)
        }
      }
      if (orderDateVar != null) {
        if (orderDateVar.getTime > deliveryDayFromVar.getTime) {
          orderDateVar = new Date(deliveryDayFromVar.getTime - oneDay)
          target.add(orderDate)
        }
      }
    }

  })

  deliveryDateUntil.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (deliveryDayUntilVar != null) {
        if (deliveryDayUntilVar.getTime < deliveryDayFromVar.getTime) {
          deliveryDayFromVar = deliveryDayUntilVar
          target.add(deliveryDateFrom)
        }
      }
      if (orderDateVar != null) {
        if (orderDateVar.getTime > deliveryDayFromVar.getTime) {
          orderDateVar = new Date(deliveryDayFromVar.getTime - oneDay)
          target.add(orderDate)
        }
      }
    }
  })

  /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onkeyup");

  /**
   * ***********************************************
   *  *****  Start Reloading
   *  ***********************************************
   */
  
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
   (target:AjaxRequestTarget, form: Form[_]) => {
      onExecute(target)
    },
   (target:AjaxRequestTarget, form: Form[_]) => {})

  form.add(okSubmitLink)

  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)     
    })

  form.add(lnk)
  
  def onExecute= (target:AjaxRequestTarget)=>{
    log.trace("called onExecute")
    // if F8 shall be limited to execute only when modal is shown ...
    if(modal.isShown()){
      log.debug("called F8 with modal ...")
      val submitParameters = new PageParameters()
      if(varEKSG != null && varEKSG.eksg != 0){
      submitParameters.set("eksg", varEKSG.eksg.toString)
      if (varSupplier != null && varSupplier != "") {
        var suppliers = varSupplier.trim.replace(';', ',')
        suppliers = suppliers.trim.replace(" ",",")
        submitParameters.set("supplier",suppliers)
      } else {
        submitParameters.set("supplier", "")
      }
      submitParameters.set("test", "test_val")
      if (orderDateVar != null) {
        submitParameters.set("orderday", dateFormat format orderDateVar toString)
      } else {
        submitParameters.set("orderday", "")
      }

      // deliveryDayFromVar cannot be null - it has setRequired(true), however, the deliveryDayUntilVar can be null, 
      // in that case the deliveryDayUntilVar will get the deliveryDayFromVar value  
      val tempDelDayFrom = (dateFormat format deliveryDayFromVar toString);
      submitParameters.set("deliveryfrom", tempDelDayFrom)
      if (deliveryDayUntilVar != null) {
        submitParameters.set("deliveryuntil", dateFormat format deliveryDayUntilVar toString)
      } else {
        submitParameters.set("deliveryuntil", tempDelDayFrom)
      }

      log.debug("submitparameter TOAFP: " + submitParameters)

      setResponsePage(classOf[TotalOrderAmount], submitParameters)
      //      val url = urlFor(classOf[TotalOrderAmount], submitParameters)
      //      target.appendJavaScript("window.location='" + url + "';");
      } else ms.showErrorMsg(ms.getKeyVal("reqPuar"), target)
    }else{
      log.debug("called F8, but no modal.shown ...")
    }
  }
  
  def onAbort = (target:AjaxRequestTarget) => {
	  log.trace("...called onAbort")
	  target.add(getPage())
	  modal.close(target)
  }
}
