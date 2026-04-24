package net.metrosystems.ufm.generalparameter.comp

import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.ufm.generalparameter.entity.VTOSuppResultEntity
import net.metrosystems.ufm.generalparameter.entity.DeliveryDayDCSupEntity
import net.metrosystems.ufm.generalparameter.GeneralParameter
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.ufm.generalparameter.comp.validators.SupplierNumberMaxLengthValidator
import net.metrosystems.ufm.generalparameter.comp.validators.DCPanelSupplierNumberValidator
import org.apache.wicket.validation.validator.StringValidator
import net.metrosystems.base.web.component.button.MSAjaxButton
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.util.UFMLogger.log

class DelDayDcSuppModalPanel(id: String, window: MSModalWindow,
  parent: DeliveryDayDCSupTabPanel, gen:GeneralParameter) extends MSFilterPanel(id, window) {
  
   var selDcEnty: DeliveryDayDCSupEntity = null
   var dcList = parent.dcMD
   
   val form = new Form("form")
  add(form)

  def converter(s: String) = {
    
   
    if (Option(s) != None) Option(s.toLong) else None
  }
   
   
    var OrdDcNumberTextField: MSRichGenTextField[String] = new MSRichGenTextField("OrddcNumber", VarModel(parent.newOrdDcNum, parent.newOrdDcNum_=))
    OrdDcNumberTextField.setOutputMarkupId(true) 
    OrdDcNumberTextField.add(new PatternValidator("[0-9]+"))
    OrdDcNumberTextField.add(new SupplierNumberMaxLengthValidator)
    OrdDcNumberTextField.setEnabled(true)
     form.add(OrdDcNumberTextField)
     
     var OrdDcNameTextField: MSRichGenTextField[String] = new MSRichGenTextField("orddcName", VarModel(parent.newOrdDcName, parent.newOrdDcName_=))
     OrdDcNameTextField.setOutputMarkupId(true)
     OrdDcNameTextField.add(new StringValidator(0, parent.addDelDayDCSupEntity.DC_NAME_MAX_LENGTH))
     OrdDcNameTextField.setEnabled(true)
     form.add(OrdDcNameTextField)
     
      var OrdDelDayDcNumberTextField: MSRichGenTextField[String] = new MSRichGenTextField("delDaydcNumber", VarModel(parent.newDelDayDcNum, parent.newDelDayDcNum_=))
    OrdDelDayDcNumberTextField.setOutputMarkupId(true) 
    OrdDelDayDcNumberTextField.add(new PatternValidator("[0-9]+"))
    OrdDelDayDcNumberTextField.add(new SupplierNumberMaxLengthValidator)
    OrdDelDayDcNumberTextField.setEnabled(true)
     form.add(OrdDelDayDcNumberTextField)
     
     var OrdDelDayDcNameTextField: MSRichGenTextField[String] = new MSRichGenTextField("DelDaydcName", VarModel(parent.newDelDayDcName, parent.newDelDayDcName_=))
     OrdDelDayDcNameTextField.setOutputMarkupId(true)
     OrdDelDayDcNameTextField.add(new StringValidator(0, parent.addDelDayDCSupEntity.DC_NAME_MAX_LENGTH))
     OrdDelDayDcNameTextField.setEnabled(true)
      form.add(OrdDelDayDcNameTextField)
     
     
     var supplierNum = MSRichGenTextField("commSupNumber", VarModel(parent.newCommSuppNum, parent.newCommSuppNum_=))
  supplierNum.setOutputMarkupId(true)
  supplierNum.add(new PatternValidator("[0-9,; ]+"))
  form.add(supplierNum)
  //f7FocusComp = vtoSupplierTxt

  var supplierName = MSRichGenTextField[String]("commSuppName", VarModel(parent.newCommSuppName, parent.newCommSuppName_=), form)
  supplierName.setOutputMarkupId(true)
  
  var searchOrdDcButton = MSAjaxButton("searchOrdDcButton",
    (target: AjaxRequestTarget, form: Form[_]) => {
      onSearchOrderDc(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {});
  searchOrdDcButton.setEnabled(true)
  form add searchOrdDcButton
  
   var searchDeldayDcButton = MSAjaxButton("searchDelDayDcButton",
    (target: AjaxRequestTarget, form: Form[_]) => {
      onSearchDelDayDc(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {});
  searchDeldayDcButton.setEnabled(true)
  form add searchDeldayDcButton
  
  
  var searchSuppButton = MSAjaxButton("searchSupplierButton",
    (target: AjaxRequestTarget, form: Form[_]) => {
      onSearchSuppler(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {});
  searchSuppButton.setEnabled(true)
  form add searchSuppButton
  
  
  def onSearchOrderDc = (target: AjaxRequestTarget) => {
    try {
      
     var flag = false 
     if(dcList.size > 0){       
       dcList.foreach(eleDC => {
    if(eleDC._2.dcNr == parent.newOrdDcNum.toInt){
      parent.newOrdDcName = eleDC._2.dcName
      flag = true 
    }
  }) }else{
    gen.showInfo("noMDDCList", target)
  }
     if(!flag){
       parent.newOrdDcName = ""
       gen.showInfo("noDcData", target)
     }
    target.add(OrdDcNameTextField)

    } catch {
      case e: Throwable => ("",e)
    }
  }
  
    def onSearchDelDayDc = (target: AjaxRequestTarget) => {
    try {
      var flag = false 
     if(dcList.size > 0){     
       dcList.foreach(eleDC => {
    if(eleDC._2.dcNr == parent.newDelDayDcNum.toInt) {
      parent.newDelDayDcName = eleDC._2.dcName
      flag = true 
    }
  }) }else {
    gen.showInfo("noMDDCList", target)
  }
       if(!flag){
       parent.newDelDayDcName = ""
       gen.showInfo("noDcData", target)
     }    
    target.add(OrdDelDayDcNameTextField)

    } catch {
      case e: Throwable => ("",e)
    }
  }
    
   def onSearchSuppler = (target: AjaxRequestTarget) => {
    try {
      
    var suppName = parent.delDayDcGlue.getSupplierSearch(parent.newCommSuppNum.toInt)
    if(!suppName.isEmpty() && !suppName.trim().equals("")){
      parent.newCommSuppName = suppName
    }else {
      parent.newCommSuppName = "" 
      gen.showInfo("noSupCriteria", target)
    }
    target.add(supplierName)

    } catch {
      case e: Throwable => ("",e)
    }
  }  


     
  /**
   * To respond OK button
   * ;
   */
  var okButton = MSAjaxSubmitLink("ok", form,
      (target: AjaxRequestTarget, form: Form[_]) => {
      if ((parent.newOrdDcNum == null || parent.newOrdDcName == null ) || (parent.newDelDayDcNum == null || parent.newDelDayDcName == null)|| (parent.newCommSuppNum == null  || parent.newCommSuppName == null) ) {
        if (( parent.newOrdDcName == null || parent.newOrdDcNum == null  )|| (parent.newOrdDcName.isEmpty() || parent.newOrdDcNum.isEmpty() )) {
          log.debug("Empty Order DC/ Order DC Name   ")
          val key = "orderDcMustNotBeEmpty"
          parent.generalParameterTab.showError(key, target)
        }
        if ((parent.newDelDayDcName == null || parent.newDelDayDcNum == null) || (parent.newDelDayDcName.isEmpty() || parent.newDelDayDcNum.isEmpty())) {
          log.debug("Empty Delivery Dc / Delivery Dc Name")
          val key = "deliveryDcMustNotBeEmpty";
          parent.generalParameterTab.showError(key, target)
        }
        if((parent.newCommSuppName == null || parent.newCommSuppNum == null )|| (parent.newCommSuppName.isEmpty() || parent.newCommSuppNum.isEmpty() )){
          log.debug("Empty Commerical supplier ")
          val key = "supplierMustNotBeEmpty";
          parent.generalParameterTab.showError(key, target)
        }        
      } else {     
          val ordDcFalg = if(parent.dcMD.filter{el =>el._2.dcNr == parent.newOrdDcNum.toInt && el._2.dcName == parent.newOrdDcName}.size > 0)true else false 
          val deliveryDcFalg = if(parent.dcMD.filter{el =>el._2.dcNr == parent.newDelDayDcNum.toInt && el._2.dcName == parent.newDelDayDcName}.size > 0)true else false
          val supplierFlag = parent.delDayDcGlue.supplierRecordExits(parent.newCommSuppNum.toInt,parent.newCommSuppName )
        if(ordDcFalg == false || deliveryDcFalg == false || supplierFlag == false ){
          if(ordDcFalg == false){
          log.debug("inValid order DC Record ")
          val key = "orderDcMisMatch";
          parent.generalParameterTab.showError(key, target) }
          if(deliveryDcFalg == false){
          log.debug("inValid Delivery DC Record ")
          val key = "DeliveryDcMisMatch";
          parent.generalParameterTab.showError(key, target) }
          if(supplierFlag == false){
          log.debug("inValid Spplier  Record ")
          val key = "supplierMisMatch";
          parent.generalParameterTab.showError(key, target)
          }          
        }else {
           onExecute(target)
        }
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {});
  
  form.add(okButton)
  
   def onExecute = (target: AjaxRequestTarget) => {

    try {   
        if (parent.addNewDC(target)) {
          target.add(getPage())
          window.close(target)
        }    
    } catch {
      case e: Throwable => ("",e)
    }
  }
   
   /**
   * To respond cancel button
   */

  MSAjaxLink("cancel",
    (target: AjaxRequestTarget)=> { onAbort(target) },
    (target: AjaxRequestTarget)=> { onAbort(target) },
    form )   

  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    parent.resetParameters
    target.add(getPage())
    window.close(target)
  }

  window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {
      parent.resetParameters
      target.add(getPage())
      true
    }
  })
  
   

  /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
     
     
     
}