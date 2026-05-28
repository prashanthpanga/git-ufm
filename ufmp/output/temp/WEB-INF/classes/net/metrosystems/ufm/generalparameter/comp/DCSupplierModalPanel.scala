package net.metrosystems.ufm.generalparameter.comp

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxButton
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.AttributeModifier
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.validation.validator.PatternValidator
import org.apache.wicket.validation.validator.StringValidator
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.spring.injection.annot.SpringBean
import net.metrosystems.ufm.generalparameter.service.DCSupplierService
import net.metrosystems.ufm.mms.service.MMSStoreService
import net.metrosystems.ufm.generalparameter.web.DCSupplierWeb
import net.metrosystems.ufm.generalparameter.domain.DCSupplier
import net.metrosystems.ufm.generalparameter.comp.validators._
import net.metrosystems.ufm.generalparameter.validators.DcPanelStoreNumberValidator
import org.apache.wicket.validation.validator.RangeValidator
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import net.metrosystems.base.web.component.button.MSAjaxButton
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.model.VarModel

/**
 * This panel is used to add/edit dc suppliers in parameters screen
 *
 */

class DCSupplierModalPanel(id: String, window: MSModalWindow,
  parent: DCSupplierTabPanel, editMode: Boolean) extends MSFilterPanel(id, window) {

  def selectedDCSupplier: DCSupplierWeb = parent.selectedDCSupplier
  @SpringBean
  var dcSupplierService: DCSupplierService = _
  @SpringBean
  var mmsStoreService: MMSStoreService = _

  val form = new Form("form")
  add(form)

  def converter(s: String) = {
    
   
    if (Option(s) != None) Option(s.toLong) else None
  }

  val editSupplierNumberModel: VarModel[String] = VarModel(selectedDCSupplier._supplierNumber, selectedDCSupplier._supplierNumber_=, converter)
  val editStoreNumberModel: VarModel[String] = VarModel(selectedDCSupplier._storeNumber, selectedDCSupplier._storeNumber_=, converter)

  val addSupplierNumberModel: VarModel[String] = VarModel(selectedDCSupplier.supplierNumber.toString)

  val storeNameModel: VarModel[String] = VarModel(selectedDCSupplier.storeName, selectedDCSupplier.storeName_)
  
  var enableStastoMdls = MSCheckBox("aggregateStasCheck", VarModel(selectedDCSupplier.aggregateStas, selectedDCSupplier.aggregateStas_=),
  form)(MSCompSettings(()=>selectedDCSupplier.aggregateStas != null , ()=>true))
  
  var enableStasCheck = MSCheckBox("stascheck", VarModel(selectedDCSupplier.stasBc, selectedDCSupplier.stasBc_=),
  form)(MSCompSettings(()=>selectedDCSupplier.aggregateStas != null , ()=>true))

  //add new DC -> editSupplierNumberModel otherwise addSupplierNumberModel
  var dcNumberTextField: MSRichGenTextField[String] = new MSRichGenTextField("dcNumber", if (!editMode) editSupplierNumberModel else addSupplierNumberModel)
  dcNumberTextField.setOutputMarkupId(true)
  if (editMode) {
    dcNumberTextField.add(new AttributeModifier("disabled", "true"))
    dcNumberTextField.setEnabled(false)
  } else {
    dcNumberTextField.add(new PatternValidator("[0-9]+"))
    dcNumberTextField.add(new SupplierNumberMaxLengthValidator)
    dcNumberTextField.add(new DCPanelSupplierNumberValidator())
    dcNumberTextField.add(new DCModalPanelSupplierNumberInMMSValidator())
    dcNumberTextField.setEnabled(true)
  }

  form.add(dcNumberTextField)

  var dcStoreNumberTextField: MSRichGenTextField[String] = new MSRichGenTextField("dcStoreNumber", editStoreNumberModel)
  dcStoreNumberTextField.add(new DcPanelStoreNumberValidator)
  dcStoreNumberTextField.setEnabled(true)
  form.add(dcStoreNumberTextField)

  var dcStoreNameTextField: MSRichGenTextField[String] = new MSRichGenTextField("dcStoreName", storeNameModel)
  dcStoreNameTextField.setEnabled(false)
  form add dcStoreNameTextField
  
  var dcClosesOnSatDay = MSCheckBox("closesOnSatday", VarModel(selectedDCSupplier.dcSatday,selectedDCSupplier.dcSatday_=))
  dcClosesOnSatDay.setEnabled(true)
  form add dcClosesOnSatDay
  
    var dcClosesOnSunDay = MSCheckBox("closesOnSunday", VarModel(selectedDCSupplier.dcSunday,selectedDCSupplier.dcSunday_=))
  dcClosesOnSunDay.setEnabled(true)
  form add dcClosesOnSunDay
  
    var dcClosesOnHoliDay = MSCheckBox("closesOnHoliday", VarModel(selectedDCSupplier.dcHoliday,selectedDCSupplier.dcHoliday_=))
  dcClosesOnHoliDay.setEnabled(true)
  form add dcClosesOnHoliDay
 
  var searchSupplierButton = MSAjaxButton("searchSupplierButton",
    (target: AjaxRequestTarget, form: Form[_]) => {
      onSearchSupplier(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {});

  searchSupplierButton.setEnabled(!editMode)

  form add searchSupplierButton

  var searchStoreButton = MSAjaxButton("searchStoreButton",
    (target: AjaxRequestTarget, form: Form[_]) => {
      onSearchStore(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {});

  searchStoreButton.setEnabled(true)

  form add searchStoreButton

  var dcNameTextField: MSRichGenTextField[String] = new MSRichGenTextField("dcName", VarModel(selectedDCSupplier.supplierName, selectedDCSupplier.supplierName_))
  dcNameTextField.setOutputMarkupId(true)

  dcNameTextField.add(new StringValidator(0, DCSupplier.DC_NAME_MAX_LENGTH))
  dcNameTextField.setEnabled(true)

  form.add(dcNameTextField)

  /**
   * To respond OK button
   * ;
   */
  var okButton = MSAjaxSubmitLink("ok", form,
      (target: AjaxRequestTarget, form: Form[_]) => {
      log.debug("Selected DC Supplier" + selectedDCSupplier)
      //validate empty  content - TODO move this to proper wicket validation
      if ((selectedDCSupplier._supplierName.isEmpty) || (selectedDCSupplier._supplierNumber.isEmpty)) {
        if (selectedDCSupplier._supplierName.isEmpty) {
          log.debug("Empty supplierName")
          val key = "masterData.generalParameter.dcTab.editDc.validator.dcNameMustNotBeEmpty"
          parent.generalParameterTab.showError(key, target)
        }
        if (selectedDCSupplier._supplierNumber.isEmpty) {
          log.debug("Empty DC Supplier")
          val key = "masterData.generalParameter.dcTab.editDc.validator.dcNumberMustNotBeEmpty";
          parent.generalParameterTab.showError(key, target)
        }
      } else {
        onExecute(target)
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {});
  
  form.add(okButton)

  def onExecute = (target: AjaxRequestTarget) => {

    try {
      if (!editMode) {
        if (parent.addNewDC(target)) {
          target.add(getPage())
          window.close(target)
        }
      } else {
        if (parent.editDC(target)) {
          target.add(getPage())
          window.close(target)
        }
      }
    } catch {
      case e: Throwable => ("",e)
    }
  }

  def onSearchSupplier = (target: AjaxRequestTarget) => {
    try {

      selectedDCSupplier._supplierName = dcSupplierService.getSupplierName(selectedDCSupplier.supplierNumber)
      target.add(dcNameTextField)

    } catch {
      case e: Throwable => ("",e)
    }
  }
  def onSearchStore = (target: AjaxRequestTarget) => {
    try {

      val mmsStoreOption = mmsStoreService.findStoreById(selectedDCSupplier.storeNumber)
      if (mmsStoreOption != None) { selectedDCSupplier._storeName = mmsStoreOption.get.storeName }
      target.add(dcStoreNameTextField)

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
    target.add(getPage())
    window.close(target)
  }

  window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {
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