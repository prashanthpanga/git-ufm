package net.metrosystems.ufm.generalparameter.comp.validators

import net.metrosystems.ufm.generalparameter.service.DCSupplierService
import org.apache.wicket.validation.ValidationError
import org.apache.wicket.validation.IValidator
import org.apache.wicket.validation.IValidatable
import net.metrosystems.ufm.generalparameter.comp.DCSupplierModalPanel
import net.metrosystems.ufm.generalparameter.service.DCSupplierService
import org.apache.wicket.spring.injection.annot.SpringBean
import net.metrosystems.ufm.generalparameter.service.DCSupplierService
import org.springframework.beans.factory.annotation.Autowire
import net.metrosystems.ufm.generalparameter.service.DCSupplierService
import net.metrosystems.ufm.generalparameter.service.DCSupplierService
import org.springframework.beans.factory.annotation.Autowired
import org.apache.wicket.injection.Injector
import net.metrosystems.ufm.generalparameter.domain.DCSupplier

class DCModalPanelSupplierNumberInMMSValidator extends IValidator[String] {

  @SpringBean
  var  dcSupplierService:DCSupplierService=_
  
  def validate(model: IValidatable[String]) = {

    if (dcSupplierService.getSupplierName(model.getValue().toLong) == None) {
      //the user input has to be checked on submit .. maybe he/she misspelled after the search
      var err = new ValidationError()
      err.addMessageKey("masterData.generalParameter.dcTab.editDC.validator.supplierNumberIncorrect")
      err.setVariable("supplierId", model.getValue())
      model.error(err)
    }

  }
  
  //Spring injection only works for pages in Wicket
    Injector.get().inject(this)

}