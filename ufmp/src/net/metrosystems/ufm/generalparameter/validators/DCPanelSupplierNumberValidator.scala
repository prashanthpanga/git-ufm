package net.metrosystems.ufm.generalparameter.comp.validators

import org.apache.wicket.injection.Injector
import org.apache.wicket.spring.injection.annot.SpringBean
import org.apache.wicket.validation.IValidatable
import org.apache.wicket.validation.IValidator
import org.apache.wicket.validation.ValidationError
import org.springframework.stereotype.Service
import net.metrosystems.ufm.generalparameter.service.DCSupplierService
import net.metrosystems.ufm.generalparameter.domain.DCSupplier

/**
 * Validates if the supplier number is already used for an existing DC
 */
class DCPanelSupplierNumberValidator extends IValidator[String] {
  @SpringBean
 var dcSupplierService:DCSupplierService=_

  def validate(model: IValidatable[String]) = {
     if (dcSupplierService.isSupplierReferredByExistingDC(model.getValue().toLong)) {
      var err = new ValidationError()
      err.addMessageKey("masterData.generalParameter.dcTab.editDc.validator.supplierAlreadyUsed")
      err.setVariable("supplierId", model.getValue())
      model.error(err)
    }
  }
  
    
  //Spring injection only works for pages in Wicket
    Injector.get().inject(this)
  
  
}