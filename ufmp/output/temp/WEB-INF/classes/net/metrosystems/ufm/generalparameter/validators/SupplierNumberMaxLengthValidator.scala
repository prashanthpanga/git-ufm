package net.metrosystems.ufm.generalparameter.comp.validators

import org.apache.wicket.validation.ValidationError
import org.apache.wicket.validation.IValidator
import org.apache.wicket.validation.IValidatable
import net.metrosystems.ufm.generalparameter.domain.DCSupplier

class SupplierNumberMaxLengthValidator  extends IValidator[String] {

  def validate(model: IValidatable[String]) = {
    if (model.getValue().length() >DCSupplier.DC_NUMBER_MAX_LENGTH) {
      var err = new ValidationError()
      err.addMessageKey("masterData.generalParameter.dcTab.editDC.validator.supplierNumberTooLong")
      err.setVariable("supplierNumberMaxLength", DCSupplier.DC_NUMBER_MAX_LENGTH)
      model.error(err)
    } 
  }

}