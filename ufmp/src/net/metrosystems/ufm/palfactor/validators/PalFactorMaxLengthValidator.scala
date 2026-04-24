package net.metrosystems.ufm.palfactor.validators

import org.apache.wicket.validation.IValidator
import net.metrosystems.ufm.palfactor.entity.PalFactorEntity
import org.apache.wicket.validation.IValidatable
import org.apache.wicket.validation.ValidationError

class PalFactorMaxLengthValidator  extends IValidator[String] {

  def validate(model: IValidatable[String]) = {
    if (model.getValue().length() > 19) {
      var err = new ValidationError()
      err.addMessageKey("masterData.generalParameter.dcTab.editDC.validator.supplierNumberTooLong")
      err.setVariable("supplierNumberMaxLength", 19)
      model.error(err)
    } 
  }

}