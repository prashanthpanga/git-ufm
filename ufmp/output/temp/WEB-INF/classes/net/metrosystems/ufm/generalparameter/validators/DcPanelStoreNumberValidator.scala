package net.metrosystems.ufm.generalparameter.validators

import org.apache.wicket.injection.Injector
import org.apache.wicket.spring.injection.annot.SpringBean
import org.apache.wicket.validation.IValidatable
import org.apache.wicket.validation.IValidator
import org.apache.wicket.validation.ValidationError
import net.metrosystems.ufm.generalparameter.service.DCSupplierService
import net.metrosystems.ufm.mms.service.MMSStoreService
import org.springframework.util.StringUtils

class DcPanelStoreNumberValidator extends IValidator[String] {
  @SpringBean
  var dcSupplierService: DCSupplierService = _
  @SpringBean
  var mmsStoreService: MMSStoreService = _

  def validate(model: IValidatable[String]) = {
    //verify that if a number is entered it belongs to a legitimate Store
    if (!StringUtils.isEmpty(model.getValue())) {
      try {
        val storeId = model.getValue().toLong

        val mmsStore = mmsStoreService.findStoreById(storeId)
        if (mmsStore == None) {
          var err = new ValidationError()
          err.addMessageKey("masterData.generalParameter.dcTab.editDC.validator.storeNumberIncorrect")
          err.setVariable("storeId", model.getValue())
          model.error(err)
        }
      } catch {
        case nfe: NumberFormatException => {
          var err = new ValidationError()
          err.addMessageKey("masterData.generalParameter.dcTab.editDC.validator.storeNumberIncorrect")
          err.setVariable("storeId", model.getValue())
          model.error(err)
        }
      }

    }
  }

  //Spring injection only works for pages in Wicket
  Injector.get().inject(this)

}