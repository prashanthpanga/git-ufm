package net.metrosystems.ufm.supplierassignment.comp

import org.apache.wicket.validation.validator.AbstractValidator
import org.apache.wicket.validation.IValidatable
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import org.apache.wicket.ajax.AjaxRequestTarget

class ArticleNoFilterValidator () extends AbstractValidator[String]  {
  
  protected  def onValidate(validatable: IValidatable[String]): Unit = {
    // checks: 
    // if the given String contains either <=, >=, <, >, or = in the beginning
    // or contains an % at the beginning and/or end
    // or contains of numbers separated by ;
    val regex = "[<;>;%]?=?[\\d+\\;?[:blank:]?]+%?"
    if (!(validatable.getValue().matches(regex))) {
      log.info("Validation Error!")
      error(validatable,"ArticleNoFilterValidator_articleNumberWrong")
    }
  }
}