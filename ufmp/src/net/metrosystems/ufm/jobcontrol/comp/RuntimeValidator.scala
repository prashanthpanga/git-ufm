package net.metrosystems.ufm.jobcontrol.comp
import org.apache.wicket.validation.IValidatable
import org.apache.wicket.validation.validator.AbstractValidator

class RuntimeValidator extends AbstractValidator[String]  {
  protected  def onValidate(validatable: IValidatable[String]): Unit = {
    // checks if the given String is a time between 00:00:00 and 23:59:59 
    val regex = "([0-2][0-3]|[0-1][0-9]):[0-5][0-9]:[0-5][0-9]"
    if (!(validatable.getValue().matches(regex))) error(validatable,"RuntimeValidator_noValidRuntime")   

  }
}