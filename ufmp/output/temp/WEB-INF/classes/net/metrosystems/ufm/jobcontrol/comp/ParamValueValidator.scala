package net.metrosystems.ufm.jobcontrol.comp

import org.apache.wicket.validation.IValidatable
import org.apache.wicket.validation.validator.AbstractValidator
import java.util.Date
import net.metrosystems.base.util.DateUtil

class ParamValueValidator(var paramType: String) extends AbstractValidator[String] {

  protected  def onValidate(validatable: IValidatable[String]): Unit = { 
    try {
      paramType match {
        case "N" => val testNumber : Integer = validatable.getValue().toInt
        case "C" => validatable.getValue() 
        case "D" => val testDate : Date = DateUtil.getDate(validatable.getValue())    
        case _ => 
      }
    } catch {
      case e:Throwable => {error(validatable, paramType match {
        case "N" => "ParamValueValidator_number"
        case "C" => "ParamValueValidator_string"
        case "D" => "ParamValueValidator_date"    
        case _ => "ParamValueValidator_unknown"
      })} 
    } 
  }

}