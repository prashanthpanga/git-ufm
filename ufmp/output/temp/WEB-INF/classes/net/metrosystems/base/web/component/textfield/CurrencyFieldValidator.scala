package net.metrosystems.base.web.component.textfield

import java.text.DecimalFormatSymbols
import java.util.Locale
import java.util.regex.{Matcher, Pattern}

import org.apache.wicket.Session
import org.apache.wicket.validation.{IValidatable, IValidator, ValidationError}
import net.metrosystems.base.web.RootApp

/**
 * @author l.r.kandimalla
 *
 */
class CurrencyFieldValidator extends IValidator[java.lang.String] {

  def validate( validatable: IValidatable[java.lang.String]): Unit= {
		  
	if(validatable!= null){
	try {	
	  // Check that a normal conversion works
		val bigDecimal: BigDecimal = BigDecimalFormatter.parse(validatable.getValue(), getSessionLocale())
    //check for negitive values
     checkNegitiveValue(bigDecimal,validatable)
	}catch {
	  case e: NumberFormatException   => error(validatable, "not-valid-number")
	}
	}else {
		// Now check if the only non digit character is the decimal sign
		// corresponding to the locale and that it appears only once.
		checkDecimalSeparator(validatable.getValue(), getSessionLocale(), validatable);
	}
  }

 def checkDecimalSeparator(value:java.lang.String, sessionLocale: Locale, validatable: IValidatable[java.lang.String]): Unit= {
    val decimalSeperator: Char = new DecimalFormatSymbols(sessionLocale).getDecimalSeparator()
    val p: Pattern = Pattern.compile("^\\d+(\\" + decimalSeperator + "\\d{2})?$")
    val m: Matcher = p.matcher(value);
         
    if (m.matches() == false) {
		//Message from key "CurrencyFieldValidator.not-proper-formate"
		error(validatable, "not-proper-formate");
	}
  }
 
  def checkNegitiveValue(value:BigDecimal,validatable: IValidatable[java.lang.String]): Unit= {
  try { 
    // Check that a normal conversion works
   
    if(value<0.0)
      error(validatable, "not-valid-price");
      
  }catch {
    case e: NumberFormatException   => error(validatable, "not-valid-number")
  }
   
 }
  def error(validatable: IValidatable[String],  errorKey: java.lang.String): Unit = {
	val error: ValidationError = new ValidationError();
	error.addMessageKey(getClass().getSimpleName() + "." + errorKey);
	validatable.error(error);
  }
 
  def getSessionLocale():Locale = {
    // code to get the current Session Locale,
    //Session.get().getLocale()
    /*Get DB local instead of session locale*/
    RootApp.getDBLocale4Number
  }
}