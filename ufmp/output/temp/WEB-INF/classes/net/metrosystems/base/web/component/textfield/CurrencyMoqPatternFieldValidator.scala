package net.metrosystems.base.web.component.textfield

import java.text.DecimalFormatSymbols
import java.util.Locale
import java.util.regex.Matcher
import java.util.regex.Pattern

import org.apache.wicket.validation.IValidatable
import org.apache.wicket.validation.IValidator
import org.apache.wicket.validation.ValidationError

import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log
/**
 * @author l.r.kandimalla
 *
 */
class CurrencyMoqPatternFieldValidator() extends IValidator[java.lang.String] {

  def validate(validatable: IValidatable[java.lang.String]): Unit = {

    if (validatable != null) {
      try {
        val decimalSeperator: Char = new DecimalFormatSymbols(getSessionLocale()).getDecimalSeparator()
        val thousandSeperator: Char = new DecimalFormatSymbols(getSessionLocale()).getGroupingSeparator()
        // group separator for three digits [Europian]
        val p: Pattern = Pattern.compile("(?:\\d+|\\d{1,3}(["+ thousandSeperator + "]\\d{3})*)(?:[" + decimalSeperator + "]\\d*)")
        // group separator for two digits [India]
        val p1: Pattern = Pattern.compile("(?:\\d+|\\d{1,2}"+ thousandSeperator + "(?:\\d{2}"+ thousandSeperator + ")*\\d{3})(?:\\" + decimalSeperator + "\\d*)")
        
        
        val m: Matcher = p.matcher(validatable.getValue());
        val m1: Matcher = p1.matcher(validatable.getValue());

        if (m.matches() == false && m1.matches() == false) {
          //Message from key "CurrencyFieldValidator.not-proper-formate"
          error(validatable, "not-proper-pattern-moq");
        }
      } catch {
        case e: NumberFormatException => error(validatable, "not-valid-number")
      }
    }
  }

  def error(validatable: IValidatable[String], errorKey: java.lang.String): Unit = {
    val error: ValidationError = new ValidationError();
    error.addMessageKey(getClass().getSimpleName() + "." + errorKey);
    validatable.error(error);
  }

  def getSessionLocale(): Locale = {
    // code to get the current Session Locale,
    //Session.get().getLocale()
    /*Get DB local instead of session locale*/
    RootApp.getDBLocale4Number
  }
}