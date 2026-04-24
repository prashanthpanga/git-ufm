package net.metrosystems.base.web.component.textfield

import java.text.{DecimalFormat, DecimalFormatSymbols}
import java.util.Locale
import org.apache.wicket.util.convert.converter.FloatConverter
import net.metrosystems.base.web.RootApp

/** @author Raju */
object FloatFormatter {
  
  def parse(str: String, locale: Locale = RootApp.getDBLocale4Number): Float = {
    val converter = new FloatConverter()
    var float: Float = 0f
    var tmpStr = ""
    try {
      /* This will handle the based on the DB locale Number Format */
      if (str != null && !str.equals("")) {
        /*  Replace grouping separator with empty */ 
        if (locale.getCountry().equalsIgnoreCase("US")) tmpStr = str.replace(",", "").replace(" ", "")
        else tmpStr = str.replace(".", "").replace(" ", "")

        float = converter.convertToObject(tmpStr, locale)
      }//end of null/empty check.

      float
    } catch {
      case e: Exception => throw new NumberFormatException()
    }
  } //end of parse

  def format(value: Float, scale: Int = 2, locale: Locale = RootApp.getDBLocale4Number): java.lang.String = {
    try {
      val decimalFormat: DecimalFormat = new DecimalFormat()
      decimalFormat.setMinimumFractionDigits(scale)
      decimalFormat.setDecimalFormatSymbols(DecimalFormatSymbols.getInstance(locale))
      decimalFormat.format(value)
    } catch { case e: Exception => "" }
  }
}//end of FloatFormatter


