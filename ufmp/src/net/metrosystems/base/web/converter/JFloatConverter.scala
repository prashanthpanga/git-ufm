package net.metrosystems.base.web.converter

import java.util.Locale
import org.apache.wicket.util.convert.ConversionException
import org.apache.wicket.util.convert.converter.AbstractConverter
import net.metrosystems.base.web.RootApp
import java.text.DecimalFormat
import java.text.DecimalFormatSymbols
import org.apache.wicket.util.convert.converter.{ FloatConverter => FConverter } 
import java.lang.{Float => JFloat}
import net.metrosystems.base.util.UFMLogger.log


object JFloatConverter {
//  val notAllowedPattern = """"^\\d+(\\.0*)?"""""
}	

/** 
 * Usage example
 * 
 * val txt = new MSRichGenTextField(markupid, VarModel(getter, setter)){
 *     override def getConverter[T](cls: java.lang.Class[T] ) = cls match{
        case q if q == classOf[BigDecimal] =>     new BigDecimalConverter(4).asInstanceOf[IConverter[T]]
        case _ => super.getConverter(cls)
    }}
    textField.setType(cls)
 */
	
class JFloatConverter(scale: Int = 2) extends AbstractConverter[JFloat] {

  def getTargetType()= classOf[JFloat]

  override def convertToObject(value: String, locale: Locale = RootApp.getDBLocale4Number): JFloat = {
    val converter = new FConverter()
    var float: JFloat = 0f
    var tmpStr = ""
    try {
      /* This will handle the based on the DB locale Number Format */
      if (value != null && !value.equals("")) {
        /*  Replace grouping separator with empty */
        if (locale.getCountry().equalsIgnoreCase("US")) tmpStr = value.replace(",", "").replace(" ", "")
        else tmpStr = value.replace(".", "").replace(" ", "")
        float = converter.convertToObject(tmpStr, locale)
      } //end of null/empty check. 
    } catch {
      case e: Exception => log.info("Conversion failed because of incorrect data "+tmpStr+"  ",e);
    }
	float
  }

  override def newConversionException(mess: String, value: Object, locale: Locale) = {
    val e = new ConversionException(mess); e.setVariable("value", value); e
  }

  override def convertToString(value: JFloat, locale: Locale = RootApp.getDBLocale4Number): String = {
    try {
      val decimalFormat: DecimalFormat = new DecimalFormat()
      decimalFormat.setMinimumFractionDigits(scale)
      decimalFormat.setDecimalFormatSymbols(DecimalFormatSymbols.getInstance(locale))
      decimalFormat.format(value)
    } catch { case e: Exception => "" }
  }

}