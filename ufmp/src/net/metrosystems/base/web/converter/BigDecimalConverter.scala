package net.metrosystems.base.web.converter

import java.util.Locale

import org.apache.wicket.util.convert.ConversionException
import org.apache.wicket.util.convert.converter.AbstractConverter

import net.metrosystems.base.web.RootApp

object BigDecimalConverter {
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
	
class BigDecimalConverter(noOfDecimalDigits: Int = 2) extends AbstractConverter[BigDecimal] {

  def getTargetType()= classOf[BigDecimal]
  
  override def convertToObject(value: String, arg1: Locale): BigDecimal = {
    // whatever locale is - take RootApp.getDBLocale 
      var bd: BigDecimal = null
      try {
        bd = BigDecimal(value)
      } catch {
        case _:Throwable => throw newConversionException("Input not usable", value, new Locale(RootApp.defaultLocale) )
      }
      bd
  }

  override def newConversionException(mess: String, value: Object, locale: Locale) = {
    val e = new ConversionException(mess)
    e.setVariable("value", value)
    e
  }

  override def convertToString(arg0: BigDecimal, arg1: Locale): String = {
    arg0.setScale(noOfDecimalDigits, BigDecimal.RoundingMode.HALF_UP).toString()
  }

}