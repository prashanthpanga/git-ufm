package net.metrosystems.base.web.converter
import java.math.{ BigDecimal => JBigDecimal }
import java.util.Locale
import org.apache.wicket.util.convert.ConversionException
import org.apache.wicket.util.convert.converter.AbstractConverter

class JBigDecimalConverter(noOfDecimalDigits: Int = 2) extends AbstractConverter[JBigDecimal] {
  def getTargetType() = classOf[JBigDecimal]

  override def convertToObject(value: String, arg1: Locale): JBigDecimal = {
    var bd: JBigDecimal = null
    try {
      bd = new JBigDecimal(value)
    } catch {
      case _:Throwable => throw (new ConversionException("Input not usable").setVariable("value", value))
    }
    bd
  }

  override def convertToString(bd: JBigDecimal, loc: Locale): String = {
    bd.setScale(noOfDecimalDigits, BigDecimal.RoundingMode.HALF_UP).toString()
  }

}