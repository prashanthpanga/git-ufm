package net.metrosystems.ufm.suppliercommunication.entity.common

import java.text.{DecimalFormat,NumberFormat}
import java.util.Locale
import net.metrosystems.base.util.UFMLogger.log
import java.math.BigDecimal



object FormaterUtil {

  /**Get Left FormattedString */
  
  def getLeftFormattedString(value: String, loop: Integer, filler: String): String = {
    var sFillStrWithWantLen = ""
    var result = value
    for (i <- 1 to loop) sFillStrWithWantLen = sFillStrWithWantLen.concat(filler)
    if (result == null || result.length() < 0) result = ""
    val len = result.length()
    if (len < sFillStrWithWantLen.length())
      result = (sFillStrWithWantLen + result).substring(len)
    result
  }

  /** Get Right Formated String*/
  
  def getRightFormattedString(value: String, len: Integer, filler: String): String = {
    var result = value
    if (result == null || result.length() < 0) result = ""

    if (result.length() == len) result
    else if (result.length() > len) {
      result = result.substring(0, len) 
    } else if (result.length() < len) {
      var i = result.length()
      while (i < len) {
        result = result.concat(filler)
        i = result.length()
      }
      if (result.length() > len) result = result.substring(0, len - 1)
    }
    result
  }

  /**Get Amount Formated String*/
  
  def getAmountFormattedString(value: String, loop: Integer, filler: String): String = {
    var result = value
    if (result == null || result.length() < 0) result = "0"
    var sFillStrWithWantLen = ""
    var bigDecimalValue = new BigDecimal(result)
    bigDecimalValue = bigDecimalValue.setScale(4, BigDecimal.ROUND_HALF_UP)
    result = bigDecimalValue.toString()

    for (i <- 1 to loop) sFillStrWithWantLen = sFillStrWithWantLen.concat(filler)

    if (result == null || result.length() <= 0) result = sFillStrWithWantLen
      val len = result.length() 
      if (len < sFillStrWithWantLen.length()) result = (sFillStrWithWantLen + result).substring(len)
    result
  }

 /** Get Formatted Number AS String with Fraction Digits*/

  def getFormattedNumberAsString(value: Object, fractionDigits: Integer, country: String): String = {
    var df: DecimalFormat = null
   if (country != null && (country.equals(Locale.US.getCountry())||country.equals("IN"))) { 
       df = NumberFormat.getNumberInstance(Locale.ENGLISH).asInstanceOf[DecimalFormat]
      df.applyPattern("#,###,##0.00")
    } else {
      df = NumberFormat.getNumberInstance(Locale.GERMAN).asInstanceOf[DecimalFormat]
      df.applyPattern("#,###,##0.00")
    }
    var output: String = ""
    try {
      if (value != null) output = df.format(value)
    } catch {
      case e: IllegalArgumentException => log.error("Due to getFormattedNumberAsString" ,e)
    }
    output
  }

}