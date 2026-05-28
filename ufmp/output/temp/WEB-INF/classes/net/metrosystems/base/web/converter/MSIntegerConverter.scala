package net.metrosystems.base.web.converter

import java.util.Locale
import org.apache.wicket.util.convert.ConversionException
import org.apache.wicket.util.convert.converter.AbstractConverter
import net.metrosystems.base.web.RootApp

object MSIntegerConverter{
  
}

class MSIntegerConverter extends AbstractConverter[Integer] {

   def getTargetType()= classOf[Integer]
  
  override def convertToObject(value: String, locale: Locale = RootApp.getDBLocale4Number): Integer = {
      val converter = new MSIntegerConverter()
      var intVal: Int = 0
      var strDEPattern = "[^\\d.]"
     try {
      /* This will handle the based on the DB locale Number Format */
      if (value != null && !value.equals("")) {
        
        strDEPattern = locale.getCountry match {
          case "US" =>  "[^\\d.]"
          case "DE" =>  "[^\\d,]"
          case _ =>  "[^\\d.,]"  
        }
        var cleanValue = value.replaceAll(strDEPattern, "" );
        cleanValue = if(cleanValue.contains('.'))cleanValue.split('.').head else cleanValue
        cleanValue = if(cleanValue.contains(','))cleanValue.split(',').head else cleanValue
        intVal = if(!cleanValue.equals("")) cleanValue.toInt else 0
      } //end of null/empty check.

      intVal
    } catch {
      case e: Exception => throw new NumberFormatException()
    }
  }

  override def newConversionException(mess: String, value: Object, locale: Locale) = {
    val e = new ConversionException(mess); e.setVariable("value", value);
    e
  }

  override def convertToString(arg0: Integer, locale: Locale = RootApp.getDBLocale4Number): String = {
   try {
     arg0.toString()
   }
    catch { case e: Exception => "" }
  }

}