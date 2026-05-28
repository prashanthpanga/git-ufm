package net.metrosystems.base.web.component.textfield

import java.text.{DecimalFormat, DecimalFormatSymbols}
import java.util.Locale

import scala.math.BigDecimal.{int2bigDecimal, javaBigDecimal2bigDecimal}

import org.apache.wicket.util.convert.converter.BigDecimalConverter

/**
 * @author l.r.kandimalla
 *
 */
object BigDecimalFormatter {

  def parse(s: String,  locale: Locale): BigDecimal = {
	   val converter: BigDecimalConverter = new BigDecimalConverter()
	    var bigDecimal: BigDecimal = 0
	    var tmpStr = ""
	   try {
	     
	        /*
	         * This will handle the based on the DB locale Number Format
	         */
	       if ( s!=null && !s.equals("")) {
	         //  replace groupping separator with empty 
		       if ( locale.getCountry().equalsIgnoreCase("US" )) tmpStr  =s.replace(",","").replace(" ","")
		       else   tmpStr  = s.replace(".","").replace(" ","")
		       
		       bigDecimal = converter.convertToObject(tmpStr, locale)  
	        }     
	       
   	     bigDecimal
   	     
	   }catch{
	  	case e: Exception => throw new NumberFormatException()
	  }
  }
  
  def formatQty(decimal: BigDecimal, locale: Locale,decpoints: Int): java.lang.String = {
    if (decimal == null) {
       ""
    }else {
      val decimalFormat: DecimalFormat = new DecimalFormat()
      decimalFormat.setMinimumFractionDigits(decpoints)
      decimalFormat.setMaximumFractionDigits(decpoints)
      decimalFormat.setDecimalFormatSymbols(DecimalFormatSymbols.getInstance(locale))
      decimalFormat.format(decimal)
    }
  }
  
  def format(decimal: BigDecimal, locale: Locale): java.lang.String = {
    if (decimal == null) {
       ""
    }else {
      val decimalFormat: DecimalFormat = new DecimalFormat()
      decimalFormat.setMinimumFractionDigits(4)
      decimalFormat.setMaximumFractionDigits(4)
      decimalFormat.setDecimalFormatSymbols(DecimalFormatSymbols.getInstance(locale))
      decimalFormat.format(decimal)
    }
  }
  
  /*
   * format the BUBP (basic Unit Buying Price ) in  stock order 
   */
  def formatBUBP(decimal: BigDecimal, locale: Locale): java.lang.String = {
    if (decimal == null) {
       ""
    }else {
      val decimalFormat: DecimalFormat = new DecimalFormat()
      decimalFormat.setMinimumFractionDigits(4)
      decimalFormat.setMaximumFractionDigits(4)
      decimalFormat.setDecimalFormatSymbols(DecimalFormatSymbols.getInstance(locale))
      decimalFormat.format(decimal)
    }
  }  
  
  
}


