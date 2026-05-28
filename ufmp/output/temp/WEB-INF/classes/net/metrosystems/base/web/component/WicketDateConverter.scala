package net.metrosystems.base.web.component

import java.text.SimpleDateFormat
import java.util.{Calendar, Date, Locale}

import org.apache.wicket.util.convert.IConverter

// WICKET1.5
class WicketDateConverter(formatStr: String) extends IConverter[Object] {
    val format = new SimpleDateFormat(formatStr);

    def convertToString(value: java.lang.Object,  l: Locale = getLocale): String =  {
        val result: String = value match{
        	case a: Calendar => format.format(value);
        	case _ => println("in WicketDateConverter was a wrong value given ..."); "--";
        }
        result
    }

    override def convertToObject(value: String,  l: Locale): Object =  {
       new Date(value)
    }
    
    def getLocale() = Locale.getDefault();
    
    def setLocale(locale: Locale ) ={}
   
}

