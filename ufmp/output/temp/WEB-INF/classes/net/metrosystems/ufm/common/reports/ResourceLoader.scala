package net.metrosystems.ufm.common.reports

import java.util.{ ResourceBundle, Locale }
import net.metrosystems.base.util.UFMLogger.log
import java.util.MissingResourceException
import java.text.MessageFormat
import scala.collection.mutable.HashMap

object ResourceLoader {

  var bundleMap = Map[Locale, ResourceBundle]()

  private var newLocale = Locale.getDefault

  /**Load the properties file based on local*/
  private def loadBundle(loc: Locale): ResourceBundle = this synchronized {
    log.debug("current local in Resource Loader :" + newLocale)
    try {
      if (!bundleMap.contains(loc)) {
        val resourceBundle = ResourceBundle.getBundle("net.metrosystems.base.web.config.reports", loc, Thread.currentThread().getContextClassLoader())
        bundleMap.+(loc -> resourceBundle)
        resourceBundle
      } else bundleMap.get(loc).get
    } catch {
      case e: Exception =>
        log.error("Exception occuring in load bundle due to " ,e)
        loadBundle(new Locale("en", "US"))
    }
  }

  loadBundle(locale)

  def locale = newLocale

  def locale_=(loc: Locale) = this synchronized {
    loadBundle(loc)
    newLocale = loc
  }

  /**Get the message based on key*/
  def getKeyVal(key: String): String = {
    try {
      val bundle = bundleMap.get(locale).isDefined match {
        case true => bundleMap.get(locale).get
        case false => loadBundle(locale)
      }
      bundle.getString(key)
    } catch {
      case mre: MissingResourceException => log.error("No Such element found, key" + key); ""
      case e: Exception => log.error("Exception occuring in getting key due to " ,e); ""
    }
  }

  /**Get the message with keys and values*/
  def getKeyValParamList(key: String, params: List[String]): String = {
     val text = getKeyVal(key)
     MessageFormat.format(text, params)
       
  }

  /**Get the message with keys and values*/
  def getKeyValParam(key: String, param: String): String = {
    val text = getKeyVal(key)
    MessageFormat.format(text, param)
  }


  /**Get the message with keys and values*/
  def getKeyValue(key: String, params: HashMap[String, String]): String = {
     var text = getKeyVal(key)
     params.foreach(ele=> {
       val key = "${"+ele._1+"}"
       text = text.replaceAllLiterally(key, ele._2)
     })
     text
       
  }
}

@serializable
class ResourceLoader {

} 