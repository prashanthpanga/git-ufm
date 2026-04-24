package net.metrosystems.base.web.component.textfield

import java.util.Locale

import scala.annotation.serializable

import org.apache.wicket.model.IModel

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp

final object CurrencyModel {
   def apply[T<:BigDecimal]( nestedModel : IModel[T]) = new CurrencyModel(nestedModel)
}
@serializable
@SerialVersionUID(1L)
/**
 * @author l.r.kandimalla
 *
 */
class CurrencyModel[T<:BigDecimal](nestedModel: IModel[T] ) extends IModel[java.lang.String]  {
	 
  var mNestedModel = nestedModel
  
  def getObject(): java.lang.String = {
	val value: BigDecimal = mNestedModel.getObject()
    // convert BigDecimal to String
    BigDecimalFormatter.format(value, getSessionLocale())
  }

  implicit def toT(b:BigDecimal) = b.asInstanceOf[T]
  
  def setObject(strvalue: java.lang.String): Unit = {
    // convert String to Bigdecimal
    val bigvalue: BigDecimal = BigDecimalFormatter.parse(strvalue, getSessionLocale());
    mNestedModel.setObject(bigvalue)
  }

  def detach(): Unit= {
    mNestedModel.detach();
  }

  def getSessionLocale():Locale = {
    // code to get the current Session Locale,
    log.trace("Locale is: " + RootApp.getDBLocale4Number)
	RootApp.getDBLocale4Number
  }
}