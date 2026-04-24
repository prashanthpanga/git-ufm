package net.metrosystems.base.web.component.textfield

import java.util.Locale

import scala.annotation.serializable

import org.apache.wicket.model.IModel

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp

final object DecimalModel {
   def apply[T<:BigDecimal]( nestedModel : IModel[T],decpoints: Int = 4) = new DecimalModel(nestedModel,decpoints: Int)
   
}
@serializable
@SerialVersionUID(1L)
/**
 * @author s.kondalarao
 *
 */
class DecimalModel[T<:BigDecimal](nestedModel: IModel[T],decpoints: Int) extends IModel[java.lang.String]  {
	 
  var mNestedModel = nestedModel
  
  def getObject(): java.lang.String = {
	val value: BigDecimal = mNestedModel.getObject()
    // convert BigDecimal to String
    BigDecimalFormatter.formatQty(value, getSessionLocale(),decpoints)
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