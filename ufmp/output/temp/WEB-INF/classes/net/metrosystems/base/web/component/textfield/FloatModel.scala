package net.metrosystems.base.web.component.textfield

import java.util.Locale
import scala.annotation.serializable
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.RootApp

final object FloatModel {
   def apply(nestedModel : IModel[Float], scale: Int = 2) = new FloatModel(nestedModel, scale: Int)
}

@serializable
@SerialVersionUID(1L)
/** @author Raju */
class FloatModel(nestedModel: IModel[Float], scale: Int) extends IModel[java.lang.String]  {
  var mNestedModel = nestedModel
  
  def getObject(): java.lang.String = {
	val value: Float = mNestedModel.getObject()
    /* convert Float to String */
    FloatFormatter.format(value, scale, RootApp.getDBLocale4Number)
  }

  def setObject(strvalue: java.lang.String): Unit = {
    /*  convert String to Float */
    try {
    val floatValue: Float = FloatFormatter.parse(strvalue, RootApp.getDBLocale4Number);
    mNestedModel.setObject(floatValue)
    }catch {
	  case e: NumberFormatException   => mNestedModel.setObject(0f)
  }
  }

  def detach(): Unit= {
    mNestedModel.detach();
  }
 
}