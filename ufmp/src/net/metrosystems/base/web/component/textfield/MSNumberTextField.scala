package net.metrosystems.base.web.component.textfield

import org.apache.wicket.MarkupContainer
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility }
import org.apache.wicket.markup.html.form.TextField
import org.apache.wicket.util.convert.IConverter
import org.apache.wicket.util.convert.converter.AbstractConverter
import net.metrosystems.base.web.converter.MSIntegerConverter

object MSNumberTextField {
  def apply[T](id: String, model: IModel[T], converter: Option[AbstractConverter[T]] = None)(implicit settings: MSCompSettings): MSNumberTextField[T] = {
    val res = MSNumberTextField(id, model, model.getObject().getClass, converter) { settings }
    res
  }

  def apply[T](id: String, model: IModel[T], classtype: java.lang.Class[_ <: T], converter: Option[AbstractConverter[T]])(implicit settings: MSCompSettings): MSNumberTextField[T] = {
    val res = new MSNumberTextField(id, model, converter) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      var msSettings = settings
    }
    res.setType(classtype)
    res
  }

  def apply[T](id: String, model: IModel[T], converter: Option[AbstractConverter[T]], container: MarkupContainer)(implicit msSettings: MSCompSettings): MSNumberTextField[T] = {
    val msrgt = MSNumberTextField(id, model, model.getObject().getClass, converter)(msSettings)
    container add msrgt
    msrgt
  }

  def unapply[T](tf: MSNumberTextField[T]): T = {
    tf.getModelObject()
  }
}

class MSNumberTextField[T](id: String, model: IModel[T], converter: Option[AbstractConverter[T]]) extends TextField(id, model) {
  
  //this.add(new CurrencyFieldValidator())
  
  override def getLocale() = {
    RootApp.getDBLocale4Number
  }

  override def getConverter[T](cls: java.lang.Class[T]) = {
    (converter) match {
      case Some(x) => converter.get.asInstanceOf[IConverter[T]]
      case _    => super.getConverter(cls)
  
      /*case _ => {
        cls match {
          case p if p == classOf[BigDecimal] => new BigDecimalConverter(scale).asInstanceOf[IConverter[T]]
          case q if q == classOf[Float]      => new FloatConverter(scale).asInstanceOf[IConverter[T]]
          case _ => super.getConverter(cls)
        }
      }*/
      
    }
  }
}