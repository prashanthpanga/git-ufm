package net.metrosystems.base.web.component.label

import org.apache.wicket.{AttributeModifier, Component}
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.textfield.FloatModel
import org.apache.wicket.model.Model

/** @author Raju */
object MSFloatLabel {
  def apply(id: String, model: IModel[Float], scale: Int = 2) = {
    new MSFloatLabel(id, model, scale)
  }
}

class MSFloatLabel(id: String, model: IModel[Float], scale: Int) extends MSLabel(id, FloatModel(model, scale)) {
  val am = new AttributeModifier("class", new Model() {
    def getObject(component: Component) = {
      val cssClass = "currency"
    }
 });

}