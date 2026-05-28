package net.metrosystems.base.web.component.label

import org.apache.wicket.{AttributeModifier, Component}
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.textfield.CurrencyModel
import org.apache.wicket.model.Model

object MSCurrencyLabel {
  def apply(id: String, model: IModel[BigDecimal]) = {
    new MSCurrencyLabel(id, model)
  }
}

class MSCurrencyLabel(id: String, model: IModel[BigDecimal]) extends MSLabel(id, CurrencyModel(model)) {
  val am = new AttributeModifier("class", new Model() {
    def getObject(component: Component) = {
      val cssClass = "currency"
      //         if ( test.getAlarmState() )
      //             cssClass = "alarm";
      //         } else {
      //             cssClass="noAlarm";
      //         }
      //         return cssClass;
    }
 });

}