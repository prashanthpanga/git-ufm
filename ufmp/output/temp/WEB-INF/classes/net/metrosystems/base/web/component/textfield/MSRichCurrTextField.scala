package net.metrosystems.base.web.component.textfield

import org.apache.wicket.MarkupContainer
import org.apache.wicket.model.IModel

import net.metrosystems.base.web.component.util.{MSCompEnabled, MSCompOnConfigure, MSCompSettings}
import net.metrosystems.base.web.component.util.MSCompSettings.settings
import net.metrosystems.base.web.component.util.MSCompVisibility

/**
 * @author l.r.kandimalla
 *
 */
object MSRichCurrTextField {

  // visible , enabled
  /**
 * @param id
 * @param model
 * @param settings
 * @return
 */
  def apply(id: String, model: IModel[BigDecimal], decpoints: Int = 4)(implicit settings: MSCompSettings): MSRichCurrTextField = {
    new MSRichCurrTextField(id, model,decpoints) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      var msSettings = settings
    }
  }

  // container
  /**
 * @param id
 * @param model
 * @param container
 * @return
 */
def apply(id: String, model: IModel[BigDecimal], container: MarkupContainer): MSRichGenTextField[_] = {
    val tf = MSRichCurrTextField(id, model)
    container add tf
    tf
  }
  /**
 * @param id
 * @param model
 * @param settings
 * @param container
 * @return
 */
def apply(id: String, model: IModel[BigDecimal], settings: MSCompSettings, container: MarkupContainer): MSRichGenTextField[_] = {
    val tf = MSRichCurrTextField(id, model)( settings)
    tf
  }

}

class MSRichCurrTextField(id: String, model: IModel[BigDecimal],decpoints:Int) extends MSRichGenTextField(id, DecimalModel(model,decpoints)) {
  this.add(new CurrencyFieldValidator())
}


