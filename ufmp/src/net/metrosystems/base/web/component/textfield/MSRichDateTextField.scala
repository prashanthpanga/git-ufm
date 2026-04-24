package net.metrosystems.base.web.component.textfield;

import java.util.Date
import org.apache.wicket.extensions.markup.html.form.DateTextField
import org.apache.wicket.extensions.yui.calendar.DatePicker
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.RootApp
import org.apache.wicket.MarkupContainer
import net.metrosystems.base.web.component.util.{MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility}

object MSRichDateTextField {
  def apply(id: String, model: IModel[Date], container: MarkupContainer)(implicit settings: MSCompSettings): MSRichDateTextField = {
    val res = MSRichDateTextField(id, model) { settings }
    container add res
    res
  }

  def apply(id: String, model: IModel[Date])(implicit settings: MSCompSettings): MSRichDateTextField = {
    val res = new MSRichDateTextField(id, model) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      var msSettings = settings
    }
    res
  }
}

class MSRichDateTextField(id: String, model: IModel[Date], datePattern: String = RootApp.dateFormat.toPattern) extends DateTextField(id, model, datePattern) {
  /*
 * In case you find a problem that looks like a non updating Model.
 * You will need a AjaxEventBehavior or in case of a form component an AjaxFormComponentUpdatingBehavior
 * 
 * For an Example take a look at the osschedulepanel.
 */
  val dp = new DatePicker()
  add(dp)
}
