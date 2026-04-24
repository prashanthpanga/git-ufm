package net.metrosystems.base.web.component.dropdown

import org.apache.wicket.MarkupContainer
import org.apache.wicket.model.IModel
import org.apache.wicket.markup.html.form.DropDownChoice
import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility }
import scala.collection.JavaConversions._

object MSDropDownChoice {

  /**By default DropDown accepting setNullValid true*/
  def apply[T](id: String, model: IModel[T], choice: List[T])(implicit settings: MSCompSettings): MSDropDownChoice[T] = {
    val dropDown = MSDropDownChoice(id, model, choice, true)(settings)
    dropDown
  }

  def apply[T](id: String, model: IModel[T], choice: List[T], isNullValid: Boolean)(implicit settings: MSCompSettings): MSDropDownChoice[T] = {
    new MSDropDownChoice(id, model, choice) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      setNullValid(isNullValid)
      setOutputMarkupId(true)
      var msSettings = settings
    }
  }

  def apply[T](id: String, model: IModel[T], choice: List[T], container: MarkupContainer, isNullValid: Boolean = true)(implicit settings: MSCompSettings): MSDropDownChoice[T] = {
    val dropDown = MSDropDownChoice(id, model, choice, isNullValid)(settings)
    container add dropDown
    dropDown
  }
}
class MSDropDownChoice[T](id: String, model: IModel[T], choice: List[T]) extends DropDownChoice(id, model, choice) {

}