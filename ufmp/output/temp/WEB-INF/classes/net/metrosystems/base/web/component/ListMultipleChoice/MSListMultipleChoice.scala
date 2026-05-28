package net.metrosystems.base.web.component.ListMultipleChoice

import org.apache.wicket.MarkupContainer
import org.apache.wicket.model.IModel
import org.apache.wicket.markup.html.form.DropDownChoice
import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility }
import scala.collection.JavaConversions._
import org.apache.wicket.markup.html.form.ListMultipleChoice

object MSListMultipleChoice {
  /**By default DropDown accepting setNullValid true*/
  def apply[T](id: String, model: IModel[java.util.List[T]], choice: List[T])(implicit settings: MSCompSettings): MSListMultipleChoice[T] = {
    val dropDown = MSListMultipleChoice(id, model, choice, true)(settings)
    dropDown
  }

  def apply[T](id: String, model: IModel[java.util.List[T]], choice: List[T], isNullValid: Boolean)(implicit settings: MSCompSettings): MSListMultipleChoice[T] = {
    new MSListMultipleChoice[T](id, model, choice) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      //setNullValid(isNullValid)
      setOutputMarkupId(true)
      var msSettings = settings
    }
  }

  def apply[T](id: String, model: IModel[java.util.List[T]], choice: List[T], container: MarkupContainer, isNullValid: Boolean = true)(implicit settings: MSCompSettings): MSListMultipleChoice[T] = {
	  val dropDown = MSListMultipleChoice(id, model, choice, isNullValid)(settings)
    container add dropDown
    dropDown
  }


}
class MSListMultipleChoice[T](id: String, model: IModel[java.util.List[T]], choice: List[T]) extends ListMultipleChoice[T](id,model,choice){
  
}
//var dc =new ListMultipleChoice[String]("dc1", VarModel.forList(filterEnty.dcNos), dcDBList)
/*class MSListMultipleChoice[T](id: String, choice: List[T]) extends ListMultipleChoice[T](id,choice) {

}*/