package net.metrosystems.base.web.component.checkbox

import org.apache.wicket.MarkupContainer
import org.apache.wicket.markup.html.form.CheckBox
import org.apache.wicket.model.IModel

import net.metrosystems.base.web.component.util.{MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility}

object MSCheckBox{
  // might be used with Ajax UpdateBehaviour
//  def apply(id: String)(implicit msSettings: MSCompSettings ) = new MSCheckBox(id, new Model())
  
  def apply(id: String, model: IModel[_])(implicit settings: MSCompSettings ): MSCheckBox= 
    new MSCheckBox(id, model) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
    var msSettings = settings
  }
  
  def apply(id: String, model: IModel[_], container: MarkupContainer)(implicit settings: MSCompSettings ):MSCheckBox= {    
    val cb = MSCheckBox(id, model)(settings)
    container add cb
    cb
  }
}
class MSCheckBox(id:String, model:IModel[_]) extends CheckBox(id, model.asInstanceOf[IModel[java.lang.Boolean]]) {

}